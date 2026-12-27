; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; Full continuations from generalized stack inspection
;;;;
;;;; See docs/continuations.md.  With *FULL-CONTINUATIONS* true, each
;;;; core form psyntax produces goes through CC-TRANSFORM before the
;;;; translator.
;;;;
;;;; A procedure whose body makes a call that may capture a continuation,
;;;; other than in tail position, becomes a state machine: one Lisp
;;;; function whose body is a flat TAGBODY, with a label after each such
;;;; call (a "site") and the procedure's local variables hoisted to its
;;;; top.  A site pushes a frame, a stack-allocated vector
;;;;
;;;;    #(machine promoted site-number parameter-count live-variable ...)
;;;;
;;;; onto *FSTACK* for the extent of the call.  Capturing a continuation
;;;; copies the frames up to the base.  Re-entering one rebuilds them,
;;;; outermost first: each frame's machine is called with the site number
;;;; and the value returned to it, restores the live variables and jumps
;;;; to the label after the call.  So the normal path allocates nothing
;;;; on the heap and creates no closures, and the code stays flat, which
;;;; SBCL needs: it compiles a function with a thousand closures in it in
;;;; minutes, or not at all.
;;;;
;;;; Variables that are assigned, and that a frame may hold across an
;;;; assignment, are boxed, so that a re-entered frame shares them with
;;;; whatever else refers to them, as Scheme requires.
;;;;
;;;; Invoking a continuation within the extent of its call/cc throws to
;;;; that call/cc.  Otherwise it throws to the base, established around
;;;; each top-level evaluation, which runs the befores of the
;;;; continuation's dynamic-winds and rebuilds its frames.
;;;;
;;;; Most calls can't capture, and aren't sites: see "Procedures that
;;;; can't capture" and "Continuations that are only ever invoked during
;;;; the extent of their call/cc" below.  Lisp code that calls Scheme
;;;; procedures pushes frames of its own (dynamic-wind, exception
;;;; handlers, parameterize, map and the other loops), or, where it has
;;;; no frame-aware version, a barrier that makes re-entering through it
;;;; an error; so do Scheme procedures handed to Lisp through the bridge
;;;; (src/interop.lisp, LISP-FACING).  Known gap: Scheme code compiled
;;;; without the transformation (escape-only) isn't a barrier.

(in-package "QUASISCHEME-PSYNTAX")

;;; ------------------------------------------------------------------
;;; The run-time side

(defvar *fstack* '()
  "The frames of the calls in progress, innermost first.  A base binds
it to (:BASE).")

;;; it has a global value, so a site's read of it needn't check that it's
;;; bound (two instructions of the forty or so of a site, on arm64)
#+sbcl (declaim (sb-ext:always-bound *fstack*))

(defvar *continuation-hook* nil
  "NIL, or a function called with each continuation call/cc makes, and
the frame pointer of call/cc's frame, before the continuation is passed
on (the Chez mode notes its continuation marks).")

(defmacro caller-frame ()
  #+sbcl `(sb-sys:sap-int (sb-kernel:current-fp))
  #-sbcl 0)

(defvar *winders* '()
  "The active dynamic-winds' (before . after) pairs, innermost first.")

(defvar *base-tag* nil
  "The catch tag of the innermost base, to which a re-entered
continuation throws.")

(defvar *base-fp* 0
  "The frame pointer of the innermost base's frame: a capture's walk of
the stack (stack sites) stops there.")

(defvar *shared-winders* '()
  "While a re-entered continuation throws to the base: the winders it
shares with the current continuation, whose afters don't run.")

(defconstant +binding-stack-deep+ (* 512 1024)
  "Bytes of binding stack in use past which a frame isn't pushed by
binding *FSTACK*: SBCL's binding stack is of fixed size (about a
megabyte), while recursion may go as deep as the control stack allows.")

(defmacro binding-stack-deep-p ()
  #+sbcl `(> (sb-sys:sap- (sb-kernel:binding-stack-pointer-sap)
			  (sb-vm::current-thread-offset-sap sb-vm::thread-binding-stack-start-slot))
	     +binding-stack-deep+)
  #-sbcl nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *compact-frames* nil
    "True while compiling code that must be small: WITH-PUSHED-FRAME then
expands to a call of CALL-WITH-PUSHED-FSTACK, not the push in line.  For
a form whose code SBCL couldn't otherwise compile (src/guile/cache.lisp)."))

(eval-when (:compile-toplevel :load-toplevel :execute)
(defvar *site-closures* :unknown
  "Whether a site's body is always called as a closure (WITH-PUSHED-FRAME):
QUASISCHEME_SITE_CLOSURES=1.  Read once per process.")

#+sbcl (pushnew (lambda () (setq *site-closures* :unknown)) sb-ext:*init-hooks*)

(defun site-closures-p ()
  (when (eq *site-closures* :unknown)
    (setq *site-closures* (equal (uiop:getenv "QUASISCHEME_SITE_CLOSURES") "1")))
  *site-closures*))

;;; Stack sites.  With SBCL's VOPs (src/sbcl-vops.lisp) a
;;; capture site needn't make a frame: the call's own Lisp frame can
;;; hold what the frame would.  Before the call, QS-STACK-COPY-n stores
;;; the machine, NIL (its cache: no capture has copied this frame) and
;;; the live variables in stack slots of the frame, and after it
;;; QS-SITE-MARK-n leaves in the code where each is.  A capture walks
;;; the control stack's frames from the innermost out to the base, finds each site by its call's return
;;; address, and reads the values: the frame it makes is the one the
;;; portable sites push, which RESUME-FRAME resumes alike.  Frames of the
;;; run time (winders, prompts, barriers) are still pushed on *FSTACK*,
;;; and are put in order with the stack's by address.  The portable
;;; sites, a frame vector pushed on *FSTACK*, are what every other Lisp
;;; would use; QUASISCHEME_STACK_SITES=0 makes SBCL use them too.
(eval-when (:compile-toplevel :load-toplevel :execute)
(defvar *stack-sites* :unknown
  "Whether sites are stack sites (see above).  Read once per process.")

#+sbcl (pushnew (lambda () (setq *stack-sites* :unknown)) sb-ext:*init-hooks*)

(defun stack-sites-p ()
  (when (eq *stack-sites* :unknown)
    (setq *stack-sites*
	  #+sbcl (let ((mark (find-symbol "QS-SITE-MARK-2" "SB-VM"))
		       (fast (find-symbol "QUASISCHEME-FAST-P" "SB-VM")))
		   (and mark fast (fboundp fast) (sb-int:info :function :info mark)
			(funcall fast)
			(not (equal (uiop:getenv "QUASISCHEME_STACK_SITES") "0"))
			t))
	  #-sbcl nil))
  *stack-sites*)

(defvar *stack-walk* nil "True once STACK-WALK-P has found the marks.")

(defun stack-walk-p ()
  "Whether a capture walks the stack for stack sites: whenever the marks
can be compiled, as code compiled with them (a cached library's) and
without goes together, whatever this process makes.  Once true, always
(the VOP layer can be loaded, not unloaded), so that it's looked up once."
  #+sbcl (or *stack-walk*
	     (setq *stack-walk*
		   (let ((mark (find-symbol "QS-SITE-MARK-2" "SB-VM")))
		     (and mark (sb-int:info :function :info mark) t))))
  #-sbcl nil)

(defun stack-sites-here-p (env)
  "Whether the machine or site being expanded in ENV makes stack sites:
not in code SBCL's interpreter runs (a form too big to compile), whose
frames have no marks.  ENV tells, not *EVALUATOR-MODE*: the interpreter
expands a function's body when it's first called, after the EVAL that
made it has returned (and *EVALUATOR-MODE* is :COMPILE again)."
  (and (stack-sites-p)
       #+sbcl (and (typep env 'sb-kernel:lexenv) (not (typep env 'sb-eval::eval-lexenv)))
       #-sbcl env)))

(define-symbol-macro %in-machine nil)

(defmacro with-pushed-frame ((frame) &body body &environment env)
  "Run BODY with FRAME (a vector, already allocated) pushed on *FSTACK*.
*FSTACK* is bound, which is cheap, until the binding stack is deep; then
CALL-WITH-ASSIGNED-FSTACK pushes it, taking only control stack.  That
is out of line: an UNWIND-PROTECT in a component makes SBCL compile all
of the component's functions more slowly.  Every thread that runs Scheme
binds *FSTACK* once (WITH-THREAD-STATE).

A body that is one call of a function (a site's always is) is made in
line, and when the binding stack is deep, the function and its
arguments are given to CALL-WITH-ASSIGNED-FSTACK-APPLY: no closure
(lattice retires 11% fewer instructions so, a cold compile some 15%
more).  Another body is a dynamic-extent closure that either branch
calls."
  #-sbcl (return-from with-pushed-frame	; no binding stack to watch
	   (let ((cell (gensym "CELL")))
	     `(let ((,cell (cons ,frame *fstack*)))
		(declare (dynamic-extent ,cell))
		(let ((*fstack* ,cell)) ,@body))))
  (let ((cell (gensym "CELL")) (thunk (gensym "BODY")) (form (car body)))
    (when *compact-frames*
      (return-from with-pushed-frame
	`(let ((,cell (cons ,frame *fstack*)))
	   (declare (dynamic-extent ,cell))
	   (flet ((,thunk () ,@body))
	     (declare (dynamic-extent #',thunk))
	     (call-with-pushed-fstack ,cell #',thunk)))))
    (if (and (not (site-closures-p))
	     (null (cdr body)) (consp form) (symbolp (car form)) (listp (cdr form))
	     (not (special-operator-p (car form))) (not (macro-function (car form) env)))
	`(let ((,cell (cons ,frame *fstack*)))
	   (declare (dynamic-extent ,cell))
	   (if (binding-stack-deep-p)
	       (call-with-assigned-fstack-apply ,cell #',(car form) ,@(cdr form))
	       (let ((*fstack* ,cell))
		 ,form)))
	;; BODY once (code size matters: SBCL can't compile a code object
	;; much past a megabyte on arm64), called by either branch
	`(let ((,cell (cons ,frame *fstack*)))
	   (declare (dynamic-extent ,cell))
	   (flet ((,thunk () ,@body))
	     (declare (dynamic-extent #',thunk))
	     (if (binding-stack-deep-p)
		 (call-with-assigned-fstack ,cell #',thunk)
		 (let ((*fstack* ,cell))
		   (,thunk))))))))

(defvar *stack-limit* nil
  "NIL, or (start-address . bytes): how much control stack recursion may
use from START-ADDRESS before CALL-WITH-ASSIGNED-FSTACK signals
STACK-LIMIT-REACHED (Guile's call-with-stack-overflow-handler).")

(#+sbcl sb-ext:define-load-time-global #-sbcl defparameter **stack-limits** 0
  "How many *STACK-LIMIT*s are in force, in any thread: what the checks
of frameless code read (a global's one load, not a special's lookup).")
(declaim (type fixnum **stack-limits**))

(defmacro stack-limits-incf (delta)
  #+sbcl (if (plusp delta) '(sb-ext:atomic-incf **stack-limits**) '(sb-ext:atomic-decf **stack-limits**))
  #-sbcl (progn delta `(bt:with-lock-held (*stack-limits-lock*) (incf **stack-limits** ,delta))))

#-sbcl (defvar *stack-limits-lock* (bt:make-lock "stack limits"))

(defmacro with-stack-limit ((limit) &body body)
  "BODY with *STACK-LIMIT* LIMIT, counted in **STACK-LIMITS**."
  `(let ((*stack-limit* ,limit))
     (stack-limits-incf 1)
     (unwind-protect (progn ,@body)
       (stack-limits-incf -1))))

(defmacro %no-stack-limit ()
  "True (a Scheme boolean) unless a *STACK-LIMIT* may be in force."
  `(if (zerop **stack-limits**) ',qs:true ',qs:false))

(define-condition stack-limit-reached (storage-condition) ()
  (:report "Stack overflow"))

(defun call-with-pushed-fstack (cell thunk)
  "WITH-PUSHED-FRAME, out of line: call THUNK with CELL pushed on *FSTACK*."
  (declare (function thunk))
  (if (binding-stack-deep-p)
      (call-with-assigned-fstack cell thunk)
      (let ((*fstack* cell)) (funcall thunk))))

(defun call-with-assigned-fstack (cell thunk)
  "Call THUNK with *FSTACK* assigned CELL, restored however THUNK is left."
  (declare (function thunk))
  (when *stack-limit*
    (check-stack-limit))
  (let ((old *fstack*))
    (unwind-protect
	 (progn (setq *fstack* cell)
		(funcall thunk))
      (setq *fstack* old))))

(defun call-with-assigned-fstack-apply (cell function &rest args)
  "CALL-WITH-ASSIGNED-FSTACK of FUNCTION applied to ARGS, without a closure."
  (declare (function function) (dynamic-extent args))
  (when *stack-limit*
    (check-stack-limit))
  (let ((old *fstack*))
    (unwind-protect
	 (progn (setq *fstack* cell)
		(apply function args))
      (setq *fstack* old))))

(defmacro with-frame ((frame) &body body)
  "Run BODY with FRAME (a vector, already allocated) pushed on *FSTACK*."
  `(with-pushed-frame (,frame) ,@body))

(defmacro with-thread-state (&body body)
  "Run BODY with the thread's own continuation state: what a thread that
runs Scheme code starts with."
  `(let ((*fstack* '()) (*winders* '()) (*base-tag* nil) (*shared-winders* '()))
     ,@body))

;; threads made with bordeaux-threads (SRFI 18's, Chez's) bind them too,
;; through either version's default bindings
(dolist (package '("BORDEAUX-THREADS" "BORDEAUX-THREADS-2"))
  (let ((var (and (find-package package) (find-symbol "*DEFAULT-SPECIAL-BINDINGS*" package))))
    (when (and var (boundp var))
      (dolist (s '(*fstack* *winders* *base-tag* *shared-winders*))
	(unless (assoc s (symbol-value var))
	  (setf (symbol-value var) (acons s nil (symbol-value var))))))))

(defun call-with-frame (thunk k)
  "Call THUNK with a frame whose continuation is K, a Lisp function.  The
frame's extent ends before the call of K, a tail call: a loop that goes
around through call-with-values' consumer (Racket's FOR, of a body that
may capture) mustn't deepen the stack at each iteration."
  (multiple-value-call k
    (let ((frame (vector :k nil k)))
      (declare (dynamic-extent frame))
      (with-frame (frame) (funcall thunk)))))

(defun call-with-continuation-base (thunk)
  "Call THUNK as the outermost frame continuations can capture.  A
continuation re-entered inside throws back here with a thunk that
rebuilds it."
  (when *base-tag*
    ;; Already inside one (eval, or load, called from a program): the
    ;; continuations captured inside must reach the frames outside too.
    (return-from call-with-continuation-base (funcall thunk)))
  (let* ((tag (list 'base))
	 (*base-tag* tag)
	 (*base-fp* (caller-frame))
	 (*fstack* (list :base))
	 (*winders* '())
	 (*shared-winders* '())
	 (qs::*stack-kept* nil))
    (loop
      (setq thunk (catch tag
		    (return-from call-with-continuation-base (funcall thunk))))
      (setq *shared-winders* '()))))

(defvar *winder-leaving-normally* nil
  "While a winder's after runs because its thunk returned: the winder.
The Guile VM's winders use it: compiled code calls its own after on a
normal exit, however its frames were rebuilt.")

(defun winder-extent (winder thunk)
  "Call THUNK inside dynamic-wind WINDER (whose before has run): its
after runs however THUNK is left."
  (let ((frame (vector :winder nil winder))
	(normal nil))
    (declare (dynamic-extent frame))
    (multiple-value-prog1
	(unwind-protect
	     (multiple-value-prog1
		 (let ((*winders* (cons winder *winders*)))
		   (with-frame (frame) (funcall thunk)))
	       (setq normal t))
	  (unless (or normal (member winder *shared-winders* :test #'eq))
	    (qs::with-stack-kept (funcall (cdr winder)))))
      (let ((*winder-leaving-normally* winder))
	(qs::with-stack-kept (funcall (cdr winder)))))))

(defun full-dynamic-wind (before thunk after)
  ;; BEFORE in a frame: a continuation captured in it goes on to run
  ;; THUNK, inside the winder, when re-entered
  (call-with-frame before (lambda (&rest values)
			    (declare (ignore values))
			    (winder-extent (cons before after) thunk))))

(defun full-call-with-values (producer consumer)
  (call-with-frame producer (lambda (&rest values) (apply consumer values))))

;;; Exception handlers (the R7RS layer's *HANDLERS*) are dynamic state
;;; too: with-exception-handler's thunk runs in a :HANDLER frame, and a
;;; handler RAISE calls in a :HANDLERS frame (the outer handlers) under
;;; a :K frame (what RAISE does when the handler returns), so that a
;;; continuation captured in a handler or under with-exception-handler
;;; re-establishes them.  GUARD re-enters a handler this way (R6RS's
;;; expansion), to re-raise in the dynamic environment of the RAISE.
;;; These frames are pushed in escape mode too, where nothing captures
;;; them.

;;; What goes in a DYNAMIC-EXTENT frame that a captured copy keeps must be
;;; on the heap; but SBCL also stack-allocates what a LET variable used
;;; only in the frame's initializer is bound to.  Made by this function,
;;; it isn't.
(declaim (notinline heap-cons))
(defun heap-cons (a b) (cons a b))

(defun handler-extent (handler outer thunk)
  (let* ((handlers (heap-cons handler outer))	; on the heap: a copy of the frame keeps it
	 (frame (vector :handler nil handlers)))
    (declare (dynamic-extent frame))
    (qs-r7rs::call-with-handler handler outer (lambda () (with-frame (frame) (funcall thunk))))))

(defun handlers-extent (handlers thunk)
  (let ((frame (vector :handlers nil handlers)))
    (declare (dynamic-extent frame))
    (let ((qs-r7rs::*handlers* handlers))
      (with-frame (frame) (funcall thunk)))))

(defun full-call-handler (handler outer obj continuable)
  (call-with-frame
   (lambda () (handlers-extent outer (lambda () (funcall handler obj))))
   (if continuable
       #'values
       (lambda (&rest values)
	 (declare (ignore values))
	 (handlers-extent
	  outer
	  (lambda ()
	    (qs-r7rs:raise-object (funcall qs-r7rs::*non-continuable-condition* obj) nil)))))))

(setq qs-r7rs::*call-handler* 'full-call-handler
      qs-r7rs::*call-with-handler* 'handler-extent)

;;; Other dynamic contexts a Lisp primitive sets up around a call of a
;;; Scheme procedure (parameterize's) go in an :EXTENT frame holding the
;;; function that sets the context up, which rebuilding calls again.

(defun call-in-extent (establish thunk)
  "Call ESTABLISH with a thunk that calls THUNK, in a frame that calls
ESTABLISH again when rebuilt."
  (let ((frame (vector :extent nil establish)))
    (declare (dynamic-extent frame))
    (funcall establish (lambda () (with-frame (frame) (funcall thunk))))))

(setq qs-r7rs::*call-in-extent* 'call-in-extent)

;;; Loops written in Lisp that call Scheme procedures (map, for-each,
;;; vector-map, ...): each call is made in a :RESUME frame holding a
;;; function and the loop's state, #(:resume promoted function arg ...),
;;; which rebuilding calls as (function value arg ...) to go on with the
;;; loop.  A frame is pushed per call, and the frames are on the stack,
;;; so the loops allocate nothing more than escape-only ones.  Results
;;; are accumulated in reverse and reversed at the end, destructively
;;; unless a continuation was captured in the loop (the frame was
;;; promoted), whose re-entry must not change what an earlier return
;;; returned (R7RS 6.10, map).

(defmacro with-resume-frame ((frame function &rest args) &body body)
  ;; ARGS must be existing objects, not made here: DYNAMIC-EXTENT puts
  ;; what the initial value form allocates on the stack too.
  `(let ((,frame (vector :resume nil ,function ,@args)))
     (declare (dynamic-extent ,frame))
     (with-frame (,frame) ,@body)))

;;; A top-level form's forms (HOST-EVAL), each evaluated in a :RESUME
;;; frame holding the rest, so that a continuation captured in one goes
;;; on to them.

(defun eval-top-level-forms (forms)
  (let ((values '()))
    (loop for (form . rest) on forms
	  do (setq values
		   (multiple-value-list
		    (with-resume-frame (frame 'continue-top-level-forms rest)
		      (eval-transformed form)))))
    (values-list values)))

(defun continue-top-level-forms (value rest)
  (if rest (eval-top-level-forms rest) value))

(defun list-cars (lists) (mapcar #'car lists))
(defun list-cdrs (lists) (mapcar #'cdr lists))

;;; Of one list or two, the results' list is made in order, each value's pair
;;; set as the cdr of the one before.  HEAD, in a value's frame, is the
;;; list so far.  Once a continuation has been captured with it, it's never
;;; changed again: the loop goes on from its reverse (MAP1-LOOP, as a
;;; resumed one does), so that every return gets a list of its own.

(defun map1 (f list)
  (if (atom list)
      '()
      (let ((head '()) (tail '()))
	(loop
	  (let* ((promoted nil)
		 (value (let ((frame (vector :resume nil 'map1-continue f list head)))
			  (declare (dynamic-extent frame))
			  (multiple-value-prog1 (with-frame (frame) (funcall f (car list)))
			    (setq promoted (svref frame 1))))))
	    (setq list (cdr list))
	    (when promoted
	      (return (map1-loop f list (cons value (reverse head)))))
	    (let ((pair (cons value '())))
	      (if tail (setf (cdr (the cons tail)) pair) (setq head pair))
	      (setq tail pair))
	    (when (atom list) (return head)))))))

(defun map1-loop (f list acc)
  "The rest of a map of LIST, ACC its values so far, last first, which
other continuations may hold too."
  (loop
    (when (atom list) (return (reverse acc)))
    (push (with-resume-frame (frame 'map1-loop-continue f list acc)
	    (funcall f (car list)))
	  acc)
    (setq list (cdr list))))

(defun map1-continue (value f list head)
  (map1-loop f (cdr list) (cons value (reverse head))))

(defun map1-loop-continue (value f list acc)
  (map1-loop f (cdr list) (cons value acc)))

(defun mapn-loop (f lists acc captured)
  (loop
    (when (some #'atom lists) (return (if captured (reverse acc) (nreverse acc))))
    (let ((xs (list-cars lists)) (promoted nil))
      (push (let ((frame (vector :resume nil 'mapn-continue f lists acc)))
	      (declare (dynamic-extent frame))
	      (multiple-value-prog1 (with-frame (frame) (apply f xs))
		(setq promoted (svref frame 1))))
	    acc)
      (when promoted (setq captured t)))
    (setq lists (list-cdrs lists))))

(defun mapn-continue (value f lists acc)
  (mapn-loop f (list-cdrs lists) (cons value acc) t))

;;; Two lists, the common case of more than one: without the lists of
;;; cars and cdrs MAPN-LOOP makes at each step (the matrix benchmark's
;;; (map (lambda (f z) ...) row1 row2)).
(defun map2 (f list1 list2)
  (if (or (atom list1) (atom list2))
      '()
      (let ((head '()) (tail '()))
	(loop
	  (let* ((promoted nil)
		 (value (let ((frame (vector :resume nil 'map2-continue f list1 list2 head)))
			  (declare (dynamic-extent frame))
			  (multiple-value-prog1 (with-frame (frame) (funcall f (car list1) (car list2)))
			    (setq promoted (svref frame 1))))))
	    (setq list1 (cdr list1) list2 (cdr list2))
	    (when promoted
	      (return (map2-loop f list1 list2 (cons value (reverse head)))))
	    (let ((pair (cons value '())))
	      (if tail (setf (cdr (the cons tail)) pair) (setq head pair))
	      (setq tail pair))
	    (when (or (atom list1) (atom list2)) (return head)))))))

(defun map2-loop (f list1 list2 acc)
  (loop
    (when (or (atom list1) (atom list2)) (return (reverse acc)))
    (push (with-resume-frame (frame 'map2-loop-continue f list1 list2 acc)
	    (funcall f (car list1) (car list2)))
	  acc)
    (setq list1 (cdr list1) list2 (cdr list2))))

(defun map2-continue (value f list1 list2 head)
  (map2-loop f (cdr list1) (cdr list2) (cons value (reverse head))))

(defun map2-loop-continue (value f list1 list2 acc)
  (map2-loop f (cdr list1) (cdr list2) (cons value acc)))

(defun full-map (f list &rest lists)
  (qs-r6rs::check-map-arguments "map" f (cons list lists))
  (cond ((null lists) (map1 f list))
	((null (cdr lists)) (map2 f list (car lists)))
	(t (mapn-loop f (cons list lists) '() nil))))

(defun for-each-loop (f lists)
  ;; LISTS: a list of lists
  (loop
    (when (some #'atom lists) (return qs:unspecific))
    (let ((xs (list-cars lists)))
      (with-resume-frame (frame 'for-each-continue f lists)
	(if (cdr xs) (apply f xs) (funcall f (car xs)))))
    (setq lists (list-cdrs lists))))

(defun for-each-continue (value f lists)
  (declare (ignore value))
  (for-each-loop f (list-cdrs lists)))

(defun for-each1-loop (f list)
  (loop for l on list
	do (let ((x (car l)))
	     (with-resume-frame (frame 'for-each1-continue f l)
	       (funcall f x)))
	finally (return qs:unspecific)))

(defun for-each1-continue (value f list)
  (declare (ignore value))
  (for-each1-loop f (cdr list)))

(defun for-each2-loop (f list1 list2)
  (loop
    (when (or (atom list1) (atom list2)) (return qs:unspecific))
    (let ((x (car list1)) (y (car list2)))
      (with-resume-frame (frame 'for-each2-continue f list1 list2)
	(funcall f x y)))
    (setq list1 (cdr list1) list2 (cdr list2))))

(defun for-each2-continue (value f list1 list2)
  (declare (ignore value))
  (for-each2-loop f (cdr list1) (cdr list2)))

(defun full-for-each (f list &rest lists)
  (qs-r6rs::check-map-arguments "for-each" f (cons list lists))
  (cond ((null lists) (for-each1-loop f list))
	((null (cdr lists)) (for-each2-loop f list (car lists)))
	(t (for-each-loop f (cons list lists)))))

;;; vector-map, vector-for-each, string-map, string-for-each: KIND says
;;; which; SEQUENCES are walked in step, to the shortest's length N.

(defun index-loop (kind f sequences i n acc captured)
  (loop
    (when (>= i n)
      (return (let ((acc (if captured (reverse acc) (nreverse acc))))
		(case kind
		  (:vector-map (coerce acc 'simple-vector))
		  (:string-map (qs::list-to-string acc))
		  (t qs:unspecific)))))
    (let ((promoted nil) (j i))
      (let ((value (let ((frame (vector :resume nil 'index-continue kind f sequences i n acc)))
		     (declare (dynamic-extent frame))
		     (multiple-value-prog1
			 (with-frame (frame)
			   (if (cdr sequences)
			       (apply f (mapcar (lambda (s) (aref s j)) sequences))
			       (funcall f (aref (car sequences) j))))
		       (setq promoted (svref frame 1))))))
	(when (member kind '(:vector-map :string-map)) (push value acc))
	(when promoted (setq captured t))))
    (incf i)))

(defun index-continue (value kind f sequences i n acc)
  (index-loop kind f sequences (1+ i) n
	      (if (member kind '(:vector-map :string-map)) (cons value acc) acc)
	      t))

(defun full-index-loop (kind f sequence more)
  (let ((sequences (cons sequence more)))
    (when qs:*chez-reader* (check-index-loop-arguments kind f sequences))
    (index-loop kind f sequences 0 (reduce #'min sequences :key #'length) '() nil)))

(defun check-index-loop-arguments (kind f sequences)
  "Chez's checks: a procedure, and vectors (or strings) of one length."
  (let ((who (string-downcase (symbol-name kind)))
	(type (if (member kind '(:vector-map :vector-for-each)) 'simple-vector 'string)))
    (qs-r6rs::check-procedure who f)
    (dolist (s sequences)
      (unless (typep s type)
	(qs-r6rs::r6rs-assertion-violation (qs:intern-scheme-symbol who)
					   (format nil "~~s is not a ~A" (if (eq type 'string) "string" "vector")) s)))
    (unless (every (lambda (s) (= (length s) (length (car sequences)))) sequences)
      (qs-r6rs::r6rs-assertion-violation (qs:intern-scheme-symbol who) "lengths differ" sequences))))

;;; Calls to the other primitives that call procedures (*BARRIER-PRIMITIVES*)
;;; are made in a :BARRIER frame: re-entering a continuation captured in
;;; the procedure such a primitive called would resume as if the
;;; primitive had returned at once, so rebuilding the frame raises an
;;; error instead.  (Escaping through one is fine.)

(defmacro %barrier (name call)
  (let ((frame (gensym "FRAME")))
    `(let ((,frame (vector :barrier nil ',name)))
       (declare (dynamic-extent ,frame))
       (with-frame (,frame) ,call))))

(define-condition continuation-not-reentrant (control-error) ()
  (:report "continuation invoked after its extent ended, and not re-entrant (no base around its capture)"))

;;; Calling a thunk in a continuation (Racket's call-in-continuation):
;;; the continuation is invoked with +CALL-IN+ and the thunk, which runs
;;; where the values would be returned -- inside the continuation's
;;; frames, its winders wound -- and its values are the continuation's.

(defvar +call-in+ (list :call-in) "The first argument of a continuation asked to call a thunk.")

(defun call-in-or-values (&optional (a nil ap) &rest more)
  "What a continuation's catch returns, given the values thrown to it: a
thunk's values if they ask for one (+CALL-IN+), else themselves."
  (declare (dynamic-extent more))
  (cond ((not ap) (values))
	((eq a +call-in+) (funcall (the function (car more))))
	(t (apply #'values a more))))

(defun call-in-continuation (k thunk)
  "Call THUNK in continuation K: its values are K's."
  (funcall k +call-in+ thunk))

(defmacro throw-while-live (tag form)
  "Throw FORM's values to the innermost catch of TAG, or if there's none
(its extent is over, or the stack was rebuilt without it) signal an error
a handler can catch: not a throw to nowhere.  On SBCL the catches are
looked through first, as THROW does, which is cheaper than a handler."
  #+(and sbcl x86-64)
  `(let ((catch (sb-di::current-catch-block-sap)))
     (declare (type sb-sys:system-area-pointer catch))
     (loop
       (when (zerop (sb-sys:sap-int catch)) (error 'continuation-not-reentrant))
       (when (eq ,tag (sb-sys:sap-ref-lispobj
		       catch (* sb-vm::catch-block-tag-slot sb-vm:n-word-bytes)))
	 (throw ,tag ,form))
       (setq catch (sb-sys:sap-ref-sap
		    catch (* sb-vm::catch-block-previous-catch-slot sb-vm:n-word-bytes)))))
  #-(and sbcl x86-64)
  `(handler-case (throw ,tag ,form)
     (control-error () (error 'continuation-not-reentrant))))

(defmacro with-escape-catch ((tag) form)
  "FORM's values, or those thrown to TAG, a cons (THROW-WHILE-LIVE): one
value, or TAG itself, holding a list of values, which may ask for a thunk
to be called here."
  (let ((done (gensym "DONE")) (value (gensym "VALUE")))
    `(block ,done
       (let ((,value (catch ,tag (return-from ,done ,form))))
	 (if (eq ,value ,tag)
	     (apply #'call-in-or-values (shiftf (cdr (the cons ,tag)) nil))
	     ,value)))))

(defun escape-with-values (tag values)
  "Invoke ESCAPE-CALL/CC's continuation of TAG with a list of values: its
catch is given TAG, which holds them."
  (cond ((and values (eq (car values) :quasischeme-continuation-query))
	 (cons tag nil))		; its identity (CONTINUATION=)
	(t (setf (cdr tag) values)
	   (throw-while-live tag tag))))

(defun escape-call/cc (f &optional (note 'continuation))
  "call/cc for a continuation only invoked during its extent: a catch,
in a frame that re-establishes the catch if a continuation captured
inside is re-entered (and so the continuation still works there).  NOTE
is what ESCAPE-CONTINUATION-NOTE gives for it."
  (let* ((tag (heap-cons note nil))
	 (frame (vector :escape nil tag)))
    (declare (dynamic-extent frame) (type cons tag))
    (flet ((k (&optional (value nil one) &rest more)
	     (if (and one (null more)
		      (not (eq value :quasischeme-continuation-query)))
		 (throw-while-live tag value)
		 (escape-with-values tag (and one (cons value more))))))
      (when *continuation-hook* (note-continuation (caller-frame) #'k))
      (with-escape-catch (tag) (with-frame (frame) (funcall f #'k))))))

(defun note-continuation (frame k)
  (when *continuation-hook* (funcall *continuation-hook* k frame))
  k)

(defun continuation-procedure-p (f)
  "Whether F is a continuation FULL-CALL/CC or ESCAPE-CALL/CC made (as
its function's name tells; asking it would call it): if so, which."
  #+sbcl
  (and (sb-kernel:closurep f)
       (let ((name (sb-kernel:%fun-name (sb-kernel:%closure-fun f))))
	 (and (consp name) (member (car name) '(flet lambda))
	      (let ((in (member :in name)))
		(and in (car (member (second in) '(full-call/cc escape-call/cc))))))))
  #-sbcl nil)

(defun escape-continuation-note (k)
  "For a continuation ESCAPE-CALL/CC made, the note it was given, and
whether its extent lasts, in this thread; for any other object, NIL."
  (when (eq (continuation-procedure-p k) 'escape-call/cc)
    (let ((tag (car (funcall (the function k) :quasischeme-continuation-query))))
      (values (car tag)
	      (and (some (lambda (frame)
			   (and (simple-vector-p frame) (eq (svref frame 0) :escape) (eq (svref frame 2) tag)))
			 (current-frames))
		   t)))))

(defun guard-reraise (k thunk)
  "GUARD's re-raise when no clause matches: re-enter the handler's
continuation K with THUNK, which re-raises there; or, where K can't be
re-entered (escape mode), call THUNK in the guard's own context."
  (handler-case (funcall k thunk)
    (control-error () (funcall thunk))))

;;; A frame's slot 1, PROMOTED, is (extent . copies) once a capture has
;;; copied it: COPIES the heap copies of it and of every frame outside
;;; it, innermost first, and EXTENT the tail of COPIES that starts with
;;; the first of them that has an extent of its own (EXTENT-FRAME-P), T if
;;; none has, or NIL if they don't reach a base.  What is
;;; outside a frame doesn't change while the frame is on the stack, so a
;;; later capture copies only the frames pushed since, and shares the
;;; rest: repeated captures (generators, ctak) cost the new frames only.

(defvar *frame-copier* nil
  "NIL, or a function copying a frame of another kind than the ones here,
(FRAME INNERMOST-OF-ITS-KIND-P): the Guile VM's :VM frames, which copy the
VM's stack (src/guile/vm.lisp).")

(defvar *frame-resumer* nil
  "NIL, or a function resuming such a frame, as RESUME-FRAME does.")

(defun copy-frame (frame seen)
  "A copy of FRAME; SEEN is the frames inside it being copied too."
  (if (and *frame-copier* (eq (svref frame 0) :vm))
      (funcall *frame-copier* frame seen)
      (copy-seq frame)))

(declaim (inline extent-frame-p))
(defun extent-frame-p (frame)
  "Whether FRAME does something around what's inside it (a catch, a
binding, an after), so that it's established again before that runs; any
other only goes on once its call has returned."
  (and (member (svref frame 0) '(:winder :handler :handlers :extent :escape :prompt :barrier
				 :vm :vm-prompt :vm-delimit)
	       :test #'eq)
       t))

(defun capture-frames ()
  "Copies of the current frames, innermost first, and whether they reach
a base."
  (multiple-value-bind (items broken) (current-frames t)
    (let ((new '()) (tail '()) (extent nil))
      (dolist (frame items)
	(let ((promoted (frame-promoted frame)))
	  (cond ((eq frame :base) (setq extent t) (return))
		(promoted
		 (setq extent (car promoted) tail (cdr promoted))
		 (return))
		(t (push frame new)))))
      (when broken (setq extent nil))
      ;; NEW is outermost first: copy each onto TAIL, and promote it
      (dolist (frame new)
	(let ((copy (if (stack-frame-p frame)
			(stack-frame-vector frame)
			(copy-frame frame (remove-if #'stack-frame-p (cdr (member frame new)))))))
	  (setq tail (cons copy tail))
	  (when (and extent (extent-frame-p copy)) (setq extent tail))
	  (setf (svref copy 1) (cons extent tail)
		(frame-promoted frame) (svref copy 1))))
      (values tail (and extent t)))))

;;; The frames of stack sites, and the others in order with them

#+sbcl (declaim (inline outside-p))
#+sbcl
(defun outside-p (a b)
  "Whether stack address A is in a frame outside B's: the stack grows
down on x86-64, up on arm64."
  (declare (type sb-ext:word a b))
  #+x86-64 (> a b) #-x86-64 (< a b))

#+sbcl (declaim (inline on-control-stack-p))
#+sbcl
(defun on-control-stack-p (address)
  (declare (type sb-ext:word address))
  (let ((start (sb-sys:sap-int (sb-vm::current-thread-offset-sap sb-vm::thread-control-stack-start-slot)))
	(end (sb-sys:sap-int (sb-vm::current-thread-offset-sap sb-vm::thread-control-stack-end-slot))))
    (<= start address end)))

(defstruct (stack-frame (:constructor make-stack-frame (fp data)))
  ;; Addresses, unboxed on SBCL: a capture makes one of these per frame.
  (fp 0 #+sbcl :type #+sbcl sb-ext:word)	; the machine's frame pointer
  (data 0 #+sbcl :type #+sbcl sb-ext:word))	; its site's QS-SITE-MARK-n data

;;; Frames of a re-entered continuation that wait for what's inside them,
;;; #(:frames nil list end), one item of *FSTACK*: those of LIST, innermost
;;; first, before its tail END (RESUME-FRAMES).

(declaim (inline packed-frames-p))
(defun packed-frames-p (item)
  (and (simple-vector-p item) (eq (svref item 0) :frames)))

(defmacro do-packed-frames ((frame packed) &body body)
  (let ((l (gensym "L")) (end (gensym "END")))
    `(do ((,l (svref ,packed 2) (cdr ,l)) (,end (svref ,packed 3)))
	 ((eq ,l ,end))
       (let ((,frame (car ,l))) ,@body))))

(defun unpacked-frames (items)
  "ITEMS, *FSTACK*'s, with each frame an item."
  (if (some #'packed-frames-p items)
      (let ((out '()))
	(dolist (item items (nreverse out))
	  (if (packed-frames-p item)
	      (do-packed-frames (frame item) (push frame out))
	      (push item out))))
      items))

(defun current-frames (&optional to-promoted inside)
  "The current frames, innermost first: *FSTACK*'s (to :BASE, if it's
reached), and the stack sites' as STACK-FRAMEs, in order by address;
second, true if the walk of the stack didn't reach the base.  With
TO-PROMOTED, only as far as the first frame a capture has promoted,
or :BASE (CAPTURE-FRAMES stops there): not the whole stack and
*FSTACK* at every capture, which made a capture in a deep stack of
promoted frames (Guile's runtime under a program) cost their number.
With INSIDE, a prompt's frame, those inside it may be all there are."
  #-sbcl (progn to-promoted inside (values (unpacked-frames *fstack*) nil))
  #+sbcl
  (if (not (stack-walk-p))
      (values (unpacked-frames *fstack*) nil)
      (multiple-value-bind (stack broken)
	  (stack-site-frames to-promoted
			     (let ((cell (and inside (member inside *fstack* :test #'eq))))
			       (if cell (sb-kernel:get-lisp-obj-address cell) 0)))
	(let ((out '()))
	  (when (and inside (null stack))
	    (return-from current-frames (values (unpacked-frames *fstack*) broken)))
	  (flet ((done-p (frame)
		   (and to-promoted (or (eq frame :base) (frame-promoted frame)))))
	    (do ((s *fstack* (cdr s)))
		((null s))
	      (let ((cell-address (sb-kernel:get-lisp-obj-address s)))
		(loop while (and stack (on-control-stack-p cell-address)
				 (outside-p cell-address (stack-frame-fp (car stack))))
		      do (let ((frame (pop stack)))
			   (push frame out)
			   (when (done-p frame) (return-from current-frames (values (nreverse out) broken)))))
		(when (eq (car s) :base)
		  (setq out (append (reverse stack) out) stack '()))
		(if (packed-frames-p (car s))
		    (do-packed-frames (frame (car s))
		      (push frame out)
		      (when (done-p frame) (return-from current-frames (values (nreverse out) broken))))
		    (push (car s) out))
		(when (done-p (car s)) (return-from current-frames (values (nreverse out) broken))))))
	  (values (nreconc out stack) broken)))))

(defun frame-promoted (frame)
  (cond ((stack-frame-p frame) (stack-frame-value frame 1))
	((vectorp frame) (svref frame 1))))

(defun (setf frame-promoted) (value frame)
  (if (stack-frame-p frame)
      (setf (stack-frame-value frame 1) value)
      (setf (svref frame 1) value)))

#+sbcl
(progn
  (defvar *site-magic* nil "SB-VM::+QS-SITE-MAGIC+, once looked up.")

  (sb-ext:defglobal **site-data-cache** (make-array 1024 :initial-element nil)
    "RA -> SITE-DATA's answer, as (ra . data) conses (one store each, so a
thread reading one sees a whole entry), indexed by RA's low bits.
Emptied when a collection has run since (code can move): its epoch is
**SITE-DATA-EPOCH**.")
  (sb-ext:defglobal **site-data-epoch** nil)
  (declaim (type simple-vector **site-data-cache**))

  ;; On x86-64 the answer is two loads away: nothing to cache.
  #-x86-64 (declaim (inline site-data))
  #-x86-64
  (defun site-data (ra)
    "SITE-DATA-1's answer for RA, cached."
    (declare (type sb-ext:word ra))
    (unless (eq **site-data-epoch** sb-kernel::*gc-epoch*)
      (fill **site-data-cache** nil)
      (setq **site-data-epoch** sb-kernel::*gc-epoch*))
    (let* ((i (logand (ash ra -2) 1023))
	   (entry (svref **site-data-cache** i)))
      (if (and entry (= (the sb-ext:word (car entry)) ra))
	  (cdr entry)
	  (let ((data (site-data-1 ra)))
	    (setf (svref **site-data-cache** i) (cons ra data))
	    data))))

  #+x86-64 (declaim (inline site-data))
  #+x86-64
  (defun site-data (ra)
    "The address of the QS-SITE-MARK-n data after return address RA, or NIL.
An instruction's length isn't known without decoding it here, so a
site's call is followed at once by an 8-byte NOP whose displacement is
the data's distance from RA (src/sbcl-vops-x86-64.lisp).  SBCL's own
NOPs have none, or lead to no magic word."
    (declare (type sb-ext:word ra))
    (let ((magic (or *site-magic*
		     (setq *site-magic* (symbol-value (find-symbol "+QS-SITE-MAGIC+" "SB-VM")))))
	  (sap (sb-sys:int-sap ra)))
      (declare (type sb-ext:word magic))
      (when (= (sb-sys:sap-ref-32 sap 0) #x00841F0F) ; NOP DWORD PTR [RAX+RAX+disp32]
	(let ((distance (sb-sys:signed-sap-ref-32 sap 4)))
	  (and (/= distance 0)
	       (= (sb-sys:sap-ref-word sap distance) magic)
	       (+ ra distance))))))

  #-x86-64
  (defun site-data-1 (ra)
    "The address of the QS-SITE-MARK-n data after return address RA, or NIL.
A site's mark follows its call with nothing but moves between (a call of
one value has no branch), or a branch to them: so the mark is the first
B over the magic word, through other Bs, and any other branch or call
on the way means RA isn't a site's (a call that isn't a site, from
which the next site's mark could otherwise be reached)."
    (declare (type sb-ext:word ra))
    (let ((magic (or *site-magic*
		     (setq *site-magic* (symbol-value (find-symbol "+QS-SITE-MAGIC+" "SB-VM")))))
	  (pc ra))
      (declare (type sb-ext:word magic pc))
      (loop repeat 64
	    do (let ((inst (sb-sys:sap-ref-32 (sb-sys:int-sap pc) 0)))
		 (cond ((= (ldb (byte 6 26) inst) 5) ; B
			(when (= (sb-sys:sap-ref-word (sb-sys:int-sap pc) 4) magic)
			  (return (+ pc 4)))
			(incf pc (* 4 (- (ldb (byte 26 0) inst)
					 (if (logbitp 25 inst) (ash 1 26) 0)))))
		       ((or (= (ldb (byte 6 26) inst) #x25) ; BL
			    (= (logand inst #xff000010) #x54000000) ; B.cond
			    (= (logand inst #x7e000000) #x34000000) ; CBZ, CBNZ
			    (= (logand inst #x7e000000) #x36000000) ; TBZ, TBNZ
			    (= (logand inst #xfe000000) #xd6000000)) ; BR, BLR, RET
			(return nil))
		       (t (incf pc 4)))))))

  (defun stack-site-frames (&optional to-promoted (limit 0))
    "The frames of stack sites on the control stack, innermost first, out
to the base's frame, or with TO-PROMOTED to the first one a capture has
promoted (what is outside it is in its copy: CAPTURE-FRAMES stops there);
second, true if the walk stopped short of the base otherwise.  If LIMIT,
a prompt's cell of *FSTACK*, is on the stack, only those inside it."
    (declare (optimize speed) (type sb-ext:word limit))
    (let ((fp (sb-sys:sap-int (sb-kernel:current-fp)))
	  (base *base-fp*)
	  (limited (on-control-stack-p limit))
	  (frames '()))
      (declare (type sb-ext:word fp base))
      (loop
	(let ((caller (sb-sys:sap-ref-word (sb-sys:int-sap fp) 0))
	      (ra (sb-sys:sap-ref-word (sb-sys:int-sap fp) 8)))
	  (declare (type sb-ext:word caller ra))
	  (when (and limited (outside-p caller limit))
	    (return (values (nreverse frames) nil)))
	  (when (and (/= base 0) (not (outside-p base caller)))
	    (return (values (nreverse frames) (/= caller base))))
	  (unless (and (outside-p caller fp) (on-control-stack-p caller))
	    (return (values (nreverse frames) (/= base 0))))
	  (let ((data (site-data ra)))
	    (when data
	      (let ((frame (make-stack-frame caller data)))
		(push frame frames)
		(when (and to-promoted (stack-frame-value frame 1))
		  (return (values (nreverse frames) nil))))))
	  (setq fp caller)))))

  (declaim (inline stack-frame-word))
  (defun stack-frame-word (frame i)
    (declare (fixnum i))
    (sb-sys:sap-ref-word (sb-sys:int-sap (the sb-ext:word (stack-frame-data frame))) (* 8 i)))

  (declaim (inline stack-frame-location))
  (defun stack-frame-location (frame j)
    "The kind and the word of where the Jth value QS-SITE-MARK-n marks is
(0 the machine, 1 its cache, then the live variables; QS-SITE-LOCATION
in src/sbcl-vops.lisp)."
    (declare (type (unsigned-byte 32) j))
    (let ((kind (stack-frame-word frame (+ 4 (* 2 j)))))
      (when (= kind 3)
	(error "a continuation can't be captured here: a value of a frame isn't on the stack"))
      (values kind (stack-frame-word frame (+ 5 (* 2 j))))))

  (declaim (inline stack-slot-offset))
  (defun stack-slot-offset (kind word)
    "The byte offset from the frame pointer of the control stack slot that
KIND, 0 or 4, and WORD say (QS-SITE-LOCATION): negative on x86-64."
    (declare (type sb-ext:word word))
    (the fixnum
	 (cond ((= kind 4) (sb-c::mask-signed-field 63 word))
	       (t (let ((slot (sb-c:sc+offset-offset word)))
		    (declare (type (unsigned-byte 32) slot))
		    #+x86-64 (* -8 (1+ slot)) #-x86-64 (* 8 slot))))))

  ;; A value in a slot of the control stack (every one, so far: the copies
  ;; QS-STACK-COPY-n makes are boxed) is read and written at FP plus its
  ;; offset in words, as SB-DI's accessors do on arm64, without them.
  (defun stack-frame-value (frame j)
    (declare (optimize speed) (type stack-frame frame) (type (unsigned-byte 32) j))
    (multiple-value-bind (kind word) (stack-frame-location frame j)
      (ecase kind
	(4 (sb-kernel:%make-lisp-obj
	    (sb-sys:sap-ref-word (sb-sys:int-sap (the sb-ext:word (stack-frame-fp frame)))
				 (stack-slot-offset kind word))))
	(0 (if (= (sb-c:sc+offset-scn word) sb-vm:control-stack-sc-number)
	       (sb-kernel:%make-lisp-obj
		(sb-sys:sap-ref-word (sb-sys:int-sap (the sb-ext:word (stack-frame-fp frame)))
				     (stack-slot-offset kind word)))
	       (sb-di::sub-access-debug-var-slot (sb-sys:int-sap (stack-frame-fp frame)) word)))
	(1 (sb-kernel:code-header-ref
	    (sb-di::code-header-from-pc (sb-sys:int-sap (stack-frame-data frame)))
	    word))
	(2 (sb-kernel:make-lisp-obj word)))))

  (defun (setf stack-frame-value) (value frame j)
    (multiple-value-bind (kind word) (stack-frame-location frame j)
      (unless (or (= kind 0) (= kind 4))
	(error "a frame's cache isn't in a slot of the frame"))
      (if (or (= kind 4) (= (sb-c:sc+offset-scn word) sb-vm:control-stack-sc-number))
	  (setf (sb-sys:sap-ref-word (sb-sys:int-sap (the sb-ext:word (stack-frame-fp frame)))
				     (stack-slot-offset kind word))
		(sb-kernel:get-lisp-obj-address value))
	  (sb-di::sub-set-debug-var-slot (sb-sys:int-sap (stack-frame-fp frame)) word value)))
    value)

  (defun stack-frame-vector (frame)
    "FRAME's frame as a portable site pushes it: #(machine promoted site n live ...)."
    (declare (optimize speed) (type stack-frame frame))
    (let ((n (stack-frame-word frame 3)))
      (declare (type (unsigned-byte 32) n))
      (let ((v (make-array (+ 2 n))))
	(setf (svref v 0) (stack-frame-value frame 0)
	      (svref v 1) nil
	      (svref v 2) (stack-frame-word frame 1)
	      (svref v 3) (stack-frame-word frame 2))
	(loop for j from 2 below n
	      do (setf (svref v (+ 2 j)) (stack-frame-value frame j)))
	v))))

#-sbcl
(progn
  (defun stack-frame-value (frame j) (declare (ignore frame j)) nil)
  (defun (setf stack-frame-value) (value frame j) (declare (ignore frame j)) value)
  (defun stack-frame-vector (frame) frame))

(defun frames-inside (prompt)
  "Fresh copies of the frames inside PROMPT (an *FSTACK* frame),
innermost first."
  (loop with inside = '()
	for frame in (current-frames nil prompt)
	until (eq frame prompt)
	collect (let ((v (if (stack-frame-p frame) (stack-frame-vector frame) frame)))
		  (prog1 (fresh-frame v inside) (push v inside)))))

(defvar *rewinding* '()
  "While a continuation's frames are rebuilt: the winders being re-entered,
whose befores run as their frames are rebuilt.")

(defun continue-frame (frame value)
  "Continue FRAME, not an extent's nor a :K, with what its call returned."
  (let ((head (svref frame 0)))
    (if (eq head :resume)
	(apply (svref frame 2) value (coerce (subseq frame 3) 'list))
	(apply head (svref frame 2) (cons value frame) (make-list (svref frame 3))))))

(defun resume-frame (frame inner)
  "Re-establish FRAME, an extent's, around INNER, a thunk computing what
the frame's call returns, then continue the frame."
  (let ((head (svref frame 0)))
    (case head
      (:winder (let ((winder (svref frame 2)))
		 (when (member winder *rewinding* :test #'eq)
		   (qs::with-stack-kept (funcall (car winder))))
		 (winder-extent winder inner)))
      (:handler (handler-extent (car (svref frame 2)) (cdr (svref frame 2)) inner))
      (:handlers (handlers-extent (svref frame 2) inner))
      (:extent (call-in-extent (svref frame 2) inner))
      (:escape (let ((tag (svref frame 2)))
		 (with-escape-catch (tag) (with-frame (frame) (funcall inner)))))
      (:prompt (prompt-extent (vector :prompt nil (svref frame 2) (svref frame 3) *winders*) inner))
      (:barrier (let ((what (svref frame 2)))
		  (if (consp what)	; (:reason . text)
		      (qs:scheme-error "~A" (cdr what))
		      (qs:scheme-error "a continuation can't be re-entered through ~A: it's written in Lisp"
				       what))))
      (t (funcall *frame-resumer* frame inner)))))

(defun next-extent (frames)
  "The tail of FRAMES, innermost first, that starts with the first whose
extent is its own (EXTENT-FRAME-P)."
  (let ((promoted (and frames (svref (car frames) 1))))
    (if (car promoted)			; a capture found it
	(if (consp (car promoted)) (car promoted) '())
	(member-if #'extent-frame-p frames))))

(defun resume-frames (frames end inner)
  "Continue FRAMES, innermost first, up to its tail END, one after the
other, with what INNER, a thunk, returns.  Those still waiting are one
item of *FSTACK*, not calls in progress: re-entering a continuation costs
the frames it goes on to, not all it has."
  (let ((values '()) (value nil))
    (flet ((next (thunk)
	     (let ((packed (vector :frames nil frames end)))
	       (declare (dynamic-extent packed))
	       ;; only call-with-values' consumer takes more than one
	       (if (eq (svref (car frames) 0) :k)
		   (setq values (multiple-value-list (with-frame (packed) (funcall (the function thunk)))))
		   (setq value (with-frame (packed) (funcall (the function thunk))))))))
      (next inner)
      (loop
	(let ((frame (pop frames)))
	  (flet ((go-on () (if (eq (svref frame 0) :k)
			       (apply (the function (svref frame 2)) values)
			       (continue-frame frame value))))
	    (declare (dynamic-extent #'go-on))
	    (when (eq frames end) (return (go-on)))
	    (next #'go-on)))))))

(defun rebuild-frames (frames values)
  "Re-establish FRAMES, innermost first, and return VALUES to the
innermost."
  (let ((stretches '()))		; outermost first: a frame, or (frames . end)
    (loop while frames
	  do (let ((extent (next-extent frames)))
	       (unless (eq extent frames) (push (cons frames extent) stretches))
	       (when extent (push (car extent) stretches))
	       (setq frames (cdr extent))))
    (labels ((rebuild (stretches)
	       (cond ((null stretches)
		      (if (and values (eq (car values) +call-in+))
			  (funcall (the function (cadr values))) ; CALL-IN-CONTINUATION's thunk
			  (values-list values)))
		     ((consp (car stretches))
		      (resume-frames (car (car stretches)) (cdr (car stretches))
				     (lambda () (rebuild (cdr stretches)))))
		     (t (resume-frame (car stretches) (lambda () (rebuild (cdr stretches))))))))
      (rebuild stretches))))

(defun shared-winders (a b)
  "The winders lists A and B (innermost first) have in common at their
outer ends, innermost first."
  (let ((ra (reverse a)) (rb (reverse b)) (shared '()))
    (loop while (and ra rb (eq (car ra) (car rb)))
	  do (push (pop ra) shared) (pop rb))
    shared))

(defun reenter (frames winders values shared)
  ;; Throwing to the base ran the afters of the winders that were active
  ;; but for SHARED, which the continuation's WINDERS end with.  The
  ;; befores of the others run as their frames are rebuilt, outermost
  ;; first, inside the frames outside them (a catch, say, that a before
  ;; throws to).
  (let ((*rewinding* (butlast winders (length shared))))
    (rebuild-frames frames values)))

(defun check-no-barrier (here)
  "Signal an error if a :BARRIER frame that blocks escapes too, #(:barrier
promoted name :escapes), is pushed since HERE, a tail of *FSTACK*: a
continuation can't leave such a barrier (Guile's
with-continuation-barrier).  Other barriers only block re-entry."
  (loop for s on *fstack*
	until (eq s here)
	when (and (vectorp (car s)) (eq (svref (car s) 0) :barrier)
		  (> (length (car s)) 3) (eq (svref (car s) 3) :escapes))
	  do (qs:scheme-error "a continuation can't cross the continuation barrier of ~A"
			      (svref (car s) 2))))

(defun full-call/cc (f)
  (multiple-value-bind (frames rebuildable) (capture-frames)
    (let ((winders *winders*)
	  (live (list t))
	  (here *fstack*)
	  (tag (list 'continuation)))
      (flet ((k (&rest values)
	       ;; asked its identity (CONTINUATION=)
	       (when (and values (eq (car values) :quasischeme-continuation-query))
		 (return-from k (cons frames winders)))
	       (setq *shared-winders* '())
	       (flet ((reenter-it ()
			(cond ((and rebuildable *base-tag*)
			       (let ((shared (shared-winders *winders* winders)))
				 (setq *shared-winders* shared)
				 ;; a base no longer there (re-entered from a
				 ;; winder's after during an escape): an error a
				 ;; handler can catch
				 (handler-case (throw *base-tag* (lambda () (reenter frames winders values shared)))
				   (control-error () (error 'continuation-not-reentrant)))))
			      (t (error 'continuation-not-reentrant)))))
		 (if (car live)
		     (progn
		       (check-no-barrier here)
		       ;; its extent's catch, unless the stack was rebuilt
		       ;; around it since (a re-entry rebuilds frames, not
		       ;; catches): a missing tag is an error before anything
		       ;; unwinds, and then the continuation is re-entered
		       (handler-case (throw tag (values-list values))
			 (control-error () (reenter-it))))
		     (reenter-it)))))
	(when *continuation-hook* (funcall *continuation-hook* #'k (caller-frame)))
	(unwind-protect (block done
			  ;; what is thrown may ask for a thunk called here
			  (multiple-value-call #'call-in-or-values
			    (catch tag (return-from done (funcall f #'k)))))
	  (setf (car live) nil))))))



;;; Delimited continuations: prompts, as Guile has them (call-with-prompt,
;;; abort-to-prompt), and Racket and SRFI 226 too.  A prompt is a frame,
;;; #(:prompt promoted catch-tag handler winders), with a catch of its
;;; own: aborting to it copies the frames pushed since (the continuation
;;; up to the prompt, not including it) and throws to the catch, whose
;;; afters run on the way; the handler is then called with a composable
;;; continuation.  Calling one rebuilds its frames on top of the current
;;; stack, as RESUME-FRAME does when a full continuation is re-entered,
;;; and returns what the outermost of them returns: there is no throw to
;;; a base, since the frames outside are the caller's own.

(defvar +keep-prompt+ (list :keep-prompt)
  "Thrown to a prompt as (+KEEP-PROMPT+ . thunk): the prompt stays, and
THUNK runs inside it (a delimited continuation applied, ABORT-TO-PROMPT/KEEP).")

(defun prompt-extent (frame thunk)
  "Call THUNK inside prompt FRAME; on an abort to it, call its handler with
the composable continuation and the abort's values -- or, for an abort
that keeps the prompt, run its thunk inside it."
  (loop
    (let ((abort (catch (svref frame 2)
		   (return-from prompt-extent (with-frame (frame) (funcall thunk))))))
      (if (and (consp abort) (eq (car abort) +keep-prompt+))
	  (setq thunk (cdr abort))
	  (return (apply (svref frame 3) abort))))))

(defun abort-to-prompt/keep (prompt thunk)
  "Unwind to PROMPT, a prompt frame, keeping it, and run THUNK inside it."
  (throw (svref prompt 2) (cons +keep-prompt+ thunk)))

(defun call-with-prompt (tag thunk handler)
  (let ((frame (vector :prompt nil (heap-cons 'prompt tag) handler *winders*)))
    (declare (dynamic-extent frame))
    (prompt-extent frame thunk)))

(defun find-prompt (tag)
  (dolist (frame *fstack*)
    (when (and (vectorp frame) (eq (svref frame 0) :prompt) (eq (cdr (svref frame 2)) tag))
      (return frame))))

(defun fresh-frame (frame &optional (inside '()))
  "A copy of FRAME, unpromoted: what is outside it when it's rebuilt is
another continuation than when it was captured.  INSIDE is the frames
inside it being copied too."
  (let ((copy (copy-frame frame inside)))
    (setf (svref copy 1) nil)
    copy))

(defvar *outermost-composed* nil
  "While a composable continuation's frames are rebuilt: the outermost,
just inside the prompt it was captured up to.")

(defun compose-continuation (frames winders values)
  "Rebuild FRAMES (innermost first) on top of the current continuation,
running the befores of their WINDERS, outermost first, and return
VALUES to the innermost."
  (let* ((frames (mapcar #'fresh-frame frames))
	 (*outermost-composed* (car (last frames)))
	 ;; their befores run as their frames are rebuilt
	 (*rewinding* winders))
    (rebuild-frames frames values)))

(defun abort-to-prompt (tag &rest values)
  (let ((prompt (find-prompt tag)))
    (unless prompt
      (qs:scheme-error "abort-to-prompt: no prompt with tag ~S in the current continuation" tag))
    (let* ((frames (frames-inside prompt))
	   (winders (ldiff *winders* (svref prompt 4)))
	   (full *full-continuations*))
      (flet ((k (&rest values)
	       (unless full
		 (qs:scheme-error "a delimited continuation can't be called without full continuations"))
	       (compose-continuation frames winders values)))
	(throw (svref prompt 2) (cons #'k values))))))

(defun continuation= (a b)
  "Whether continuations A and B are the same continuation: captured with
nothing pushed or wound between (as a call in tail position is).
SRFI 226's sample implementation tells tail calls so."
  (or (eq a b)
      (and (functionp a) (functionp b)
	   (let ((ia (ignore-errors (funcall a :quasischeme-continuation-query)))
		 (ib (ignore-errors (funcall b :quasischeme-continuation-query))))
	     (and (consp ia) (consp ib)
		  (eq (car ia) (car ib)) (eq (cdr ia) (cdr ib)))))))

;;; What the transformation's output uses.  Each takes Scheme
;;; expressions, translated in place by the translator, and quoted data.

(defmacro %site (frame call &environment env)
  "Make CALL with FRAME, a (vector machine '() site n live ...) form,
pushed: both on the stack.  Or, for a stack site (see \"Stack sites\"),
make CALL and mark where FRAME's values are."
  (if (and (stack-sites-here-p env) (macroexpand-1 '%in-machine env)
	   (consp frame) (eq (car frame) 'vector) (>= (length frame) 5)
	   (typep (fourth frame) 'fixnum) (typep (fifth frame) 'fixnum)
	   ;; a mark takes the machine, its cache and the live variables
	   (<= (+ 2 (length (nthcdr 5 frame)))
	       (symbol-value (find-symbol "+QS-SITE-MARK-ARITY+" "SB-VM"))))
      (destructuring-bind (machine promoted site n &rest live) (cdr frame)
	(declare (ignore promoted))
	(let* ((k (+ 2 (length live)))
	       (copy (find-symbol (format nil "QS-STACK-COPY-~D" k) "SB-VM"))
	       (mark (find-symbol (format nil "QS-SITE-MARK-~D" k) "SB-VM"))
	       (copies (loop repeat k collect (gensym "STACK")))
	       (value (gensym "VALUE")))
	  ;; the machine, its cache (NIL) and the live variables, copied to
	  ;; the stack; one value, as a site's is assigned or ignored, and a
	  ;; call of one value has no branch before the mark (SITE-DATA)
	  `(multiple-value-bind ,copies (,copy ,machine nil ,@live)
	     (let ((,value ,call))
	       (,mark ,site ,n ,@copies)
	       ,value))))
      (let ((f (gensym "FRAME")))
	`(let ((,f ,frame))
	   (declare (dynamic-extent ,f))
	   (with-pushed-frame (,f) ,call)))))

(defmacro %machine (entry dispatch &rest statements &environment env)
  "A machine's body: STATEMENTS (expressions, and quoted symbols as
labels), entered at the start if ENTRY is 0, else at the label
DISPATCH, '((site . label) ...), gives for site ENTRY, where statements
restore the site's live variables and continue after it."
  (let* ((lazy (eq (macroexpand-1 '%lazy-entry env) entry))
	 (statements (if lazy (without-resumptions statements (second dispatch)) statements))
	 (body `(block %machine
		  (tagbody
		     ,@(unless lazy
			 `((case ,entry
			     ,@(loop for (site . label) in (second dispatch)
				     collect `(,site (go ,label))))))
		     ,@(mapcar (lambda (s)
				 (if (and (consp s) (eq (car s) 'quote)) (second s) s))
			       statements)))))
    (if (stack-sites-here-p env)
	`(symbol-macrolet ((%in-machine t))
	   ,body)
	body)))

;;; Resuming, compiled when it first happens (docs/continuations.md).  A
;;; machine's entries for its sites, each of which restores the site's
;;; live variables and jumps into the middle of the machine, are what
;;; makes it slow to compile: every variable has as many definitions as
;;; sites, all of which meet after each.  Most programs never resume most
;;; of their machines.  So a machine is compiled without them, and entered
;;; anywhere but its start, goes on in a whole copy of itself, which is
;;; compiled then.  The frames that copy's calls push are its own.

(defvar *lazy-resumption* :unknown
  "Whether to compile a machine's entries for its sites when one of its
frames is first resumed, rather than with the machine:
QUASISCHEME_LAZY_RESUMPTION=0 says not.  Read once per process.")

#+sbcl (pushnew (lambda () (setq *lazy-resumption* :unknown)) sb-ext:*init-hooks*)

(defun lazy-resumption-p ()
  (when (eq *lazy-resumption* :unknown)
    (setq *lazy-resumption* (not (equal (uiop:getenv "QUASISCHEME_LAZY_RESUMPTION") "0"))))
  *lazy-resumption*)

(defstruct (lazy-machine (:constructor make-lazy-machine (&key source procedures))
			 (:constructor packed-lazy-machine (atoms codes)))
  "A machine's whole copy: FUNCTION, once SOURCE, a lambda expression, is
compiled, and before that NIL.  In SOURCE, PROCEDURES are to be called
through variables (CALL-THROUGH-VARIABLES).  In a compiled file they are,
and SOURCE is packed: ATOMS and CODES (PACK-SOURCE)."
  (function nil) source (procedures '()) (atoms nil) (codes nil))

(defvar *pack-resumptions* nil
  "True while a file is compiled in which machines are to be compiled when
first resumed, as in memory: the code of a loaded file (src/code-cache.lisp).
A compiled library has them compiled: packed, they take more room, by a
third in Racket's (notes/QSM-6.13.md).")

;;; Source kept in a compiled file: the atoms in it, each once, and bytes
;;; that say how it's made of them.  Loaded with the file, it's two
;;; vectors, not a list a cons at a time.  The file's loader keeps what's
;;; the same object in it so (a constant that the procedure and its copy
;;; share, an uninterned variable).

(defun pack-source (form)
  "FORM as a vector of its atoms and one of bytes, FORM in prefix order: 0
for NIL, 1 for a cons, whose car and cdr follow, and N + 2 for atom N, in
base 128, all but the last digit with 128 added."
  (let ((atoms (make-array 64 :adjustable t :fill-pointer 0))
	(numbers (make-hash-table :test 'eql))
	(codes (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((code (n)
	     (let ((digits (loop collect (ldb (byte 7 0) n) do (setq n (ash n -7)) until (zerop n))))
	       (loop for (d . more) on (nreverse digits)
		     do (vector-push-extend (if more (+ d 128) d) codes)))))
      (labels ((pack (x)
		 (loop while (consp x)
		       do (code 1) (pack (car x)) (setq x (cdr x)))
		 (if (null x)
		     (code 0)
		     (code (+ 2 (or (gethash x numbers)
				    (setf (gethash x numbers) (vector-push-extend x atoms))))))))
	(pack form)))
    (values (coerce atoms 'simple-vector) (coerce codes '(simple-array (unsigned-byte 8) (*))))))

(defun unpack-source (atoms codes)
  "The form PACK-SOURCE packed."
  (declare (type simple-vector atoms) (type (simple-array (unsigned-byte 8) (*)) codes))
  (let ((i 0))
    (declare (fixnum i))
    (labels ((code ()
	       (let ((n 0))
		 (declare (fixnum n))
		 (loop (let ((b (aref codes i)))
			 (incf i)
			 (setq n (+ (ash n 7) (logand b 127)))
			 (when (< b 128) (return n))))))
	     (unpack (n)
	       (cond ((= n 0) nil)
		     ((= n 1)
		      (let* ((head (list (unpack (code)))) (tail head))
			(loop (let ((n (code)))
				(if (= n 1)
				    (setf (cdr tail) (list (unpack (code))) tail (cdr tail))
				    (return (setf (cdr tail) (unpack n))))))
			head))
		     (t (svref atoms (- n 2))))))
      (unpack (code)))))

;;; What the forms around one say to its macros, as local symbol macros:
;;; SBCL compiles a MACROLET's functions, a third of the time a small form
;;; took.  %LAZY-ENTRY is the entry parameter of the machine around it that
;;; has no entries for its sites, if one does (%LAZILY); %LAZY-DECLARATIONS
;;; quotes the declarations around the top-level form (NOTE-DECLARATIONS),
;;; for the machines in it compiled later.
(define-symbol-macro %lazy-entry nil)
(define-symbol-macro %lazy-declarations nil)

(defun without-resumptions (statements dispatch)
  "A machine's STATEMENTS without those that resume the sites of DISPATCH:
a label, a %resume and a %go for each."
  (let ((labels (mapcar #'cdr dispatch)) (out '()))
    (loop while statements
	  do (let ((s (pop statements)))
	       (if (and (consp s) (eq (car s) 'quote) (member (second s) labels :test #'eq))
		   (setq statements (cddr statements))
		   (push s out))))
    (nreverse out)))

(defmacro %lazily (entry resumption machine &rest free-and-body &environment env)
  "The body of a machine, the last of FREE-AND-BODY, whose other forms are
the variables it closes over, or #'NAME for a procedure bound around it.
MACHINE is '(name parameter ...).  In a file being compiled, the body
itself, unless *PACK-RESUMPTIONS*."
  (let ((free (butlast free-and-body))
	(body (car (last free-and-body)))
	(name (car (second machine)))
	(parameters (cdr (second machine))))
    (if (or (not (lazy-resumption-p)) (and *compile-file-truename* (not *pack-resumptions*))
	    (notevery #'symbolp (list entry resumption))
	    (notevery (lambda (x) (or (symbolp x) (function-name-form-p x))) free))
	body
	(let* ((procedures (loop for x in free
				 when (consp x) collect (cons (second x) (gensym (string (second x))))))
	       (variables (mapcar (lambda (x) (if (consp x) (cdr (assoc (second x) procedures)) x)) free))
	       (lazy (make-lazy-machine
		      :procedures procedures
		      :source `(lambda (,entry ,resumption ,@variables)
				 (declare (ignorable ,@variables) (function ,@(mapcar #'cdr procedures))
					  ,@(second (macroexpand-1 '%lazy-declarations env)))
				 (labels ((,name (,entry ,resumption ,@parameters)
					    (declare (ignorable ,@parameters))
					    ,body))
				   (,name ,entry ,resumption ,@(mapcar (constantly nil) parameters)))))))
	  (flet ((resumed (lazy)
		   `(funcall (the function (or (lazy-machine-function ,lazy) (force-machine ,lazy)))
			     ,entry ,resumption ,@free)))
	    `(if (eql ,entry 0)
		 (symbol-macrolet ((%lazy-entry ,entry)) ,body)
		 ,(if *compile-file-truename*
		      (multiple-value-bind (atoms codes)
			  (pack-source (call-through-variables (lazy-machine-source lazy) procedures))
			(let ((variable (gensym "LAZY")))
			  `(let ((,variable (load-time-value (packed-lazy-machine ',atoms ',codes) t)))
			     ,(resumed variable))))
		      (resumed `',lazy))))))))

(defun function-name-form-p (x)
  "Whether X is #'NAME."
  (and (consp x) (eq (car x) 'function) (consp (cdr x)) (symbolp (second x)) (null (cddr x))))

(defun call-through-variables (form procedures)
  "FORM, generated Lisp code, with the functions in PROCEDURES, an alist
of names and variables, taken from the variables: #'NAME and (NAME ...).
The names are unique ones, bound nowhere in FORM as functions; a variable
may have one's name (a closure's copy of a variable: OVER-COPIES)."
  (labels ((walk (x)
	     (cond ((atom x) x)
		   ((eq (car x) 'quote) x)
		   ((function-name-form-p x) (or (cdr (assoc (second x) procedures :test #'eq)) x))
		   ((and (eq (car x) 'lambda) (consp (cdr x))) `(lambda ,(cadr x) ,@(walk-list (cddr x))))
		   ((and (member (car x) '(let let*)) (consp (cdr x)) (listp (cadr x)))
		    `(,(car x) ,(mapcar (lambda (b) (if (consp b) (cons (car b) (walk-list (cdr b))) b)) (cadr x))
		      ,@(walk-list (cddr x))))
		   (t (let ((variable (and (symbolp (car x)) (cdr (assoc (car x) procedures :test #'eq)))))
			(if variable
			    (list* 'funcall variable (walk-list (cdr x)))
			    (walk-list x))))))
	   (walk-list (x)
	     ;; X's elements, each a form; not X as a call
	     (if (atom x)
		 x
		 (let ((a (walk (car x))) (d (walk-list (cdr x))))
		   (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))))
    (if procedures (walk form) form)))

(declaim (notinline force-machine))
(defun force-machine (lazy)
  "LAZY's function, compiled.  Two threads may both compile it: either's
will do.  Its source isn't kept."
  (let ((source (lazy-machine-source lazy)) (atoms (lazy-machine-atoms lazy)) (codes (lazy-machine-codes lazy)))
    (or (lazy-machine-function lazy)
	(prog1 (setf (lazy-machine-function lazy)
		     (call-with-full-policy
		      (lambda ()
			(compile-lifted (if source
					    (call-through-variables source (lazy-machine-procedures lazy))
					    (unpack-source atoms codes))))))
	  (setf (lazy-machine-source lazy) nil (lazy-machine-atoms lazy) nil (lazy-machine-codes lazy) nil)))))

(defmacro %return (x) `(return-from %machine ,x))

;;; A tail call that keeps its caller's frame: Guile's prompts and fluid
;;; bindings are instructions in the caller, whose frame a backtrace shows
;;; while the body runs, so a tail call that establishes one isn't merged
;;; (src/guile/stacks.lisp).

(declaim (notinline keep-frame-point))
(defun keep-frame-point () nil)

(defmacro %keep-frame (call) `(multiple-value-prog1 ,call (keep-frame-point)))

(defvar *keep-frame-operator-p* (constantly nil)
  "A function of a call's operator (transformed): true if a call of it
in tail position keeps the caller's frame.")

(defun keep-frame (x)
  (if (and (consp x) (funcall *keep-frame-operator-p* (car x)))
      `(%keep-frame ,x)
      x))

(defun keep-tail-frames (e)
  "E, a transformed body, with its tail calls that keep frames marked."
  (cond ((atom e) e)
	((quote-form-p e) e)
	((keyword-p (car e) "IF")
	 `(,(car e) ,(cadr e) ,(keep-tail-frames (caddr e)) ,@(mapcar #'keep-tail-frames (cdddr e))))
	((keyword-p (car e) "BEGIN") (append (butlast e) (list (keep-tail-frames (car (last e))))))
	((lambda-form-p (car e))
	 `((,(caar e) ,(cadar e) ,(keep-tail-frames (caddar e))) ,@(cdr e)))
	((keyword-p (car e) "LETREC") `(,(car e) ,(cadr e) ,(keep-tail-frames (caddr e))))
	(t (keep-frame e))))

;;; SBCL compiles a top-level form, closures and all, as one component,
;;; and some of its costs grow with the product of the component's
;;; functions and blocks.  On arm64 and x86-64, with DEBUG >= 1 and
;;; DEBUG >= SPEED, each function saves its binding stack pointer in a
;;; stack slot live across the whole component (INSERT-DEBUG-CATCH), so
;;; the register allocator's tables are #functions x #blocks.
(defparameter *full-policy*
  '(optimize #+sbcl (sb-c::insert-debug-catch 0)))

(defun call-with-full-policy (thunk)
  "Call THUNK, which compiles full-continuation code, under *FULL-POLICY*.
The global policy is bound, rather than a compilation unit made: THUNK
may also run the code it compiles, and leave by a non-local exit (a
program's exit), which a compilation unit would report as aborted."
  #+sbcl (let ((sb-c::*policy* (sb-c::process-optimize-decl *full-policy* sb-c::*policy*)))
	   (funcall thunk))
  #-sbcl (funcall thunk))

(defmacro %lifted (lambda)
  "LAMBDA, a closed procedure, compiled on its own (its own component),
when it's first called (LAZY-RESUMPTION-P).  Compiled with EVAL or
COMPILE, it's COMPILE-LIFTED's: one too big for SBCL (past arm64's
branch reach) is compiled again with frames pushed out of line, or
interpreted.  In COMPILE-FILE (the Guile mode's module cache) the file is
compiled again so (src/guile/cache.lisp)."
  (cond (*compile-file-truename*
	 `(load-time-value (locally (declare ,*full-policy*) ,lambda) t))
	((lazy-resumption-p)
	 (let ((lazy (make-lazy-machine :source `(locally (declare ,*full-policy*) ,lambda))))
	   `(the function (or (lazy-machine-function ',lazy) (force-machine ',lazy)))))
	(t `(load-time-value (compile-lifted '(locally (declare ,*full-policy*) ,lambda)) t))))

(defun compile-lifted (form)
  "The function FORM, a closed lambda expression, evaluates to: compiled,
or compiled with *COMPACT-FRAMES*, or interpreted, whichever works first.
ECL compiles through C, a third of a second for the smallest, and what's
around FORM is bytecode there (EVAL), so FORM is too."
  #+ecl (evaluate-in-ecl form)
  #-ecl
  (flet ((try (compact)
	   (let ((*compact-frames* compact) (*error-output* (make-broadcast-stream)))
	     (handler-bind ((warning #'muffle-warning))
	       (multiple-value-bind (f warnings failure)
		   (handler-case (compile nil `(lambda () ,form))
		     (error () (values nil t t)))
		 (declare (ignore warnings))
		 (and f (not failure) (funcall f)))))))
    (or (try nil) (try t)
	#+sbcl (let ((sb-ext:*evaluator-mode* :interpret)) (eval form))
	#-sbcl (eval form))))
(defmacro %go (label) `(go ,(second label)))
(defmacro %ignorable (&rest variables)
  "Refer to VARIABLES, which a machine may not otherwise (its value and
frame parameters): no unused-variable style warnings."
  `(progn ,@variables nil))

;;; A resumed site's value and live variables, all from one call out of
;;; line, which only resuming runs.  One each, inline SVREFs of the frame
;;; made SBCL's compile time grow exponentially with the number of sites
;;; (a body of 20 calls took 16 s), and calls kept the frame's parameter
;;; live across them, and so stored as the machine was entered, resumed
;;; or not.
(declaim (notinline resumed-values))
(defun resumed-values (resumption)
  "RESUMPTION is (value . frame), RESUME-FRAME's."
  (values-list (cons (car resumption) (coerce (subseq (cdr resumption) 4) 'list))))

(defmacro %resume (resumption n &rest assignments)
  "Make ASSIGNMENTS, in which (%resumed 0) is the value RESUMPTION, a
machine's second argument, returns to its site, and (%resumed i) the Ith
of its N live variables."
  (let ((values (loop repeat (1+ n) collect (gensym "V"))))
    `(multiple-value-bind ,values (resumed-values ,resumption)
       (declare (ignorable ,@values))
       ,@(labels ((walk (x)
		    (cond ((or (atom x) (eq (car x) 'quote)) x)
			  ((eq (car x) '%resumed) (nth (second x) values))
			  (t (cons (walk (car x)) (walk (cdr x)))))))
	   (mapcar #'walk assignments)))))

;;; ------------------------------------------------------------------
;;; Which calls may capture

(defvar *full-continuations* t
  "True (the default) to compile with full, re-entrant continuations;
false for escape-only ones (call/cc as a catch, a continuation usable
only during the extent of its call), which compile a little faster and
run a little faster in code that calls unknown procedures in loops.")

(defparameter *full-replacements*
  '(("call-with-current-continuation" . "%full-call/cc")
    ("call/cc" . "%full-call/cc")
    ("dynamic-wind" . "%full-dynamic-wind")
    ("call-with-values" . "%full-call-with-values")
    ("map" . "%full-map")
    ("for-each" . "%full-for-each")
    ("vector-map" . "%full-vector-map")
    ("vector-for-each" . "%full-vector-for-each")
    ("string-map" . "%full-string-map")
    ("string-for-each" . "%full-string-for-each"))
  "Primitives that call procedures, and their frame-aware versions.")

(defparameter *calling-primitives*
  '("apply" "call-with-current-continuation" "call/cc" "dynamic-wind"
    "call-with-values" "map" "for-each" "%full-call/cc" "%full-dynamic-wind" "%full-call-with-values"
    "%full-map" "%full-for-each" "%call-with-frame"
    "%full-vector-map" "%full-vector-for-each" "%full-string-map" "%full-string-for-each"
    "%escape-call/cc" "%guarded-escape-call/cc" "%parametric-call" "call-with-prompt" "abort-to-prompt"
    "vector-map" "vector-for-each" "string-map" "string-for-each"
    "with-exception-handler" "raise" "raise-continuable" "force"
    "call-with-port" "call-with-input-file" "call-with-output-file"
    "with-input-from-file" "with-output-to-file" "eval" "load"
    "list-sort" "vector-sort" "vector-sort!" "find" "filter" "partition"
    "fold-left" "fold-right" "remp" "memp" "assp" "exists" "for-all"
    "member" "assoc" "hashtable-update!" "make-parameter" "%parameterize"
    "call-with-string-output-port" "call-with-bytevector-output-port"
    "call-with-output-string" "with-output-to-string" "with-input-from-string")
  "Primitives that may call a procedure, so that a call to one is a
call site like any other.  Calls to every other primitive are not.")

(defparameter *barrier-primitives*
  '("force" "call-with-port" "call-with-input-file" "call-with-output-file"
    "with-input-from-file" "with-output-to-file"
    "list-sort" "vector-sort" "vector-sort!" "find" "filter" "partition"
    "fold-left" "fold-right" "remp" "memp" "assp" "exists" "for-all"
    "member" "assoc" "hashtable-update!" "make-parameter"
    "call-with-string-output-port" "call-with-bytevector-output-port"
    "call-with-output-string" "with-output-to-string" "with-input-from-string")
  "Calling primitives with no frame-aware version, which do something
after the procedure they call returns: calls to them are made in a
barrier frame (%BARRIER).  member and assoc only with a predicate.")

(defparameter *adapter-primitives*
  '("void" "gensym" "symbol-value" "set-symbol-value!" "lisp-keyword?"
    "host-literal?" "pretty-print")
  "Host primitives of psyntax's adapter (src/psyntax.lisp), which call
no procedure.")

(defvar *primitive-names* nil)

(defun keyword-p (x name)
  (and (symbolp x) (string= (symbol-name x) name)))

(defun scheme-symbol-p (x)
  "Whether X is a Scheme variable: a symbol of SCHEME, or a lexical
MAKE-LEXICAL made."
  (and (symbolp x) x
       (or (eq (symbol-package x) (find-package "SCHEME"))
	   (and (null (symbol-package x)) (get x 'scheme-lexical)))))

(defun primitive-names ()
  (or *primitive-names*
      (let ((table (make-hash-table :test 'equal)))
	(dolist (s (all-primitive-names)) (setf (gethash (qs:scheme-symbol-name s) table) t))
	(dolist (p qs-r6rs:*primitives*) (setf (gethash (car p) table) t))
	(dolist (p *full-replacements*)
	  (setf (gethash (car p) table) t (gethash (cdr p) table) t))
	(setf (gethash "%call-with-frame" table) t (gethash "%escape-call/cc" table) t
	      (gethash "%guarded-escape-call/cc" table) t (gethash "%note-downward" table) t
	      (gethash "call-with-prompt" table) t (gethash "abort-to-prompt" table) t)
	(dolist (name *adapter-primitives*) (setf (gethash name table) t))
	(dolist (name *registered-primitive-names*) (setf (gethash name table) t))
	(setq *primitive-names* table))))

(defvar *registered-primitive-names* '()
  "Host primitives other layers define (src/guile/) that call no
procedure, so that calls to them aren't call sites.")

(defun register-primitive-names (names)
  (setq *registered-primitive-names* (union names *registered-primitive-names* :test #'string=)
	*primitive-names* nil))

(defun primitive-name (x)
  "The name of primitive X, if X refers to one: a host global with a
primitive's name (psyntax renames everything else), or (primitive x)."
  (cond ((and (consp x) (keyword-p (car x) "PRIMITIVE")) (qs:scheme-symbol-name (cadr x)))
	((scheme-symbol-p x)
	 (let ((name (qs:scheme-symbol-name x)))
	   ;; %builtin:NAME is R5RS's NAME where the host's NAME is an
	   ;; extension of it (src/psyntax.lisp, DEFINE-BUILTIN-ALIAS)
	   (when (and (> (length name) 9) (string= name "%builtin:" :end1 9))
	     (setq name (subseq name 9)))
	   (and (gethash name (primitive-names)) name)))))

(defvar *assumed-safe-variables* nil
  "NIL, or a hash table of the variables, a parametric F's parameters,
taken to hold safe procedures (callers check it: %parametric-call).")

(defvar *assume-safe-parameters* nil
  "True while FIND-SAFE-PROCEDURES takes every safe parameter candidate as
holding a safe procedure, whatever its calls pass (CLONE-PARAMETRIC-
PROCEDURES).")

(defvar *known-procedures* nil
  "A hash table of the lexical variables, in the top-level form being
transformed, bound once and for all to a lambda, to the lambda; or NIL.")

(defvar *downward-parameters* nil
  "A hash table of the known procedures' variables to a list saying, for
each parameter, whether the procedure only calls it or passes it on to
such a parameter (see FIND-DOWNWARD-PARAMETERS); or NIL.")

(defvar *downward-parameter-uses* nil
  "With *DOWNWARD-PARAMETERS*: a hash table of the known procedures'
variables to a list saying, for each downward parameter, the top-level
procedures' parameters it is passed to ((operator . position) ...).")

(defvar *downward-uses* :none
  "While a list, the top-level procedures' parameters ONLY-CALLED-P found
the variable passed to.")

(defvar *top-level-downward* '()
  "While the definitions in a top-level form are transformed, ((definition
. flags) ...): their procedures' downward parameters.")

(defvar *safe-procedures* nil
  "A hash table of the lexical variables, in the top-level form being
transformed, that are bound to procedures that can't capture a
continuation (see FIND-SAFE-PROCEDURES); or NIL.")

;;; Across top-level forms (docs/optimizations.md, ideas 3 and 9): a
;;; procedure a top-level definition makes, whose lambda can't capture,
;;; is recorded in *SAFE-FUNCTIONS* as the definition runs (NOTE-SAFE-
;;; DEFINITIONS wraps it in %note-safe).  A language mode whose top-level
;;; variables are reached by forms the transformation can't see into
;;; (Guile mode's (%guile-ref site)) says, through *SAFE-OPERATOR-HOOK*,
;;; when such a form is one of those procedures and will stay so; then a
;;; call of it isn't a capture site.  Guix's package definitions call
;;; record constructors so, and with every such call a site their code
;;; was ten times bigger.

(defvar *safe-functions* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "Procedures a top-level definition made of a lambda that can't capture.")

(defvar *safe-operator-hook* nil
  "NIL, or a function of an operator form (not a symbol): true if the form
evaluates to one of *SAFE-FUNCTIONS*, and always will.")

(defvar *definition-operators* '()
  "Names of host primitives that define a top-level variable, the value
being their third argument (Guile mode's %guile-define!).")

(defun safe-operator-p (operator)
  (and *safe-operator-hook* (consp operator) (funcall *safe-operator-hook* operator)))

;;; Across libraries (R6RS, R7RS, Chez mode): a library's exports are
;;; locations psyntax makes for it (gensyms, so no other variable has
;;; their names), assigned once by its invoke code and immutable, as R6RS
;;; requires.  The library cache marks them as it installs a library
;;; (MARK-LIBRARY-LOCATIONS).  When a library's invoke code assigns one a
;;; procedure that can't capture, FIND-SAFE-LOCATIONS says so on the
;;; location, and the cache writes that into the library's fasl
;;; (NOTE-SAFE-LOCATIONS); an importer's call of it isn't a capture site.
;;; A REPL's or a script's top-level variables aren't such locations: they
;;; can be defined again.

(defvar *noted-safe-locations* :none
  "While a library's invoke code is transformed, a list of the locations
FIND-SAFE-LOCATIONS found safe.")

(defun mark-library-locations (env)
  "Mark the variables of ENV, a library's psyntax environment ((label
global . location) ...), as library locations."
  (dolist (entry env)
    (when (and (consp entry) (consp (cdr entry)) (keyword-p (cadr entry) "GLOBAL")
	       (symbolp (cddr entry)) (cddr entry))
      (setf (get (cddr entry) 'library-location) t))))

(defun note-safe-locations (locations)
  "Mark LOCATIONS as library locations holding procedures that can't capture."
  (dolist (l locations)
    (setf (get l 'library-location) t (get l 'safe-procedure) t)))

(defun safe-location-p (x)
  (and (symbolp x) x (get x 'safe-procedure)))

(defun find-safe-locations (form)
  "Mark each library location FORM assigns once, to a procedure that
can't capture, as SAFE-LOCATION-P."
  (let ((assignments (make-hash-table :test 'eq))
	(values '()))
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((and (or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
			   (consp (cdr e)) (consp (cddr e))
			   (symbolp (cadr e)) (cadr e) (get (cadr e) 'library-location))
		      ;; (define location '#f) only declares it
		      (unless (and (keyword-p (car e) "DEFINE")
				   (equal (caddr e) `(,(sym "quote") ,qs:false)))
			(incf (gethash (cadr e) assignments 0))
			(push (cons (cadr e) (caddr e)) values))
		      (walk (caddr e)))
		     (t (loop for x on e
			      do (walk (car x))
				 (unless (listp (cdr x)) (walk (cdr x))))))))
      (walk form)
      (loop for (location . value) in values
	    when (and (= (gethash location assignments) 1) (safe-procedure-p value))
	      do (setf (get location 'safe-procedure) t)
		 (when (listp *noted-safe-locations*)
		   (push location *noted-safe-locations*))))))

(defun calling-call-p (operator)
  "Whether a call with OPERATOR (normalized) may capture.  Operators that
are Lisp symbols are the transformation's own, or the translator's."
  (cond ((and (symbolp operator) (not (scheme-symbol-p operator))) nil)
	((and *safe-procedures* (symbolp operator) (gethash operator *safe-procedures*)) nil)
	((and *assumed-safe-variables* (symbolp operator) (gethash operator *assumed-safe-variables*)) nil)
	((safe-location-p operator) nil)
	((safe-operator-p operator) nil)
	(t (let ((name (primitive-name operator)))
	     (or (null name) (member name *calling-primitives* :test #'string=))))))

;;; Programs that can't capture.  A program is a closed form: nothing
;;; else can call its procedures or give it others, but the libraries it
;;; imports.  If it has no call/cc but as an escape, and nothing it
;;; imports could make a full continuation either, no call in it is a
;;; site, whatever procedure is called.

(defvar *closed-program* nil
  "True for the one form a program is (HOST-EVAL-PROGRAM), until its
transformation starts.")

(defvar *no-captures* nil
  "True while such a program that can't capture is transformed.")

(defparameter *capturing-primitives*
  '("call-with-current-continuation" "call/cc" "%full-call/cc" "call-with-prompt" "abort-to-prompt"
    "eval" "load" "r6rs:eval" "r7rs:eval-at-repl" "r7rs:load")
  "Primitives of R6RS and R7RS that can capture or run code that does, but
by calling a procedure they're given.")

(defun never-captures-p (form)
  "Whether nothing FORM refers to can capture (or run code that isn't
here): its own variables, primitives and locations so marked, if there
is no call/cc in it but as an escape.  Unsure is no."
  (let ((bound (make-hash-table :test 'eq))
	(*known-procedures* nil) (*downward-parameters* nil))
    (labels ((bind (vs) (dolist (v (formal-variables vs)) (setf (gethash v bound) t)))
	     (find-bound (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     (t (cond ((lambda-form-p e) (bind (cadr e)))
			      ((keyword-p (car e) "CASE-LAMBDA") (dolist (c (cdr e)) (bind (car c))))
			      ((keyword-p (car e) "LETREC") (dolist (b (cadr e)) (bind (list (car b)))))
			      ;; a definition of its own (HOIST-DEFINITIONS)
			      ((and (keyword-p (car e) "DEFINE") (symbolp (cadr e))) (bind (list (cadr e)))))
			(loop for x on e while (consp x) do (find-bound (car x))))))
	     (known-p (x)
	       (cond ((gethash x bound) t)
		     ((get x 'never-captures) t)
		     (t (let ((name (primitive-name x)))
			  ;; not Chez's (chez:...), the transformation's own
			  ;; (%...) or (quasischeme lisp)'s
			  (and name
			       (or (not (find #\: name)) (eql 0 (search "r6rs:" name)) (eql 0 (search "r7rs:" name)))
			       (or (not (char= (char name 0) #\%)) (eql 0 (search "%cp-" name))
				   (string= name "%letrec-check"))
			       (not (eql 0 (search "lisp" name)))
			       (not (member name *capturing-primitives* :test #'string=)))))))
	     (ok-p (e)
	       (cond ((null e) t)
		     ((symbolp e) (or (not (scheme-symbol-p e)) (known-p e)))
		     ((atom e) t)
		     ((quote-form-p e) t)
		     ((keyword-p (car e) "PRIMITIVE") (known-p (cadr e)))
		     ((lambda-form-p e) (every #'ok-p (cddr e)))
		     ((keyword-p (car e) "CASE-LAMBDA")
		      (every (lambda (c) (every #'ok-p (cdr c))) (cdr e)))
		     ((keyword-p (car e) "LETREC")
		      (and (every (lambda (b) (ok-p (cadr b))) (cadr e)) (every #'ok-p (cddr e))))
		     ((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
		      (and (symbolp (cadr e))
			   (or (gethash (cadr e) bound) (get (cadr e) 'library-location))
			   (every #'ok-p (cddr e))))
		     ((or (keyword-p (car e) "IF") (keyword-p (car e) "BEGIN")) (every #'ok-p (cdr e)))
		     ((eq (escape-call/cc-p e) t) (ok-p (caddr (cadr e))))
		     (t (and (null (cdr (last e))) (every #'ok-p e))))))
      (find-bound form)
      (ok-p form))))

(defun note-captureless-locations (locations)
  "Mark LOCATIONS as a library's that can't capture but by a procedure it's
given (NEVER-CAPTURES-P)."
  (dolist (l locations) (setf (get l 'never-captures) t)))

(defvar *noted-captureless-locations* '()
  "Those of the library whose invoke code was transformed last.")

(defun find-captureless-locations (form)
  "FORM a library's invoke code: mark the locations it assigns, if nothing
in it can capture."
  (setq *noted-captureless-locations* '())
  (when (never-captures-p form)
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     (t (when (and (or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
				   (symbolp (cadr e)) (get (cadr e) 'library-location))
			  (pushnew (cadr e) *noted-captureless-locations*))
			(loop for x on e while (consp x) do (walk (car x)))))))
      (walk form))
    (note-captureless-locations *noted-captureless-locations*)))

;;; Tail calls on a Lisp that doesn't make them so (ECL, ABCL).  Its
;;; compiler turns the calls among a letrec's procedures into jumps, but a
;;; tail call of a procedure that isn't known where it's compiled leaves
;;; its caller's frame on the stack, and a loop through such calls fills
;;; it.  Those calls count themselves, and every so many, the next one is
;;; made with an empty stack instead: the continuation is captured, as
;;; call/cc does, all that's on the stack is left by a throw to the base,
;;; and the call is made in the continuation re-entered.  The frames of
;;; finished tail calls aren't in it.  (Baker's "Cheney on the M.T.A."
;;; does this with C's stack.)  Every call that may lead to one is a
;;; capture site already, since a procedure that isn't known may capture.
;;;
;;; Each of the counted calls costs an increment and a comparison, and a
;;; capture copies the frames pushed since the last one only.

(defparameter *tail-call-stretch* :unknown
  "How many tail calls of unknown procedures may leave their frames on
the stack before it's emptied; NIL where the Lisp's own tail calls leave
none.  $QUASISCHEME_TAIL_CALLS sets it, on any Lisp, for tests.")

(uiop:register-image-restore-hook (lambda () (setq *tail-call-stretch* :unknown)) nil)

(defparameter **tail-calls-left** 1000
  "Counted tail calls to go before the stack is emptied.  Every thread's:
one that loses a decrement to another only goes a little further.")
(declaim (type fixnum **tail-calls-left**))

(defun tail-calls-counted-p ()
  (when (eq *tail-call-stretch* :unknown)
    (setq *tail-call-stretch*
	  (let ((set (uiop:getenv "QUASISCHEME_TAIL_CALLS")))
	    (if (and set (plusp (length set)))
		(let ((n (parse-integer set :junk-allowed t))) (and n (plusp n) n))
		#+(or ecl abcl) 1000 #-(or ecl abcl) nil)))
    (when *tail-call-stretch* (setq **tail-calls-left** *tail-call-stretch*)))
  (and *full-continuations* *tail-call-stretch*))

(defmacro %tail-room ()
  "True (a Scheme boolean) if a tail call may leave its frame on the stack."
  `(if (plusp (setf **tail-calls-left** (the fixnum (1- **tail-calls-left**)))) ',qs:true ',qs:false))

(defvar *tail-cycles* '()
  "The known procedures of the form being transformed that a loop of tail
calls goes through, called by way of their variables, not as labels.")

(defun counted-call-p (e)
  "Whether E, a call in tail position, is one a loop could go round by:
one that may capture, but of a procedure called as a label, or of a
primitive with something left to do after the procedure it calls."
  (let ((f (car e)))
    (and (capturing-call-p e)
	 (not (member (primitive-name f) *barrier-primitives* :test #'equal))
	 (or (not (symbolp f)) (null *known-procedures*) (not (gethash f *known-procedures*))
	     (member f *tail-cycles* :test #'eq)))))

(defun tail-operators (body)
  "The variables BODY calls in tail position, and, second, those it passes
in one to a primitive that calls them."
  (let ((found '()) (passed '()))
    (labels ((walk (e)
	       (cond ((or (atom e) (quote-form-p e) (lambda-form-p e) (keyword-p (car e) "PRIMITIVE")))
		     ((keyword-p (car e) "IF") (mapc #'walk (cddr e)))
		     ((keyword-p (car e) "BEGIN") (walk (car (last e))))
		     ((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE")))
		     ((keyword-p (car e) "LETREC") (walk (caddr e)))
		     ((lambda-form-p (car e)) (walk (caddr (car e))))
		     ((symbolp (car e))
		      (pushnew (car e) found)
		      (when (member (primitive-name (car e)) *calling-primitives* :test #'equal)
			(dolist (x (cdr e))
			  (when (and (consp x) (keyword-p (car x) "%CP-DX")) (setq x (cadr x)))
			  (cond ((symbolp x) (pushnew x passed))
				((lambda-form-p x)
				 (multiple-value-bind (called more) (tail-operators (caddr x))
				   (setq passed (union called (union more passed)))))
				(t (walk x)))))))))
      (walk body))
    (values found passed)))

(defun loop-letrec-p (e)
  "Whether LETREC E's procedures are only called, with as many arguments
as they take, and in E's own tail position: then the translator makes
them labels and their calls jumps (src/strategy.scm)."
  (let ((variables (mapcar #'car (cadr e))))
    (labels ((formals (v) (cadr (cadr (assoc v (cadr e)))))
	     (ok (e tail)
	       (cond ((symbolp e) (not (member e variables :test #'eq)))
		     ((or (atom e) (quote-form-p e)) t)
		     ((lambda-form-p e) (ok (caddr e) nil))
		     ((keyword-p (car e) "IF")
		      (and (ok (cadr e) nil) (every (lambda (x) (ok x tail)) (cddr e))))
		     ((keyword-p (car e) "BEGIN")
		      (loop for (x . more) on (cdr e) always (ok x (and tail (null more)))))
		     ((keyword-p (car e) "LETREC")
		      (let ((tail-body (and tail (loop-letrec-p e))))
			(and (every (lambda (b) (if (lambda-form-p (cadr b))
						    (ok (caddr (cadr b)) tail-body)
						    (ok (cadr b) nil)))
				    (cadr e))
			     (ok (caddr e) tail))))
		     ((lambda-form-p (car e))
		      (and (ok (caddr (car e)) tail) (every (lambda (x) (ok x nil)) (cdr e))))
		     ((and (symbolp (car e)) (member (car e) variables :test #'eq))
		      (and tail (listp (formals (car e))) (null (cdr (last (formals (car e)))))
			   (= (length (cdr e)) (length (formals (car e))))
			   (every (lambda (x) (ok x nil)) (cdr e))))
		     (t (every (lambda (x) (ok x nil)) e)))))
      (and (every (lambda (b) (and (lambda-form-p (cadr b)) (listp (cadr (cadr b)))
				   (null (cdr (last (cadr (cadr b))))) (ok (caddr (cadr b)) t)))
		  (cadr e))
	   (ok (caddr e) t)))))

(defun self-call-loops (form)
  "FORM with each procedure bound or assigned by name whose tail calls
to itself won't be jumps given a loop of its own for them."
  (labels ((rename (e old new)
	     ;; E's tail calls of OLD, of NEW
	     (cond ((or (atom e) (quote-form-p e) (lambda-form-p e)) e)
		   ((keyword-p (car e) "IF")
		    `(,(car e) ,(cadr e) ,@(mapcar (lambda (x) (rename x old new)) (cddr e))))
		   ((keyword-p (car e) "BEGIN")
		    (append (butlast e) (list (rename (car (last e)) old new))))
		   ((keyword-p (car e) "LETREC")
		    `(,(car e)
		      ,(if (loop-letrec-p e)
			   (mapcar (lambda (b) (list (car b) (rename-body (cadr b) old new))) (cadr e))
			   (cadr e))
		      ,(rename (caddr e) old new)))
		   ((lambda-form-p (car e)) `(,(rename-body (car e) old new) ,@(cdr e)))
		   ((eq (car e) old) (cons new (cdr e)))
		   (t e)))
	   (rename-body (l old new) `(,(car l) ,(cadr l) ,(rename (caddr l) old new)))
	   (looped (v l)
	     (let* ((formals (cadr l)) (body (caddr l))
		    (marked (and (consp body) (keyword-p (car body) "BEGIN") (cddr body)
				 (quote-form-p (cadr body))))
		    (inner (cond ((not marked) body)
				 ((cdddr body) (cons (car body) (cddr body)))
				 (t (caddr body)))))
	       (if (and (listp formals) (null (cdr (last formals))))
		   (let* ((name (fresh)) (new (rename inner v name)))
		     (if (loop-letrec-p `(,(sym "letrec") ((,name (,(car l) ,formals ,new))) (,name ,@formals)))
			 (if (equal new inner)
			     l
			     (let* ((parameters (mapcar #'fresh-from formals))
				    (all `(,(sym "letrec") ((,name (,(car l) ,formals ,new))) (,name ,@parameters))))
			       `(,(car l) ,parameters ,(if marked `(,(car body) ,(cadr body) ,all) all))))
			 l))
		   l)))
	   (walk (e)
	     (cond ((atom e) e)
		   ((quote-form-p e) e)
		   ((and (keyword-p (car e) "LETREC") (not (loop-letrec-p e)))
		    `(,(car e) ,(mapcar (lambda (b)
					  (list (car b) (let ((v (walk (cadr b))))
							  (if (lambda-form-p v) (looped (car b) v) v))))
					(cadr e))
		      ,(walk (caddr e))))
		   ((and (or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
			 (consp (cdr e)) (symbolp (cadr e)) (consp (cddr e)) (lambda-form-p (caddr e))
			 (gethash (cadr e) *known-procedures*))
		    `(,(car e) ,(cadr e) ,(looped (cadr e) (walk (caddr e)))))
		   (t (walk-list e))))
	   (walk-list (l)
	     (if (consp l)
		 (let ((a (walk (car l))) (d (walk-list (cdr l))))
		   (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
		 l)))
    (walk form)))

(defun find-tail-cycles (known called)
  "Of the procedures of KNOWN (variable -> lambda), those of the hash
table CALLED, which aren't labels, that their own tail calls can lead back
to by way of another, or of a primitive."
  (let ((calls (make-hash-table :test 'eq)) (passed (make-hash-table :test 'eq)) (cycles '()))
    (flet ((known (vs) (remove-if-not (lambda (w) (gethash w known)) vs)))
      (maphash (lambda (v l)
		 (multiple-value-bind (direct indirect) (tail-operators (caddr l))
		   (setf (gethash v calls) (known direct) (gethash v passed) (known indirect))))
	       known))
    (maphash (lambda (v l)
	       (declare (ignore l))
	       (when (or (gethash v called) (gethash v passed))
		 (let ((seen (make-hash-table :test 'eq))
		       (todo (append (remove v (gethash v calls)) (gethash v passed))))
		   (loop while todo
			 do (let ((w (pop todo)))
			      (when (eq w v) (push v cycles) (return))
			      (unless (gethash w seen)
				(setf (gethash w seen) t)
				(setq todo (append (gethash w calls) (gethash w passed) todo))))))))
	     known)
    cycles))

(defun count-tail-calls (form)
  "FORM with the tail calls of its lambdas that a loop could go round by
counted (COUNTED-TAIL-CALL)."
  (labels ((tail (e)
	     (cond ((or (atom e) (quote-form-p e) (lambda-form-p e) (keyword-p (car e) "PRIMITIVE")) (walk e))
		   ((keyword-p (car e) "IF") `(,(car e) ,(walk (cadr e)) ,@(mapcar #'tail (cddr e))))
		   ((keyword-p (car e) "BEGIN")
		    `(,(car e) ,@(mapcar #'walk (butlast (cdr e))) ,(tail (car (last e)))))
		   ((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE")) (walk e))
		   ((keyword-p (car e) "LETREC")
		    `(,(car e) ,(mapcar (lambda (b) (list (car b) (walk (cadr b)))) (cadr e)) ,(tail (caddr e))))
		   ((lambda-form-p (car e)) `(,(lambda-counted (car e)) ,@(mapcar #'walk (cdr e))))
		   ((counted-call-p e) (counted-tail-call e #'walk))
		   (t (walk e))))
	   (lambda-counted (l) `(,(car l) ,(cadr l) ,(tail (caddr l))))
	   (walk (e)
	     (cond ((atom e) e)
		   ((quote-form-p e) e)
		   ((and (lambda-form-p e) (null (cdddr e))) (lambda-counted e))
		   ((keyword-p (car e) "CASE-LAMBDA")
		    (cons (car e) (mapcar (lambda (c) (list (car c) (tail (cadr c)))) (cdr e))))
		   ;; called on the spot, not in tail position
		   ((lambda-form-p (car e))
		    `((,(car (car e)) ,(cadr (car e)) ,(walk (caddr (car e)))) ,@(mapcar #'walk (cdr e))))
		   (t (let ((new (loop for x on e
				       collect (walk (car x)) into l
				       unless (listp (cdr x)) do (return (append l (cdr x)))
				       finally (return l))))
			(if (every #'eq new e) e new))))))
    (walk form)))

(defun counted-tail-call (e &optional (operand #'identity))
  "Call E, in tail position or a site's, counted.  Its operands, OPERAND of
them, are evaluated once, before."
  (let* ((variables '()) (values '())
	 (call (loop for x in e
		     do (setq x (funcall operand x))
			;; made on the stack, which may be emptied
			(when (and (consp x) (keyword-p (car x) "%CP-DX")) (setq x (cadr x)))
		     ;; a known procedure passed is referred to once: the
		     ;; Lisp may make a closure at each reference
		     collect (if (and (atomic-p x) (not (lambda-form-p x))
				      (or (not (symbolp x)) (eq x (car e)) (null *known-procedures*)
					  (not (gethash x *known-procedures*))))
				 x
				 (let ((v (fresh)))
				   (push v variables) (push x values)
				   v))))
	 (body `(,(sym "if") (%tail-room)
		 ,call
		 ;; a known procedure may be given more arguments than here
		 (call-with-empty-stack
		  ,@(if (and *known-procedures* (symbolp (car e)) (gethash (car e) *known-procedures*))
			`((,(sym "lambda") () ,call))
			call)))))
    (if variables
	`((,(sym "lambda") ,(reverse variables) ,body) ,@(reverse values))
	body)))

(defun call-with-empty-stack (f &rest arguments)
  "Call F, a tail call in the current continuation, with nothing on the
stack but what the continuation needs."
  (setq **tail-calls-left** (or *tail-call-stretch* 1000))
  (multiple-value-bind (frames rebuildable) (capture-frames)
    (if (and rebuildable *base-tag* (not qs::*stack-kept*)
	     ;; Lisp code that waits for a procedure's return can't be rebuilt
	     (loop for extent = (next-extent frames) then (next-extent (cdr extent))
		   while extent
		   never (eq (svref (car extent) 0) :barrier)))
	(let ((winders *winders*))
	  (setq *shared-winders* winders)
	  (throw *base-tag*
	    (lambda ()
	      (reenter frames winders
		       (list +call-in+ (lambda () (apply (the function f) arguments)))
		       winders))))
	(apply (the function f) arguments))))

;;; Procedures that can't capture.  A call is a site only because the
;;; callee might, through some chain of calls, reach call/cc, so a call
;;; to a procedure known never to needs no frame.  Within one top-level form
;;; (a program's or a library's body is one: psyntax makes its
;;; definitions a letrec*), a variable bound to a lambda and never
;;; assigned otherwise is known.  Its procedure is safe if nothing it
;;; calls, in any position, can capture: primitives that don't call
;;; procedures, and other safe procedures.  Assuming every known
;;; procedure safe and striking out those that call something unsafe,
;;; until none changes, gives the largest consistent set, which is
;;; right: a cycle of calls among procedures that call nothing else
;;; never reaches call/cc.  So (define (fib n) ... (fib (- n 1)) ...)
;;; makes no frames and needs no machine.
;;;
;;; Raising an error isn't a site: the handler of a non-continuable
;;; raise can't return to the raiser, so a continuation captured in it
;;; never needs the raiser's frame.  (raise-continuable is a site.)

(defun find-safe-procedures (form)
  "A hash table of the variables bound in FORM to safe procedures."
  (let ((assignments (make-hash-table :test 'eq))	; variable -> number of set!s
	(called (make-hash-table :test 'eq))		; variable -> its lambda isn't a label
	(lambdas (make-hash-table :test 'eq))		; variable -> its lambda, if known
	(placeholders (make-hash-table :test 'eq)))	; variable -> bound to '#f
    (labels ((false-p (x)		; a placeholder: '#f, or --racket's 'unassigned
	       (or (equal x `(,(sym "quote") ,qs:false)) (equal x `(,(sym "quote") ,qs:unassigned))))
	     (scan (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e) (scan (caddr e)))
		     ((keyword-p (car e) "SET!")
		      (incf (gethash (cadr e) assignments 0))
		      (setf (gethash (cadr e) called) t)
		      (let ((v (caddr e)))
			(cond ((lambda-form-p v) (push v (gethash (cadr e) lambdas)))
			      ;; --racket's top-level procedure that calls itself:
			      ;; (set! f (letrec ((self lambda)) self))
			      ((and (consp v) (keyword-p (car v) "LETREC") (consp (cadr v)) (null (cdr (cadr v)))
				    (eq (caddr v) (car (car (cadr v)))) (lambda-form-p (cadr (car (cadr v)))))
			       (push (cadr (car (cadr v))) (gethash (cadr e) lambdas)))))
		      (scan (caddr e)))
		     ;; a definition HOIST-DEFINITIONS made of a body's
		     ((keyword-p (car e) "DEFINE")
		      (setf (gethash (cadr e) called) t)
		      (when (and (member (cadr e) *hoisted-procedures*) (lambda-form-p (caddr e)))
			(push (caddr e) (gethash (cadr e) lambdas)))
		      (scan (caddr e)))
		     ((keyword-p (car e) "LETREC")
		      (when (and (tail-calls-counted-p) (not (loop-letrec-p e)))
			(dolist (b (cadr e)) (setf (gethash (car b) called) t)))
		      (dolist (b (cadr e))
			(when (lambda-form-p (cadr b)) (push (cadr b) (gethash (car b) lambdas)))
			(scan (cadr b)))
		      (scan (caddr e)))
		     ((let-form-p e)
		      (loop for v in (cadr (car e)) for a in (cdr e)
			    do (cond ((lambda-form-p a) (push a (gethash v lambdas)))
				     ((false-p a) (setf (gethash v placeholders) t))))
		      (dolist (a (cdr e)) (scan a))
		      (scan (caddr (car e))))
		     (t (loop for x on e
			      do (scan (car x))
				 (unless (listp (cdr x)) (scan (cdr x)))))))
	     (known-lambda (v)
	       ;; A lambda bound to V once and for all: by its binding with
	       ;; no assignment, or by one assignment of a '#f placeholder.
	       (let ((ls (gethash v lambdas)) (n (gethash v assignments 0)))
		 (and ls (null (cdr ls))
		      (or (zerop n) (and (= n 1) (gethash v placeholders)))
		      (car ls)))))
      (scan form)
      ;; seeded with what's known outside FORM, when anything is (--racket's
      ;; SAFE-EXPORTS judges a procedure's body so)
      (let ((safe (let ((h (make-hash-table :test 'eq)))
		    (when *safe-procedures*
		      (maphash (lambda (k v) (setf (gethash k h) v)) *safe-procedures*))
		    h))
	    (known (make-hash-table :test 'eq))
	    (bodies '()))
	(maphash (lambda (v ls)
		   (declare (ignore ls))
		   (let ((l (known-lambda v)))
		     (when l
		       (setf (gethash v safe) t (gethash v known) l)
		       (push (cons v (caddr l)) bodies))))
		 lambdas)
	(setq *known-procedures* known)
	;; Safe parameters: a parameter of a known procedure every use of
	;; which is a call with its fixed arguments (so all its calls are
	;; seen), never assigned, is safe while every call passes a safe
	;; procedure in its place; a call through it then can't capture.
	;; quicksort's LESS?, passed down from QUICK-1 to PARTITION's
	;; loops, made each comparison a site.
	(let ((params (if *assume-safe-parameters*
			  (all-parameter-candidates known assignments)
			  (safe-parameter-candidates form known assignments))))
	  (when (tail-calls-counted-p)
	    ;; a counted tail call may empty the stack, which is a capture:
	    ;; what leads to one isn't safe
	    (setq *tail-cycles* (find-tail-cycles known called))
	    (dolist (v *tail-cycles*) (remhash v safe))
	    (let ((operators '()))
	      (loop for (nil . body) in bodies
		    do (setq operators (union (multiple-value-call #'append (tail-operators body)) operators :test #'eq)))
	      (setq params (remove-if (lambda (p) (member (car p) operators :test #'eq)) params))))
	  (loop for (p) in params do (setf (gethash p safe) t))
	  (let ((*safe-procedures* safe))
	    (loop while (loop with changed = nil
			      for (v . body) in bodies
			      when (and (gethash v safe) (may-capture-p body))
				do (remhash v safe) (setq changed t)
			      finally
				 (loop for (p . args) in params
				       when (and (gethash p safe) (not *assume-safe-parameters*)
						 (notevery #'safe-procedure-p args))
					 do (remhash p safe) (setq changed t))
				 (return changed))))
	  (values safe params))))))

(defun all-parameter-candidates (known assignments)
  "((parameter) ...): the fixed parameters of KNOWN's procedures (variable
-> lambda) that are never assigned, whatever their calls (a parametric
procedure's W checks what it is passed)."
  (let ((out '()))
    (maphash (lambda (v l)
	       (declare (ignore v))
	       (loop for f = (cadr l) then (cdr f)
		     while (consp f)
		     when (and (symbolp (car f)) (zerop (gethash (car f) assignments 0)))
		       do (push (list (car f)) out)))
	     known)
    out))

(defun safe-parameter-candidates (form known assignments)
  "((parameter . arguments) ...): the fixed parameters of KNOWN's procedures
(variable -> lambda) that are never assigned (ASSIGNMENTS) and whose
procedure FORM only calls, with exactly its fixed arguments; ARGUMENTS
are what its calls pass in that place."
  (let ((calls (make-hash-table :test 'eq))	; variable -> its calls' arguments
	(escapes (make-hash-table :test 'eq)))	; variable -> used otherwise
    (labels ((walk (e)
	       (cond ((symbolp e) (when (gethash e known) (setf (gethash e escapes) t)))
		     ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e) (walk (caddr e)))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e)) (walk (cadr b)))
		      (mapc #'walk (cddr e)))
		     ;; a definition (letrec*'s set! of its placeholder) isn't a
		     ;; use of the variable
		     ((and (or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
		           (consp (cdr e)) (symbolp (cadr e)) (consp (cddr e)))
		      (walk (caddr e)))
		     ((and (symbolp (car e)) (gethash (car e) known))
		      (push (cdr e) (gethash (car e) calls))
		      (mapc #'walk (cdr e)))
		     (t (loop for x on e
			      do (walk (car x))
				 (unless (listp (cdr x)) (walk (cdr x))))))))
      (walk form))
    (let ((out '()))
      (maphash
       (lambda (v l)
	 (let ((formals (cadr l)))
	   (when (and (listp formals) (null (cdr (last formals)))
		      (not (gethash v escapes))
		      (every (lambda (args) (= (length args) (length formals))) (gethash v calls)))
	     (loop for p in formals for i from 0
		   when (and (symbolp p) (zerop (gethash p assignments 0)))
		     do (push (cons p (mapcar (lambda (args) (nth i args)) (gethash v calls))) out)))))
       known)
      out)))

;;; Parametric procedures.  A known procedure that is safe only while its
;;; procedure parameters hold safe procedures, which its calls don't
;;; show (quicksort's QUICK-1, given a LESS? another procedure returned),
;;; is compiled twice: F, a copy that takes those parameters as safe (and
;;; so makes no frames), and M, as it is.  Its variable holds W, which
;;; calls F when the procedures passed are safe as it is called, else M:
;;; a procedure is safe if its lambda couldn't capture
;;; (RUNTIME-SAFE-PROCEDURE-P).  In F, a call of another parametric
;;; procedure passing safe procedures in its positions is a
;;; %parametric-call, no site; it runs that procedure's W.

(defparameter *parametric-size-limit* 4000
  "The biggest procedure, in conses, that is cloned as parametric.")

(defun procedure-parameters (form known candidates)
  "The CANDIDATES (variables) that hold procedures: those FORM calls, and
those it passes to KNOWN's procedures (variable -> lambda) in the place
of one that does."
  (let ((called (make-hash-table :test 'eq))
	(passes '()))			; (variable callee . position)
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e) (walk (caddr e)))
		     (t (when (and (symbolp (car e)) (member (car e) candidates :test #'eq))
			  (setf (gethash (car e) called) t))
			(when (and (symbolp (car e)) (gethash (car e) known))
			  (loop for a in (cdr e) for i from 0
				when (and (symbolp a) (member a candidates :test #'eq))
				  do (push (list* a (car e) i) passes)))
			(loop for x on e
			      do (walk (car x))
			      while (consp (cdr x)))))))
      (walk form))
    (loop while (loop with changed = nil
		      for (v callee . i) in passes
		      unless (gethash v called)
			do (let ((formal (loop for f = (cadr (gethash callee known)) then (cdr f)
					       for j from 0
					       while (consp f)
					       when (= j i) return (car f))))
			     (when (and formal (symbolp formal) (gethash formal called))
			       (setf (gethash v called) t changed t)))
		      finally (return changed)))
    called))

(defvar *parametric-clones* (equal (uiop:getenv "QUASISCHEME_PARAMETRIC") "1")
  "Whether CLONE-PARAMETRIC-PROCEDURES clones (QUASISCHEME_PARAMETRIC=1 at
load; opt-in for now).  quicksort gains a sixth, but a W in place of a
known procedure costs its direct calls a closure's and the check's
synchronized weak lookup: peval took 1.8 times as long, compiler 1.2.")

(defun clone-parametric-procedures (form)
  "FORM with its parametric procedures' lambdas made W, F and M, if
*PARAMETRIC-CLONES*."
  (unless (or *parametric-clones* (equal (uiop:getenv "QUASISCHEME_PARAMETRIC") "1"))
    (return-from clone-parametric-procedures form))
  (let ((real (find-safe-procedures form)))
    (when (loop for v being the hash-keys of *known-procedures* always (gethash v real))
      (return-from clone-parametric-procedures form))
    (multiple-value-bind (all params)
	(let ((*assume-safe-parameters* t)) (find-safe-procedures form))
      (let* ((known *known-procedures*)
	     (procedure-parameters (procedure-parameters form known (mapcar #'car params)))
	     (parametric (make-hash-table :test 'eq))) ; variable -> positions
	(maphash (lambda (v l)
		   (let ((formals (cadr l)))
		     (when (and (gethash v all) (not (gethash v real))
				(listp formals) (null (cdr (last formals)))
				(<= (tree-size l) *parametric-size-limit*))
		       (let ((positions (loop for p in formals for i from 0
					      when (gethash p procedure-parameters) collect i)))
			 (when positions (setf (gethash v parametric) positions))))))
		 known)
	(when (zerop (hash-table-count parametric))
	  (return-from clone-parametric-procedures form))
	(labels ((calls (e)
		   ;; E with its calls of parametric procedures %parametric-calls
		   (cond ((atom e) e)
			 ((quote-form-p e) e)
			 ((lambda-form-p e) (list* (car e) (cadr e) (mapcar #'calls (cddr e))))
			 ((keyword-p (car e) "LETREC")
			  (list* (car e)
				 (mapcar (lambda (b) (if (consp b) (cons (car b) (mapcar #'calls (cdr b))) b))
					 (cadr e))
				 (mapcar #'calls (cddr e))))
			 (t (let ((new (loop for x on e
					     collect (calls (car x)) into new
					     unless (listp (cdr x)) do (return (nconc new (cdr x)))
					     finally (return new))))
			      (if (and (symbolp (car e)) (gethash (car e) parametric))
				  `(,(sym "%parametric-call") (,(sym "quote") ,(gethash (car e) parametric)) ,@new)
				  new)))))
		 (clone (l positions)
		   ;; W, for lambda L: (letrec ((F copy) (M L)) (lambda ...))
		   (let* ((copy (rename-binders (calls l)))
			  (f (fresh)) (m (fresh))
			  (formals (mapcar (lambda (p) (declare (ignore p)) (fresh)) (cadr l))))
		     (dolist (i positions) (setf (gethash (nth i (cadr copy)) *assumed-safe-variables*) t))
		     `(,(sym "letrec") ((,f ,copy) (,m ,l))
		       (,(sym "lambda") ,formals
			,(reduce (lambda (i inner)
				   `(,(sym "if") (,(sym "%runtime-safe-procedure-p") ,(nth i formals))
				     ,inner (,m ,@formals)))
				 positions :from-end t :initial-value `(,f ,@formals))))))
		 (walk (e)
		   (cond ((atom e) e)
			 ((quote-form-p e) e)
			 ((keyword-p (car e) "LETREC")
			  (list* (car e)
				 (mapcar (lambda (b)
					   (let ((positions (and (consp b) (gethash (car b) parametric))))
					     (if (and positions (eq (cadr b) (gethash (car b) known)))
						 (list (car b) (clone (cadr b) positions))
						 (list (car b) (walk (cadr b))))))
					 (cadr e))
				 (mapcar #'walk (cddr e))))
			 ((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
			  (let ((positions (gethash (cadr e) parametric)))
			    (if (and positions (eq (caddr e) (gethash (cadr e) known)))
				(list (car e) (cadr e) (clone (caddr e) positions))
				(list (car e) (cadr e) (walk (caddr e))))))
			 ((let-form-p e)
			  (cons (walk (car e))
				(loop for v in (cadr (car e)) for a in (cdr e)
				      collect (let ((positions (gethash v parametric)))
						(if (and positions (eq a (gethash v known)))
						    (clone a positions)
						    (walk a))))))
			 ((lambda-form-p e) (list (car e) (cadr e) (walk (caddr e))))
			 (t (loop for x on e
				  collect (walk (car x)) into new
				  unless (listp (cdr x)) do (return (nconc new (cdr x)))
				  finally (return new))))))
	  (walk form))))))

;;; A lambda that can't capture, passed to a procedure other than a
;;; primitive, is marked so as its closures are made (once for its code:
;;; %note-safe-code), for a parametric procedure's W to find it safe.

(defun mark-safe-lambdas (form)
  "FORM with the lambdas it passes to calls of non-primitives that can't
capture marked: '(:safe-code) first in their bodies, which TRANSFORM-
LAMBDA takes off; and the variables of safe procedures it passes so,
(%note-safe-code variable).  Only with parametric clones (*PARAMETRIC-
CLONES*), whose Ws read the marks."
  (labels ((mark (a)
	     (cond ((and (lambda-form-p a) (null (cdddr a)) (not (may-capture-p (caddr a))))
		    (list (car a) (cadr a) `(,(sym "begin") (,(sym "quote") (:safe-code)) ,(walk (caddr a)))))
		   ;; a known safe procedure's variable passed on (a let's
		   ;; lambda): its one lambda's code
		   ((and (symbolp a) *safe-procedures* (gethash a *safe-procedures*)
			 *known-procedures* (gethash a *known-procedures*))
		    `(,(sym "%note-safe-code") ,a))
		   (t (walk a))))
	   (walk (e)
	     (cond ((atom e) e)
		   ((quote-form-p e) e)
		   ((lambda-form-p e) (list* (car e) (cadr e) (mapcar #'walk (cddr e))))
		   ((keyword-p (car e) "LETREC")
		    (list* (car e)
			   (mapcar (lambda (b) (if (consp b) (cons (car b) (mapcar #'walk (cdr b))) b)) (cadr e))
			   (mapcar #'walk (cddr e))))
		   ((and (consp e) (listp (cdr e)) (null (cdr (last e)))
			 (not (lambda-form-p (car e)))
			 (or (scheme-symbol-p (car e)) (consp (car e)))
			 (notany (lambda (k) (keyword-p (car e) k))
				 '("IF" "BEGIN" "SET!" "DEFINE" "LETREC" "LAMBDA" "QUOTE" "PRIMITIVE"))
			 (not (primitive-name (car e))))
		    (cons (walk (car e)) (mapcar #'mark (cdr e))))
		   (t (loop for x on e
			    collect (walk (car x)) into new
			    unless (listp (cdr x)) do (return (nconc new (cdr x)))
			    finally (return new))))))
    (if (or *parametric-clones* (equal (uiop:getenv "QUASISCHEME_PARAMETRIC") "1"))
	(walk form)
	form)))

(defun safe-code-marker (body)
  "BODY's leading '(:safe-code), and BODY without it."
  (if (and (consp body) (keyword-p (car body) "BEGIN") (consp (cdr body))
	   (equal (cadr body) `(,(sym "quote") (:safe-code))))
      (values t (if (cdddr body) (cons (car body) (cddr body)) (caddr body)))
      (values nil body)))

(defvar *safe-codes* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "The code of lambdas that can't capture (closures' functions), as
their closures are first made (%note-safe-code).")

(defun function-code (f)
  #+sbcl (if (sb-kernel:closurep f) (sb-kernel:%closure-fun f) f)
  #-sbcl f)

(defun note-safe-code (f)
  (setf (gethash (function-code f) *safe-codes*) t)
  f)

(defvar *safe-primitives-noted* nil
  "True once the primitives that call no procedure are in *SAFE-CODES*.")

(defun note-safe-primitives ()
  "Note the host primitives (qs-r6rs:*primitives*, which looking them up
by name would make locations for) that call no procedure as safe: those
that are functions of their own (a closure's code may be another's too)."
  (setq *safe-primitives-noted* t)
  (loop for (name . f) in qs-r6rs:*primitives*
	when (and (functionp f) #+sbcl (not (sb-kernel:closurep f))
		  (not (member name *calling-primitives* :test #'string=)))
	  do (setf (gethash f *safe-codes*) t)))

(defun runtime-safe-procedure-p (f)
  "Whether F is a procedure that can't capture: its lambda's code was
marked so, it is one of *SAFE-FUNCTIONS*, or a primitive that calls no
procedure."
  (and (functionp f)
       (or (gethash (function-code f) *safe-codes*)
	   (gethash f *safe-functions*)
	   (and (not *safe-primitives-noted*)
		(progn (note-safe-primitives)
		       (gethash (function-code f) *safe-codes*))))
       t))

;;; Continuations that are only ever invoked during the extent of their
;;; call/cc.  In (call/cc (lambda (k) body)), if BODY only calls K, or
;;; passes it to a parameter of a known procedure that only calls it or
;;; passes it on in the same way, K can't outlive the call/cc: it isn't
;;; stored, returned, closed over or handed to unknown code.  Such a
;;; call/cc (ctak's and fibc's, early exits) needs no capture of the
;;; frames, only a catch (%ESCAPE-CALL/CC).

(defvar *assumed-only-called* '()
  "Local procedures' variables taken to be only called while checking
that they are.")

(defun only-called-p (x body)
  "Whether BODY refers to variable X only to call it, or to pass it to a
downward parameter of a known procedure.  A reference inside a lambda
counts only where the lambda can't outlive BODY's evaluation either: a
procedure argument of one of *PROCEDURE-ARGUMENTS*, one passed to a
downward parameter, or a letrec-bound procedure that is itself only
called."
  (labels ((ok (e)
	     (cond ((eq e x) nil)	; a reference that isn't a call
		   ((atom e) t)
		   ((quote-form-p e) t)
		   ((lambda-form-p e) (not (occurs-p x e)))
		   ((keyword-p (car e) "SET!") (and (not (eq (cadr e) x)) (ok (caddr e))))
		   ((or (keyword-p (car e) "IF") (keyword-p (car e) "BEGIN"))
		    (every #'ok (cdr e)))
		   ((keyword-p (car e) "LETREC") (ok-letrec e nil))
		   ((lambda-form-p (car e))
		    (and (ok (caddr (car e))) (every #'ok (cdr e))))
		   ;; a named let: ((letrec ((loop (lambda ...))) loop) arg ...)
		   ((and (consp (car e)) (keyword-p (caar e) "LETREC") (symbolp (caddr (car e))))
		    (and (ok-letrec (car e) (caddr (car e))) (every #'ok (cdr e))))
		   ((eq (car e) x) (every #'ok (cdr e)))
		   ((and (symbolp (car e)) *downward-parameters* (gethash (car e) *downward-parameters*))
		    (let ((flags (gethash (car e) *downward-parameters*)))
		      (loop for a in (cdr e) for i from 0
			    always (cond ((eq a x)
					  (and (nth i flags)
					       (note-downward-uses (and *downward-parameter-uses*
								       (nth i (gethash (car e) *downward-parameter-uses*))))))
					 ;; a lambda only called in the call's extent
					 ((and (nth i flags) (lambda-form-p a) (occurs-p x a))
					  (and (ok (caddr a))
					       (note-downward-uses (and *downward-parameter-uses*
								       (nth i (gethash (car e) *downward-parameter-uses*))))))
					 (t (ok a))))))
		   ((and (consp (car e)) (listp (cdr e)) (operator-downward-flags (car e)))
		    (let ((flags (operator-downward-flags (car e))))
		      (and (ok (car e))
			   (loop for a in (cdr e) for i from 0
				 always (cond ((eq a x)
					       (and (nth i flags) (note-downward-uses (list (cons (car e) i)))))
					      ;; a lambda only called in the call's extent
					      ((and (nth i flags) (lambda-form-p a) (occurs-p x a))
					       (and (ok (caddr a)) (note-downward-uses (list (cons (car e) i)))))
					      (t (ok a)))))))
		   ((procedure-positions e)
		    (let ((positions (procedure-positions e)))
		      (and (ok (car e))
			   (loop for a in (cdr e) for i from 0
				 always (if (and (member i positions) (lambda-form-p a))
					    (ok (caddr a))
					    (ok a))))))
		   (t (every #'ok e))))
	   (ok-letrec (e called)
	     ;; CALLED: E's body, a bound variable that the caller calls
	     (let ((*assumed-only-called* (append (mapcar #'car (cadr e)) *assumed-only-called*)))
	       (and (every (lambda (b)
			     (if (and (lambda-form-p (cadr b))
				      (or (member (car b) *assumed-only-called*)))
				 (and (local-only-called-p (car b) e called)
				      (ok (caddr (cadr b))))
				 (ok (cadr b))))
			   (cadr e))
		    (or (eq (caddr e) called) (ok (caddr e)))))))
    (ok body)))

(defun local-only-called-p (v letrec called)
  "Whether LETREC's bound variable V is only called in it (counting its
body being V, when the letrec is called, as a call)."
  (and (every (lambda (b)
		(if (lambda-form-p (cadr b))
		    (only-called-p v (caddr (cadr b)))
		    (only-called-p v (cadr b))))
	      (cadr letrec))
       (or (and called (eq (caddr letrec) v))
	   (only-called-p v (caddr letrec)))))

(defun procedure-positions (call)
  "If CALL is to one of *PROCEDURE-ARGUMENTS*, the positions of its
procedure arguments."
  (let ((name (and (consp call) (primitive-name (car call)))))
    (and name (cdr (assoc name *procedure-arguments* :test #'string=)))))

(defun occurs-p (x e)
  (cond ((eq x e) t)
	((atom e) nil)
	((quote-form-p e) nil)
	(t (loop for y on e
		 thereis (or (occurs-p x (car y))
			     (and (not (listp (cdr y))) (eq x (cdr y))))))))

(defun find-downward-parameters ()
  "Fill *DOWNWARD-PARAMETERS* for *KNOWN-PROCEDURES*: assume every
parameter downward, and strike out those whose procedure lets them
escape, until none changes.  Second value: *DOWNWARD-PARAMETER-USES*'s."
  (let ((table (make-hash-table :test 'eq))
	(uses nil))
    (when *known-procedures*
      (maphash (lambda (v l)
		 (let ((formals (cadr l)))
		   (when (and (listp formals) (null (cdr (last formals))))
		     (setf (gethash v table) (make-list (length formals) :initial-element t)))))
	       *known-procedures*)
      (let ((*downward-parameters* table)
	    (*downward-parameter-uses* (make-hash-table :test 'eq)))
	(loop while (let ((changed nil))
		      (maphash (lambda (v flags)
				 (let ((l (gethash v *known-procedures*)))
				   (loop for cell on flags for x in (cadr l)
					 when (and (car cell) (not (only-called-p x (caddr l))))
					   do (setf (car cell) nil changed t))))
			       table)
		      changed))
	;; the top-level procedures each downward parameter reaches
	(maphash (lambda (v flags)
		   (let ((l (gethash v *known-procedures*)))
		     (setf (gethash v *downward-parameter-uses*)
			   (loop for f in flags for x in (cadr l)
				 collect (and f (downward-uses x (caddr l)))))))
		 table)
	(setq uses *downward-parameter-uses*)))
    (values table uses)))

;;; Across top-level forms: a top-level procedure's parameters that are
;;; downward, as FIND-DOWNWARD-PARAMETERS finds a known procedure's.
;;; fibc passes its call/cc's K to fibc, which passes it to addc, which
;;; only calls it or passes it to itself: none of them in one form (each
;;; a Guile top-level definition, --racket's being a linklet's), each
;;; reached through a form the transformation can't see into.  A
;;; definition's value is recorded with its downward parameters as it
;;; runs (%note-downward), and a language mode says, through
;;; *DOWNWARD-OPERATOR-HOOK*, which an operator form's procedure has.
;;; Where a top-level variable can be defined again (Guile's), what was
;;; found holds only while the variables hold those procedures: the
;;; escape-only call/cc is guarded by checks the mode makes
;;; (*DOWNWARD-GUARD-HOOK*), and a full call/cc is made when one fails.
;;; A redefinition during the call/cc's extent that keeps its K makes a
;;; re-entry of it an error.

(defvar *downward-functions* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "Procedures a top-level definition made -> (flags . uses): for each
parameter, whether it is downward, and if so the parameters of other
top-level procedures it is passed to, (datum . position) with datum
what *DOWNWARD-DATUM-HOOK* made of their operator.")

(defvar *downward-operator-hook* nil
  "NIL, or a function of an operator form (not a symbol): the downward
flags of the procedure it evaluates to, if known, else NIL.")

(defvar *downward-datum-hook* nil
  "With *DOWNWARD-OPERATOR-HOOK*: a function of an operator form, a datum
that names its variable for the runtime (a Guile site), or NIL.")

(defvar *downward-guard-hook* nil
  "NIL, or a function of an operator form and a parameter's position: a
form true while the procedure the operator evaluates to has that
parameter downward, or NIL if it always will.")

(defun escape-call/cc-p (call)
  "Whether CALL is (call/cc (lambda (k) body)) with K only called: T, or
the top-level procedures' parameters (operator . position) it is passed
to, whose being downward a guard checks (ESCAPE-CALL/CC-FORM)."
  (and (or (member (primitive-name (car call)) '("call-with-current-continuation" "call/cc")
		   :test #'equal)
	   ;; --racket's, given no prompt tag (src/racket/native/more.lisp)
	   (and (scheme-symbol-p (car call))
		(member (qs:scheme-symbol-name (car call))
			'("racket:call-with-current-continuation" "racket:call/cc")
			:test #'string=)))
       (= (length call) 2)
       (lambda-form-p (cadr call))
       (let ((formals (cadr (cadr call))))
	 (and (consp formals) (null (cdr formals)) (symbolp (car formals))
	      (let ((*downward-uses* '()))
		(and (only-called-p (car formals) (caddr (cadr call)))
		     (or *downward-uses* t)))))))

(defun escape-call/cc-form (escape args)
  "The call of ARGS' procedure with an escape-only continuation, ESCAPE
being ESCAPE-CALL/CC-P's: guarded, where top-level procedures' being
downward may change, by the checks *DOWNWARD-GUARD-HOOK* makes."
  (let ((checks (and (listp escape) *downward-guard-hook*
		     (remove-duplicates (loop for (operator . i) in escape
					      for check = (funcall *downward-guard-hook* operator i)
					      when check collect check)
					:test #'equal))))
    (if checks
	`(,(sym "%guarded-escape-call/cc")
	  ,(reduce (lambda (c rest) `(,(sym "if") ,c ,rest (,(sym "quote") ,qs:false)))
		   checks :from-end t)
	  ,@args)
	`(,(sym "%escape-call/cc") ,@args))))

(defun note-downward-uses (uses)
  (when (listp *downward-uses*)
    (dolist (u uses) (pushnew u *downward-uses* :test #'equal)))
  t)

(defun downward-uses (x body)
  "The top-level procedures' parameters BODY passes X to."
  (let ((*downward-uses* '()))
    (only-called-p x body)
    *downward-uses*))

(defun operator-downward-flags (operator)
  (or (and *self-reference-hook*
	   (loop for (definition . flags) in *top-level-downward*
		 when (eq (funcall *self-reference-hook* operator definition) :reads)
		   return flags))
      (and *downward-operator-hook* (funcall *downward-operator-hook* operator))))

(defun definition-formals (definition)
  (let* ((l (defined-lambda (fourth definition))) (formals (and l (cadr l))))
    (and formals (listp formals) (null (cdr (last formals))) (every #'symbolp formals)
	 l)))

(defun find-top-level-downward (form)
  "((definition . flags) ...) for FORM's top-level definitions (by
*DEFINITION-OPERATORS*) of lambdas with fixed parameters: assume each
parameter downward, and strike out those the lambda lets escape."
  (let ((out '()))
    (labels ((walk (e)
	       (cond ((or (atom e) (quote-form-p e) (lambda-form-p e)))
		     ((and (scheme-symbol-p (car e))
			   (member (qs:scheme-symbol-name (car e)) *definition-operators* :test #'string=)
			   (= (length e) 4))
		      (let ((l (definition-formals e)))
			(when l
			  (push (cons e (make-list (length (cadr l)) :initial-element t)) out))))
		     ((or (keyword-p (car e) "BEGIN") (keyword-p (car e) "IF"))
		      (mapc #'walk (cdr e))))))
      (when (and *definition-operators* *downward-datum-hook*)
	(walk form)))
    (when out
      (let ((*top-level-downward* out))
	(loop while (let ((changed nil))
		      (loop for (definition . flags) in out
			    for l = (definition-formals definition)
			    do (loop for cell on flags for x in (cadr l)
				     when (and (car cell) (not (only-called-p x (caddr l))))
				       do (setf (car cell) nil changed t)))
		      changed))))
    (remove-if (lambda (d) (notany #'identity (cdr d))) out)))

(defun note-downward-definitions (form)
  "FORM with each top-level definition in *TOP-LEVEL-DOWNWARD* wrapped in
%note-downward, which records its procedure's downward parameters (the
definitions found before GUARD-SELF-CALLS made some others)."
  (if (null *top-level-downward*)
      form
      (labels ((note (definition)
		 ;; the original definition of the variable DEFINITION defines
		 (let ((d (find-if (lambda (d) (and (equal (second (car d)) (second definition))
						     (equal (third (car d)) (third definition))))
				   *top-level-downward*)))
		   (and d
			(let* ((l (definition-formals (car d)))
			       (uses (loop for f in (cdr d) for x in (cadr l)
					   collect (and f (downward-uses x (caddr l)))))
			       (data (loop for us in uses
					   collect (loop for (operator . i) in us
							 for datum = (funcall *downward-datum-hook* operator)
							 unless datum do (return :none)
							 collect (cons datum i))))
			       (flags (loop for f in (cdr d) for ds in data collect (and f (listp ds)))))
			  (and (some #'identity flags)
			       (list (first definition) (second definition) (third definition)
				     (list (sym "%note-downward") (fourth definition)
					   (list (sym "quote") flags)
					   (list (sym "quote") (mapcar (lambda (ds) (if (listp ds) ds '())) data)))))))))
	       (walk (e)
		 (cond ((atom e) e)
		       ((quote-form-p e) e)
		       ((lambda-form-p e) e)
		       ((and (scheme-symbol-p (car e))
			     (member (qs:scheme-symbol-name (car e)) *definition-operators* :test #'string=)
			     (= (length e) 4))
			(or (note e) e))
		       ((or (keyword-p (car e) "BEGIN") (keyword-p (car e) "IF"))
			(cons (car e) (mapcar #'walk (cdr e))))
		       (t e))))
	(walk form))))

(defparameter *procedure-arguments*
  '(("map" 0) ("for-each" 0) ("vector-map" 0) ("vector-for-each" 0)
    ("string-map" 0) ("string-for-each" 0) ("apply" 0) ("call-with-values" 0 1)
    ("find" 0) ("filter" 0) ("partition" 0) ("fold-left" 0) ("fold-right" 0)
    ("remp" 0) ("memp" 0) ("assp" 0) ("exists" 0) ("for-all" 0)
    ("list-sort" 0) ("vector-sort" 0) ("vector-sort!" 0)
    ("member" 2) ("assoc" 2) ("hashtable-update!" 2))
  "Calling primitives that call only the procedures passed to them, and
which arguments those are (counting from 0).  A call to one passing only
safe procedures can't capture.")

(defun safe-procedure-p (e)
  "Whether E evaluates to a procedure whose calls can't capture: a safe
procedure's variable, a primitive that calls no procedure, or a lambda
whose body can't capture."
  (cond ((lambda-form-p e) (not (may-capture-p (caddr e))))
	;; a guard's checked procedure (GUARDED-REFERENCE-P)
	((and (consp e) (consp (cdr e)) (equal (primitive-name (car e)) "%safe-procedure")) t)
	;; cpdx's mark on a lambda (src/cpdx.lisp)
	((and (consp e) (consp (cdr e)) (equal (primitive-name (car e)) "%cp-dx"))
	 (safe-procedure-p (cadr e)))
	((and *safe-procedures* (symbolp e) (gethash e *safe-procedures*)) t)
	((and *assumed-safe-variables* (symbolp e) (gethash e *assumed-safe-variables*)) t)
	((safe-location-p e) t)
	((safe-operator-p e) t)
	((or (scheme-symbol-p e) (and (consp e) (keyword-p (car e) "PRIMITIVE")))
	 (let ((name (primitive-name e)))
	   (and name (not (member name *calling-primitives* :test #'string=)))))))

(defun safe-primitive-call-p (call)
  "Whether CALL is to one of *PROCEDURE-ARGUMENTS* with safe procedures,
or a %parametric-call with safe procedures in its positions."
  (when (and (equal (primitive-name (car call)) "%parametric-call")
	     (consp (cdr call)) (quote-form-p (cadr call)) (consp (cddr call)))
    (return-from safe-primitive-call-p
      (let ((args (cdddr call)))
	(every (lambda (i) (let ((a (nthcdr i args))) (and a (safe-procedure-p (car a)))))
	       (cadr (cadr call))))))
  (let* ((name (primitive-name (car call)))
	 (positions (and name (cdr (assoc name *procedure-arguments* :test #'string=)))))
    (and positions
	 (every (lambda (i) (let ((arg (nthcdr (1+ i) call))) (or (null arg) (safe-procedure-p (car arg)))))
		positions))))

(defun plain-primitive-call-p (call)
  "Whether CALL, to a primitive with a frame-aware version, can use the
primitive itself: no procedure passed to it can capture, or for
call-with-values, the producer can't (the consumer is called in tail
position)."
  (or (safe-primitive-call-p call)
      (and (equal (primitive-name (car call)) "call-with-values")
	   (cdr call) (safe-procedure-p (cadr call)))))

(defvar *safe-call-hook* nil
  "NIL, or a function of a combination: true if the call can't capture
though its operator isn't known safe (--racket's imports that are safe
when the procedures passed them are, src/racket/linklet/compiler.lisp).")

(defun capturing-call-p (call)
  "Whether CALL, a combination, may capture."
  (and (not *no-captures*) (calling-call-p (car call)) (not (safe-primitive-call-p call))
       (not (and *safe-call-hook* (funcall *safe-call-hook* call)))))

(defun may-capture-p (e)
  "Whether evaluating E (not the bodies of the lambdas in it, unless
called on the spot) may make a call that captures, in any position."
  (cond ((atom e) nil)
	((quote-form-p e) nil)
	((lambda-form-p e) nil)
	((keyword-p (car e) "PRIMITIVE") nil)
	((or (keyword-p (car e) "IF") (keyword-p (car e) "BEGIN"))
	 (some #'may-capture-p (cdr e)))
	((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
	 (may-capture-p (caddr e)))
	((keyword-p (car e) "LETREC")
	 (or (some (lambda (b) (may-capture-p (cadr b))) (cadr e))
	     (may-capture-p (caddr e))))
	((lambda-form-p (car e))
	 (or (may-capture-p (caddr (car e))) (some #'may-capture-p (cdr e))))
	(t (or (capturing-call-p e)
	       (may-capture-p (car e))
	       (some #'may-capture-p (cdr e))))))

(defun lambda-form-p (x) (and (consp x) (keyword-p (car x) "LAMBDA")))
(defun quote-form-p (x) (and (consp x) (keyword-p (car x) "QUOTE")))

(defun let-form-p (e)
  "((lambda (v ...) body) arg ...), with as many arguments as variables."
  (and (consp e) (lambda-form-p (car e))
       (listp (cadr (car e))) (null (cdr (last (cadr (car e)))))
       (= (length (cadr (car e))) (length (cdr e)))))

(defun atomic-p (x)
  (or (atom x) (quote-form-p x) (lambda-form-p x)
      (and (consp x) (keyword-p (car x) "PRIMITIVE"))))

(defun simple-p (e)
  "Whether E makes no call that may capture (outside nested lambdas)."
  (cond ((atomic-p e) t)
	(t (let ((head (car e)))
	     (cond ((or (keyword-p head "IF") (keyword-p head "BEGIN"))
		    (every #'simple-p (cdr e)))
		   ((or (keyword-p head "SET!") (keyword-p head "DEFINE"))
		    (simple-p (caddr e)))
		   ((keyword-p head "LETREC")
		    (and (every (lambda (b) (simple-p (cadr b))) (cadr e))
			 (simple-p (caddr e))))
		   ((lambda-form-p head)
		    (and (simple-p (caddr head)) (every #'simple-p (cdr e))))
		   (t (and (not (capturing-call-p e)) (every #'simple-p (cdr e)))))))))

(defun wrap-barrier (call)
  "CALL, in a barrier frame if its operator is one of *BARRIER-PRIMITIVES*."
  (let ((name (and (consp call) (primitive-name (car call)))))
    (if (and name (member name *barrier-primitives* :test #'string=)
	     (not (and (member name '("member" "assoc") :test #'string=)
		       (< (length call) 4))))
	`(%barrier ,name ,call)
	call)))

(defun replacement (x)
  (let ((name (primitive-name x)))
    (let ((new (and name (cdr (assoc name *full-replacements* :test #'string=)))))
      (if new (sym new) x))))

(defun fresh ()
  (funcall (host-ref "gensym")))

(defun fresh-named (source)
  "A fresh variable with SOURCE (a string, or NIL) as its source name."
  (let ((g (fresh)))
    (when source (setf (get g :source-name) source))
    g))

(defun lambda-marker-name (l)
  "The name a '(:scheme-name . id) first in lambda L's body gives it, a string."
  (multiple-value-bind (marker) (racket-name-marker (caddr l))
    (and marker (eq (car (cadr marker)) :scheme-name)
	 (qs:scheme-symbol-name (cdr (cadr marker))))))

(defun fresh-from (v)
  "A fresh variable standing for V: with V's source name, for backtraces."
  (let ((g (fresh))
	(source (and (symbolp v) (get v :source-name))))
    (when source (setf (get g :source-name) source))
    g))

(defparameter +machine-prefix+ "%machine"
  "The start of the name of a machine's function, which tells a backtrace
(src/guile/stacks.lisp) its frames from others.")

(defun fresh-machine-name (&optional procedure-name rest (captured 0))
  "A name for a machine: unique, with * after the prefix if REST (its
procedure's last parameter is a rest list), +N+ if N variables its
procedure closes over are passed to it (CAPTURED), and with
PROCEDURE-NAME (a Scheme symbol), the procedure's, after a |."
  (let* ((g (fresh))
	 (name (format nil "~A~:[~;*~]~@[+~D+~]~A~@[|~A~]" +machine-prefix+ rest
		       (and (plusp captured) captured) (symbol-name g)
		       (and procedure-name
			    (if (stringp procedure-name) procedure-name (qs:scheme-symbol-name procedure-name))))))
    (if (symbol-package g) (intern name (symbol-package g)) (make-symbol name))))

(defun machine-rest-p (machine)
  "Whether machine MACHINE's procedure's last parameter is a rest list."
  (let ((name (symbol-name machine)))
    (and (> (length name) (length +machine-prefix+))
	 (char= (char name (length +machine-prefix+)) #\*))))

(defun machine-own-arguments (machine)
  "How many of machine MACHINE's arguments, its first, aren't its
procedure's: the site to enter at, the value and frame to resume, and
the variables its procedure closes over, if they're passed (BUILD-MACHINE)."
  (let* ((name (symbol-name machine))
	 (at (+ (length +machine-prefix+) (if (machine-rest-p machine) 1 0))))
    (if (and (< at (length name)) (char= (char name at) #\+))
	(+ 2 (parse-integer name :start (1+ at) :junk-allowed t))
	2)))

(defun machine-procedure-name (machine)
  "The name of the procedure whose machine is named MACHINE, a string; or NIL."
  (let ((at (position #\| (symbol-name machine))))
    (and at (subseq (symbol-name machine) (1+ at)))))

(defun procedure-name-marker-p (x)
  "Whether X is the expression that names a lambda in its body:
'(:procedure-name . name)."
  (and (quote-form-p x) (consp (cadr x)) (eq (car (cadr x)) :procedure-name)))

(defun strip-procedure-name (body)
  "BODY without its leading name marker, and the name."
  (if (and (consp body) (keyword-p (car body) "BEGIN") (consp (cdr body))
	   (procedure-name-marker-p (cadr body)))
      (values (if (cdddr body) (cons (car body) (cddr body)) (caddr body))
	      (cdr (cadr (cadr body))))
      (values body nil)))

(defun machine-name-p (x)
  (and (symbolp x)
       (let ((name (symbol-name x)))
	 (and (> (length name) (length +machine-prefix+))
	      (string= +machine-prefix+ name :end2 (length +machine-prefix+))))))

(defun formal-variables (formals)
  (cond ((null formals) '())
	((symbolp formals) (list formals))
	(t (cons (car formals) (formal-variables (cdr formals))))))

;;; ------------------------------------------------------------------
;;; Boxing assigned variables
;;;
;;; A variable that is assigned, bound in a procedure that becomes a
;;; machine, is boxed (a cons): the frame then holds the box, which a
;;; re-entered frame shares.  Exempt are the variables psyntax's letrec*
;;; (internal definitions) assigns once, when no site can run between
;;; the variable's binding and its assignment.

(defun box-assigned (form)
  (let ((counts (make-hash-table :test 'eq))	; lexical -> assignments
	(binder (make-hash-table :test 'eq))	; lexical -> machine-p of its procedure
	(exempt (make-hash-table :test 'eq))
	(boxed (make-hash-table :test 'eq))
	(lifted (make-hash-table :test 'eq))	; lexical -> free in a chunk to be lifted
	(lexicals (and *lift-chunks* (lexical-variables form))))
    (labels ((scan (e machine-p)
	       ;; MACHINE-P: whether the enclosing procedure has sites
	       (when (and *lift-chunks* (chunk-call-p e))
		 (dolist (v (free-lexicals e lexicals)) (setf (gethash v lifted) t)))
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e)
		      (let ((m (not (tail-simple-p (caddr e)))))
			(dolist (v (formal-variables (cadr e))) (setf (gethash v binder) m))
			(scan (caddr e) m)))
		     ((let-form-p e)
		      (dolist (v (cadr (car e))) (setf (gethash v binder) machine-p))
		      (note-letrec* e)
		      (dolist (a (cdr e)) (scan a machine-p))
		      (scan (caddr (car e)) machine-p))
		     ((keyword-p (car e) "SET!")
		      (incf (gethash (cadr e) counts 0))
		      (scan (caddr e) machine-p))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e))
			(setf (gethash (car b) binder) machine-p)
			(scan (cadr b) machine-p))
		      (scan (caddr e) machine-p))
		     (t (dolist (x e) (scan x machine-p)))))
	     (note-letrec* (e)
	       ;; ((lambda (v ...) (begin (set! v e) ... body)) '#f ...), or
	       ;; '#<unassigned> (--racket's linklet bodies): each v set
	       ;; before any site can run, the sets perhaps among other
	       ;; simple forms and in nested begins
	       (let ((vars (cadr (car e))) (body (caddr (car e))))
		 (when (and (every (lambda (a) (or (equal a `(,(sym "quote") ,qs:false))
						   (equal a `(,(sym "quote") ,qs:unassigned))))
				   (cdr e))
			    (consp body) (keyword-p (car body) "BEGIN"))
		   (labels ((each (forms)
			      ;; NIL once a form may capture
			      (dolist (s forms t)
				(cond ((not (simple-p s)) (return nil))
				      ((and (consp s) (keyword-p (car s) "BEGIN"))
				       (unless (each (cdr s)) (return nil)))
				      ((and (consp s) (keyword-p (car s) "SET!") (member (cadr s) vars))
				       (setf (gethash (cadr s) exempt) t))))))
		     (each (cdr body))))))
	     (rewrite (e)
	       (cond ((and (symbolp e) (gethash e boxed)) `(car ,e))
		     ((atom e) e)
		     ((quote-form-p e) e)
		     ((lambda-form-p e)
		      (let* ((formals (cadr e))
			     (bvs (remove-if-not (lambda (v) (gethash v boxed)) (formal-variables formals)))
			     (body (rewrite (caddr e))))
			`(,(car e) ,formals
			  ,(if bvs
			       `((,(sym "lambda") ,bvs ,body) ,@(mapcar (lambda (v) `(list ,v)) bvs))
			       body))))
		     ((and (keyword-p (car e) "SET!") (gethash (cadr e) boxed))
		      `(rplaca ,(cadr e) ,(rewrite (caddr e))))
		     ((keyword-p (car e) "SET!")
		      `(,(car e) ,(cadr e) ,(rewrite (caddr e))))
		     ((keyword-p (car e) "LETREC")
		      `(,(car e) ,(mapcar (lambda (b)
					    (list (car b)
						  (if (gethash (car b) boxed)
						      `(list ,(rewrite (cadr b)))
						      (rewrite (cadr b)))))
					  (cadr e))
			,(rewrite (caddr e))))
		     (t (mapcar #'rewrite e)))))
      (scan form (not (tail-simple-p form)))
      (maphash (lambda (v n)
		 (when (and (plusp n)
			    (or (gethash v lifted)
				(and (gethash v binder)
				     (not (and (= n 1) (gethash v exempt))))))
		   (setf (gethash v boxed) t)))
	       counts)
      ;; A boxed letrec-bound variable is bound to a box of its value.
      (if (zerop (hash-table-count boxed)) form (rewrite form)))))

;;; ------------------------------------------------------------------
;;; Closures over a machine's variables
;;;
;;; A machine's variables are assigned when a frame is resumed, and Lisp
;;; keeps an assigned variable that a closure refers to in a cell of its
;;; own on the heap.  But a Scheme variable that nothing assigns keeps
;;; the value it's bound to, so a closure made in a machine is closed
;;; over copies of those it refers to instead:
;;;
;;;    ((lambda (x*) (lambda () ... x* ...)) x)
;;;
;;; A machine is itself a procedure, which frames refer to, so a closure
;;; of a lambda that becomes one was two: the lambda's and its machine's.
;;; The variables such a machine would close over are its first
;;; parameters instead, and so in its frames where they're live, and the
;;; machine a constant (CAPTURED-PARAMETERS).

(defvar *data-variables* nil
  "A hash table of the variables, in the form being transformed, that a
lambda binds and nothing assigns; or NIL.")

(defvar *procedure-variables* nil
  "A hash table of the other variables the form binds: to :CLOSED for a
letrec's procedure that refers to no variable outside it but others that
are, to :OPEN for the rest; or NIL.")

(defun classify-variables (form)
  "Values for *DATA-VARIABLES* and *PROCEDURE-VARIABLES* for FORM."
  (let ((data (make-hash-table :test 'eq))
	(procedures (make-hash-table :test 'eq))
	(lexicals (make-hash-table :test 'eq))
	(assigned '())
	(lambdas '()))			; (variable . lambda) of letrecs
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e)
		      (dolist (v (formal-variables (cadr e)))
			(setf (gethash v data) t (gethash v lexicals) t))
		      (walk (caddr e)))
		     ((keyword-p (car e) "SET!")
		      (push (cadr e) assigned)
		      (walk (caddr e)))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e))
			(setf (gethash (car b) procedures) (if (lambda-form-p (cadr b)) :closed :open)
			      (gethash (car b) lexicals) t)
			(when (lambda-form-p (cadr b)) (push b lambdas))
			(walk (cadr b)))
		      (walk (caddr e)))
		     (t (loop for x on e do (walk (car x)) while (consp (cdr x)))))))
      (walk form)
      (dolist (v assigned)
	(when (gethash v lexicals)
	  (remhash v data)
	  (setf (gethash v procedures) :open)))
      ;; A lifted chunk's parameters have the names of the variables it
      ;; refers to (LIFT-CHUNKS): a procedure's is not to be moved.
      (loop for v being the hash-keys of procedures
	    do (when (gethash v data)
		 (remhash v data)
		 (setf (gethash v procedures) :open)))
      ;; what refers to an open one, or to a data variable, is open
      (let ((users (make-hash-table :test 'eq)) (open '()))
	(loop for (f l) in lambdas
	      do (dolist (v (free-lexicals l lexicals))
		   (if (eq (gethash v procedures) :closed)
		       (push f (gethash v users))
		       (push f open))))
	(loop while open
	      do (let ((f (pop open)))
		   (unless (eq (gethash f procedures) :opened)
		     (setf (gethash f procedures) :opened)
		     (dolist (g (gethash f users)) (push g open)))))
	(maphash (lambda (v kind) (when (eq kind :opened) (setf (gethash v procedures) :open)))
		 procedures)))
    (values data procedures)))

(defmacro with-classified-variables ((form) &body body)
  `(multiple-value-bind (*data-variables* *procedure-variables*) (classify-variables ,form)
     ,@body))

(defvar *m* nil "The machine being built (MACHINE), or NIL.")

(defun rename-variables (e names)
  "E with each variable that has one in table NAMES replaced by it."
  (labels ((walk (x)
	     (cond ((null x) x)
		   ((symbolp x) (or (gethash x names) x))
		   ((atom x) x)
		   ((quote-form-p x) x)
		   (t (let* ((head (list nil)) (tail head))
			(loop do (setf (cdr tail) (list (walk (car x))) tail (cdr tail)
				       x (cdr x))
			      while (consp x))
			(setf (cdr tail) (walk x))
			(cdr head))))))
    (walk e)))

(defun over-copies (e &optional (closures e))
  "E, an expression in machine *M*, closed over copies of the data
variables CLOSURES, what in it makes closures, refers to."
  (let ((free (and *m* *data-variables* (free-lexicals closures *data-variables*))))
    (if (null free)
	e
	(let ((names (make-hash-table :test 'eq)) (copies '()))
	  (dolist (v free)
	    (let ((copy (fresh-from v)))
	      (setf (gethash v names) copy)
	      (push copy copies)))
	  `((,(sym "lambda") ,(reverse copies) ,(rename-variables e names)) ,@free)))))

;;; ------------------------------------------------------------------
;;; Simple expressions, and procedures

(defvar *in-line-lambdas* '()
  "The lambdas in *M* closed over no copies (OVER-COPIES), but over its
own variables: a primitive's operands, perhaps compiled in line, and
those made on the stack (%cp-dx).")

(defvar *let-operator* nil
  "True while TRANSFORM-LAMBDA transforms a let's operator: its body is
the machine's own.")

(defun letrec-bindings (variable value)
  "Bindings for a letrec that binds VARIABLE to VALUE, transformed: a
machine, (letrec ((m (lambda ...))) (lambda ...)), contributes its own
binding too, so that a letrec of procedures stays one of lambdas, which
the translator makes LABELS functions."
  (if (and (consp value) (keyword-p (car value) "LETREC") (lambda-form-p (caddr value))
	   (every (lambda (b) (lambda-form-p (cadr b))) (cadr value)))
      (append (cadr value) (list (list variable (caddr value))))
      (list (list variable value))))

(defun simple (e)
  "Simple E with its lambdas transformed and its references to the
primitives in *FULL-REPLACEMENTS* replaced."
  (cond ((quote-form-p e) e)
	((and (consp e) (keyword-p (car e) "PRIMITIVE")) (replacement e))
	((symbolp e) (if (scheme-symbol-p e) (replacement e) e))
	((atom e) e)
	((lambda-form-p e) (over-copies (simple-lambda e)))
	((and *m* (keyword-p (car e) "%CP-DX"))
	 ;; an operand made on the stack, around its call: no copies between
	 (let ((e (let ((*m* nil)) (mapcar #'simple e))))
	   (push e *in-line-lambdas*)
	   e))
	((keyword-p (car e) "LETREC")
	 (over-copies
	  (let ((*m* nil))
	    `(,(car e) ,(mapcan (lambda (b)
				  (letrec-bindings (car b) (transform-bound-lambda (car b) (cadr b))))
				(cadr e))
	      ,(simple (caddr e))))))
	((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
	 `(,(car e) ,(cadr e) ,(simple (caddr e))))
	((plain-primitive-call-p e) (cons (car e) (mapcar #'simple (cdr e))))
	((escape-call/cc-p e) (escape-call/cc-form (escape-call/cc-p e) (mapcar #'simple (cdr e))))
	((and *m* (lambda-form-p (car e)))
	 `(,(let ((*let-operator* t)) (transform-lambda (car e))) ,@(mapcar #'simple (cdr e))))
	((and *m* (not (consp (car e))) (primitive-name (car e)) (some #'lambda-form-p (cdr e)))
	 ;; perhaps compiled in line with its lambdas, which stay operands
	 (let ((e (mapcar (lambda (x) (if (lambda-form-p x) (simple-lambda x) (simple x))) e)))
	   (over-copies (wrap-barrier e) (remove-if-not #'consp (cdr e)))))
	(t (wrap-barrier (mapcar #'simple e)))))

(defun simple-lambda (e)
  "Lambda E, not called on the spot, transformed."
  ;; one MARK-SAFE-LAMBDAS marked: its closures noted safe
  (multiple-value-bind (safe body) (safe-code-marker (caddr e))
    (if safe
	`(,(sym "%note-safe-code") ,(transform-lambda (list (car e) (cadr e) body)))
	(transform-lambda e))))

(defun tail-simple-p (e)
  "Whether E makes no call that may capture except in tail position: a
procedure with such a body needs no machine."
  (cond ((simple-p e) t)
	(t (let ((head (car e)))
	     (cond ((keyword-p head "IF")
		    (and (simple-p (cadr e)) (tail-simple-p (caddr e)) (tail-simple-p (cadddr e))))
		   ((keyword-p head "BEGIN")
		    (and (every #'simple-p (butlast (cdr e))) (tail-simple-p (car (last e)))))
		   ((keyword-p head "LETREC")
		    (and (every (lambda (b) (simple-p (cadr b))) (cadr e))
			 (tail-simple-p (caddr e))))
		   ((let-form-p e)
		    (and (every #'simple-p (cdr e)) (tail-simple-p (caddr head))))
		   ((or (keyword-p head "SET!") (keyword-p head "DEFINE")) nil)
		   (t (every #'simple-p e)))))))

(defun racket-name-marker (body)
  "BODY's leading '(:racket-name . id), --racket's name for its lambda
(src/racket/linklet/compiler.lisp, NAME-LAMBDA), or '(:scheme-name . id),
a REPL definition's (HOST-EVAL), and BODY without it."
  (if (and (consp body) (keyword-p (car body) "BEGIN") (consp (cdr body))
	   (quote-form-p (cadr body)) (consp (cadr (cadr body)))
	   (member (car (cadr (cadr body))) '(:racket-name :scheme-name)))
      (values (cadr body) (if (cdddr body) (cons (car body) (cddr body)) (caddr body)))
      (values nil body)))

(defun transform-lambda (e &optional self binder)
  "Lambda E transformed, a --racket name marker kept first in the result's
body.  SELF: the variable a letrec or definition binds to E, if E is a
known procedure; BINDER: that variable, known or not (its source name
names E's machine, for backtraces)."
  (multiple-value-bind (safe body) (safe-code-marker (caddr e))
    (when safe (setq e (list (car e) (cadr e) body))))
  (multiple-value-bind (marker body) (racket-name-marker (caddr e))
    (let ((l (transform-lambda-1 (if marker (list (car e) (cadr e) body) e) self
				 (if (and marker (eq (car (cadr marker)) :scheme-name)) (cdr (cadr marker)) binder))))
      (labels ((named (l)
		 (cond ((and (lambda-form-p l) (null (cdddr l)))
			(list (car l) (cadr l) (list (sym "begin") marker (caddr l))))
		       ;; a machine: (letrec ((m machine-lambda)) (lambda formals ...))
		       ((and (consp l) (keyword-p (car l) "LETREC") (null (cdddr l)))
			(list (car l) (cadr l) (named (caddr l))))
		       (t l))))
	(if marker (named l) l)))))

(defvar *frameless-stack-checks* nil
  "True if a procedure without sites checks *STACK-LIMIT* as it's entered,
as a machine's frames do (Guile mode: call-with-stack-overflow-handler;
recursion that makes no frames otherwise runs to the control stack's
end, which the condition handlers have no stack left for).  Bound while
Guile's code is translated (src/guile/boot.lisp, cache.lisp): other
modes have no stack limits, and the check cost fib a fifth of its time.")

(defvar *guarded-frameless* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "The F variables of GUARD-DEFINITION: they check no stack limit, their
W running M instead while one is in force.")

(defmacro %check-stack-limit ()
  `(unless (zerop **stack-limits**) (when *stack-limit* (check-stack-limit))))

(defun check-stack-limit ()
  (let ((sp #+sbcl (sb-sys:sap-int (sb-vm::current-sp)) #-sbcl 0))
    (when (> (abs (- sp (car *stack-limit*))) (cdr *stack-limit*))
      (let ((*stack-limit* nil))
	(error 'stack-limit-reached)))))

;;; Which of them: a recursion that takes stack makes a call that isn't a
;;; tail call in one of its procedures, which can reach that procedure
;;; again.  A loop needs no check, nor a procedure that only calls others.

(defvar *known-calls* nil
  "While a top-level form is transformed, with *FRAMELESS-STACK-CHECKS*: a
known procedure's variable -> what KNOWN-CALLS found.")

(defun known-calls (body)
  "The calls BODY makes, not those of the lambdas in it: a list of (callee
. tail), CALLEE a known procedure's variable, or T for anything that
might call any procedure."
  (let ((calls '()))
    (labels ((call (e tail)
	       (let ((f (car e)))
		 (cond ((and (symbolp f) *known-procedures* (gethash f *known-procedures*))
			(push (cons f tail) calls))
		       ;; a primitive or a procedure of another file that calls none
		       ;; but what it's passed
		       ((or (and (symbolp f) (not (scheme-symbol-p f))) (safe-operator-p f) (safe-location-p f)
			    (and (primitive-name f) (not (member (primitive-name f) *calling-primitives* :test #'string=)))))
		       (t (push (cons t tail) calls)))))
	     (walk (e tail)
	       (cond ((or (atom e) (quote-form-p e) (lambda-form-p e) (keyword-p (car e) "PRIMITIVE")))
		     ((keyword-p (car e) "IF")
		      (walk (cadr e) nil) (dolist (x (cddr e)) (walk x tail)))
		     ((keyword-p (car e) "BEGIN")
		      (loop for (x . more) on (cdr e) do (walk x (and tail (null more)))))
		     ((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE")) (walk (caddr e) nil))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e)) (walk (cadr b) nil))
		      (walk (caddr e) tail))
		     ((lambda-form-p (car e))
		      (dolist (x (cdr e)) (walk x nil))
		      (walk (caddr (car e)) tail))
		     (t (call e tail)
			(walk (car e) nil)
			(loop for x on (cdr e) while (consp x) do (walk (car x) nil))))))
      (walk body t))
    calls))

(defun takes-stack-p (self body)
  "Whether BODY, known procedure SELF's, makes a call that isn't a tail
call and can reach SELF."
  (let ((table (or *known-calls* (make-hash-table :test 'eq))) (seen (list self)))
    (labels ((calls (v)
	       (multiple-value-bind (found there) (gethash v table)
		 (if there
		     found
		     (setf (gethash v table)
			   (known-calls (let ((l (gethash v *known-procedures*))) (if l (caddr l) body)))))))
	     (reaches (v)
	       (cond ((or (eq v t) (eq v self)) t)
		     ((member v seen :test #'eq) nil)
		     (t (push v seen)
			(loop for (callee) in (calls v) thereis (reaches callee))))))
      (loop for (callee . tail) in (known-calls body)
	      thereis (and (not tail) (reaches callee))))))

;;; A small procedure that calls itself (fib) spends a good part of its
;;; time on the check.  No limit can come into force while a procedure that
;;; can't capture runs (a limit is set around a call of a procedure), so
;;; that the one test at the call from outside does for all: the procedure
;;; is made
;;;
;;;    (letrec ((P (lambda (n) (if <no limit> (F n) <checked: ... (P (- n 1)) ...>)))
;;;             (F (lambda (n) ... (F (- n 1)) ...)))
;;;      ...)

(defparameter *unchecked-recursion-limit* 150
  "The biggest procedure, in conses, compiled a second time without the
check of the stack's limit.")

(defun %as-boolean (x) (if x qs:true qs:false))
(setf (get '%as-boolean 'truep-of) t)	; PUSH-TRUEP

(defun copy-core (e renamed)
  "E with fresh variables for those it binds; RENAMED: ((variable . new) ...)
for others."
  (let ((names (make-hash-table :test 'eq)))
    (loop for (v . new) in renamed do (setf (gethash v names) new))
    (labels ((bind (v) (setf (gethash v names) (fresh-named (or (get v :source-name) (symbol-name v)))))
	     (formals (f) (cond ((null f) nil)
				((symbolp f) (bind f))
				(t (cons (bind (car f)) (formals (cdr f))))))
	     (copy (e)
	       (cond ((symbolp e) (values (gethash e names e)))
		     ((atom e) e)
		     ((or (quote-form-p e) (keyword-p (car e) "PRIMITIVE")) e)
		     ((lambda-form-p e) (let ((f (formals (cadr e)))) (list* (car e) f (mapcar #'copy (cddr e)))))
		     ((keyword-p (car e) "LETREC")
		      (let ((new (mapcar (lambda (b) (bind (car b))) (cadr e))))
			(list* (car e) (mapcar (lambda (n b) (list n (copy (cadr b)))) new (cadr e)) (mapcar #'copy (cddr e)))))
		     (t (loop for x on e collect (copy (car x)) while (consp (cdr x)))))))
      (copy e))))

(defun add-unchecked-recursions (form)
  "FORM with its small procedures that can't capture and take stack by
calling themselves made two, as above.  Second value: whether any was."
  (let ((changed nil))
    (labels ((call-of (self e)
	       ;; the calls E makes of SELF, its own but for those of lambdas in it
	       (find self (known-calls e) :key #'car))
	     (walk (e)
	       (cond ((or (atom e) (quote-form-p e)) e)
		     ((lambda-form-p e) (list* (car e) (cadr e) (walk-list (cddr e))))
		     ((keyword-p (car e) "LETREC")
		      (list* (car e)
			     (loop for (v l) in (cadr e)
				   for body = (and (lambda-form-p l) (listp (cadr l)) (null (cdr (last (cadr l)))) (caddr l))
				   if (and body (gethash v *safe-procedures*) (gethash v *known-procedures*)
					   (<= (tree-size body) *unchecked-recursion-limit*)
					   (call-of v body) (takes-stack-p v body))
				     append (let ((f (fresh-named (or (get v :source-name) (symbol-name v))))
						  (l (list (car l) (cadr l) (walk body))))
					      (setq changed t)
					      (setf (gethash f *guarded-frameless*) t)
					      (list (list v (list (car l) (cadr l)
								  (multiple-value-bind (body name) (strip-procedure-name (caddr l))
								    (let ((new `(,(sym "if") (%as-boolean (zerop **stack-limits**)) (,f ,@(cadr l)) ,body)))
								      ;; the marker stays the body's first form
								      (if name `(,(sym "begin") ,(cadr (caddr l)) ,new) new)))))
						    (list f (copy-core l (list (cons v f))))))
				   else collect (list v (walk l)))
			     (walk-list (cddr e))))
		     (t (walk-list e))))
	     (walk-list (l)
	       (if (consp l)
		   (let ((a (walk (car l))) (d (walk-list (cdr l))))
		     (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
		   l)))
      (let ((new (walk form)))
	(values (if changed new form) changed)))))

(defun transform-lambda-1 (e &optional self binder)
  (multiple-value-bind (body name) (strip-procedure-name (caddr e))
    (unless name
      (setq name (and (symbolp binder)
		      (or (get binder :source-name)
			  ;; a REPL definition's own name (TRANSFORM-LAMBDA)
			  (and (symbol-package binder) (not (find #\$ (symbol-name binder)))
			       binder)))))
    (let ((formals (cadr e)))
      (if (tail-simple-p body)
	  `(,(car e) ,formals ,(let ((body (keep-tail-frames
					    (let ((*m* (and *let-operator* *m*)) (*let-operator* nil))
					      (simple body)))))
				 ;; a named procedure's: recursion goes through one
				 (if (and *frameless-stack-checks* self (not (gethash self *guarded-frameless*))
					  (takes-stack-p self (caddr e)))
				     `(,(sym "begin") (%check-stack-limit) ,body)
				     body)))
	  (build-machine formals body
			 (and self (listp formals) (null (cdr (last formals)))
			      (not (makes-closures-p body))
			      self)
			 name)))))

(defun makes-closures-p (e)
  "Whether evaluating E can make a closure (a lambda not called on the
spot)."
  (cond ((atom e) nil)
	((quote-form-p e) nil)
	((lambda-form-p e) t)
	((lambda-form-p (car e)) (or (makes-closures-p (caddr (car e))) (some #'makes-closures-p (cdr e))))
	(t (loop for x on e thereis (makes-closures-p (car x)) while (consp (cdr x))))))

(defun transform-bound-lambda (variable value)
  "VALUE, bound to VARIABLE by a letrec or definition, transformed."
  (if (lambda-form-p value)
      (transform-lambda value (and *known-procedures* (gethash variable *known-procedures*) variable)
			variable)
      (simple value)))

;;; ------------------------------------------------------------------
;;; Machines

(defstruct (machine (:conc-name m-))
  (self nil)				; the procedure's variable, for self tail calls
  (params '())
  (statements '())			; reversed
  (locals '())
  (letrecs '())				; (variable procedure), reversed
  (sites '())				; (site label variable)
  (count 0)
  (labels 0))

(defun emit (statement) (push statement (m-statements *m*)))

(defun new-local ()
  (let ((v (fresh))) (push v (m-locals *m*)) v))

(defun new-label-named (name)
  (intern name "QUASISCHEME-PSYNTAX"))

(defun new-label ()
  (intern (format nil "%L~D" (incf (m-labels *m*))) "QUASISCHEME-PSYNTAX"))

(defun finish (x k)
  (cond ((eq k :return) (emit `(%return ,(keep-frame x))))
	((eq k :drop) (unless (atomic-p x) (emit x)))
	(t (emit `(,(sym "set!") ,(cdr k) ,x)))))

(defun value-of (e)
  "A simple expression for E's value, emitting what computes it."
  (if (simple-p e)
      (simple e)
      (let ((v (new-local)))
	(flat e (cons :set v))
	v)))

(defun flat (e k)
  "Emit statements that compute E and, as K says, return its value
(:RETURN), drop it (:DROP), or assign it to a variable ((:SET . v))."
  (if (simple-p e)
      (finish (simple e) k)
      (let ((head (car e)))
	(cond ((keyword-p head "IF") (flat-if e k))
	      ((keyword-p head "BEGIN")
	       (loop for (x . more) on (cdr e) do (flat x (if more :drop k))))
	      ((keyword-p head "SET!")
	       (finish `(,head ,(cadr e) ,(value-of (caddr e))) k))
	      ((and (keyword-p head "LETREC") (every (lambda (b) (lambda-form-p (cadr b))) (cadr e)))
	       ;; procedures: bound around the machine's statements, where
	       ;; everything they can refer to is in scope (the locals are
	       ;; hoisted), so that the translator makes them LABELS
	       ;; functions rather than assigned locals
	       (dolist (b (cadr e))
		 (dolist (binding (letrec-bindings (car b) (transform-bound-lambda (car b) (cadr b))))
		   (push binding (m-letrecs *m*))))
	       (flat (caddr e) k))
	      ((keyword-p head "LETREC")
	       (dolist (b (cadr e))
		 (push (car b) (m-locals *m*))
		 (flat `(,(sym "set!") ,(car b) ,(cadr b)) :drop))
	       (flat (caddr e) k))
	      ((let-form-p e)
	       (loop for v in (cadr head) for a in (cdr e)
		     do (push v (m-locals *m*))
			(flat a (cons :set v)))
	       (flat (caddr head) k))
	      (t (flat-call e k))))))

(defun flat-if (e k)
  (let ((c (value-of (cadr e)))
	(else (new-label)))
    (emit `(,(sym "if") ,c (,(sym "quote") ,qs:false) (%go ',else)))
    (if (eq k :return)
	(progn (flat (caddr e) :return)
	       (emit `',else)
	       (flat (cadddr e) :return))
	(let ((end (new-label)))
	  (flat (caddr e) k)
	  (emit `(%go ',end))
	  (emit `',else)
	  (flat (cadddr e) k)
	  (emit `',end)))))

(defparameter *spread-arguments* 16
  "A call with more operands than this that may capture is made through
a list of its arguments (SPREAD-CALL).")

(defun spread-call (e)
  "Call E, of many operands that may capture, as (apply f list): each
operand's value consed onto the list of those before it, one let each.
Made directly, every operand evaluated would be live across each later
one's site, a frame of k values at the kth, quadratic in all (a list of
2,000 entries, each calling, in Typed Racket's base-env: code past
arm64's branch reach, and 5 GB to compile).  A list, not a vector
filled in: a continuation re-entered at an operand shares what came
before, not what comes after."
  (let* ((op (fresh)) (acc (fresh))
	 (body `(,(sym "apply") ,op (,(sym "reverse") ,acc))))
    (loop for x in (reverse (cdr e))
	  for prev = (fresh)
	  do (setq body `((,(sym "lambda") (,acc) ,body) (,(sym "cons") ,x ,prev))
		   acc prev))
    `((,(sym "lambda") (,op) ((,(sym "lambda") (,acc) ,body) (,(sym "quote") ())))
      ,(car e))))

(defun in-line-primitive-p (operator)
  "Whether OPERATOR is a primitive, other than those of
*FULL-REPLACEMENTS*, which are procedures."
  (let ((name (primitive-name operator)))
    (and name
	 (not (assoc name *full-replacements* :test #'string=))
	 (not (rassoc name *full-replacements* :test #'string=)))))

(defun flat-call (e k)
  (when (> (count-if-not #'simple-p (cdr e)) *spread-arguments*)
    (return-from flat-call (flat (spread-call e) k)))
  (let ((xs (cond ((plain-primitive-call-p e)
		   ;; the primitive itself, not its frame-aware version
		   (cons (car e) (cdr (operands e))))
		  ((escape-call/cc-p e) (escape-call/cc-form (escape-call/cc-p e) (cdr (operands e))))
		  (t (wrap-barrier (operands e (in-line-primitive-p (car e))))))))
    (cond ((not (capturing-call-p e))
	   (finish xs k))
	  ((and (eq k :return) (m-self *m*) (eq (car xs) (m-self *m*))
		(= (length (cdr xs)) (length (m-params *m*))))
	   ;; a tail call to itself: assign the parameters and start over
	   (let ((temps (mapcar (lambda (a)
				  (let ((v (new-local)))
				    (emit `(,(sym "set!") ,v ,a))
				    v))
				(cdr xs))))
	     (loop for p in (m-params *m*) for v in temps
		   do (emit `(,(sym "set!") ,p ,v)))
	     (emit `(%go ',(new-label-named "%ENTRY")))))
	  ((eq k :return) (emit `(%return ,(keep-frame xs))))
	  (t (let ((site (incf (m-count *m*)))
		   (label (new-label))
		   (var (and (consp k) (cdr k)))
		   (xs (if (and (tail-calls-counted-p) (not (lambda-form-p (car xs)))
				(or (consp (car xs)) (scheme-symbol-p (car xs))))
			   (counted-tail-call xs)
			   xs)))
	       (emit (if var
			 `(,(sym "set!") ,var (%site ,site ,xs))
			 `(%site ,site ,xs)))
	       (emit `',label)
	       (push (list site label var) (m-sites *m*)))))))

(defun operands (es &optional in-line)
  "Simple expressions for ES, left to right.  One that isn't atomic is
bound to a variable first if one after it may capture, to keep order.
IN-LINE: their call's operator is a primitive that may be compiled with
its lambdas in line, which stay lambdas (elsewhere, OVER-COPIES)."
  (let ((out '()))
    (loop for (e . more) on es
	  do (if (simple-p e)
		 (push (if (and in-line (lambda-form-p e))
			   (let ((l (simple-lambda e)))
			     (push l *in-line-lambdas*)
			     l)
			   (simple e))
		       out)
		 (progn
		   (setq out (mapcar (lambda (x)
				       (if (atomic-p x)
					   x
					   (let ((v (new-local)))
					     (emit `(,(sym "set!") ,v ,x))
					     v)))
				     (reverse out)))
		   (setq out (reverse out))
		   (push (value-of e) out))))
    (reverse out)))

(defun variables-in (e table)
  "The variables of TABLE that E refers to (or assigns)."
  (let ((found '()))
    (labels ((walk (x)
	       (cond ((symbolp x) (when (gethash x table) (pushnew x found)))
		     ((atom x))
		     ((quote-form-p x))
		     (t (loop for y on x
			      do (walk (car y))
				 (unless (listp (cdr y)) (walk (cdr y))))))))
      (walk e))
    found))

(defparameter *captured-parameters* 8
  "The most variables a machine takes as parameters rather than close over.")

(defun captured-parameters (statements variables)
  "The variables outside machine *M*, of STATEMENTS and VARIABLES (a
table), that it would close over, if with them as parameters it's closed;
second, STATEMENTS with fresh variables for them, the third value."
  (flet ((none () (return-from captured-parameters (values '() statements '()))))
    (unless *data-variables* (none))
    (let* ((letrecs (m-letrecs *m*))
	   (all (cons (coerce statements 'list) (mapcar #'cadr letrecs)))
	   (own (mapcar #'car letrecs))
	   (free (remove-if (lambda (v) (gethash v variables)) (free-lexicals all *data-variables*))))
      (when (or (null free) (> (length free) *captured-parameters*)
		(some (lambda (v) (and (not (member v own :test #'eq)) (eq (gethash v *procedure-variables*) :open)
				       (not (gethash v variables))))
		      (free-lexicals all *procedure-variables*))
		;; assigned when a frame is resumed, they'd be in cells
		(intersection free (free-lexicals (append (mapcar #'cadr letrecs) *in-line-lambdas*) *data-variables*)
			      :test #'eq))
	(none))
      (let ((names (make-hash-table :test 'eq)) (parameters '()))
	(dolist (v free)
	  (let ((p (fresh-from v)))
	    (setf (gethash v names) p)
	    (push p parameters)))
	(values free
		(map 'vector (lambda (s) (rename-variables s names)) statements)
		(reverse parameters))))))

(defun live-at-sites (statements captured params locals letrecs)
  "For each site of STATEMENTS in order, (index site-form . live), LIVE
the parameters, CAPTURED and PARAMS, and LOCALS its frame holds."
  (let ((vars (make-hash-table :test 'eq))
	(first-def (make-hash-table :test 'eq))
	(last-use (make-hash-table :test 'eq))
	(sites '()))
    (dolist (v (append captured params)) (setf (gethash v vars) t (gethash v first-def) -1))
    (dolist (v locals) (setf (gethash v vars) t))
    ;; Liveness: control only jumps forward, so a variable is live at a
    ;; site if it was assigned before it and is referred to after it.
    ;; (A tail call to itself jumps to the start, but assigns PARAMS;
    ;; CAPTURED keep their values, so may be needed after any site.)
    (loop for s across statements for i from 0
	  do (let ((assigned (and (consp s) (keyword-p (car s) "SET!") (cadr s))))
	       (when (and assigned (gethash assigned vars) (not (gethash assigned first-def)))
		 (setf (gethash assigned first-def) i))
	       (dolist (v (variables-in (if assigned (caddr s) s) vars))
		 (setf (gethash v last-use) i))))
    ;; The procedures bound around the statements may be called after
    ;; any site: what they refer to is live to the end.
    (dolist (v (variables-in (mapcar #'cadr letrecs) vars))
      (setf (gethash v last-use) (length statements)))
    (when (find `(%go ',(new-label-named "%ENTRY")) statements :test #'equal)
      (dolist (v captured)
	(when (gethash v last-use) (setf (gethash v last-use) (length statements)))))
    (loop for s across statements for i from 0
	  do (let ((site-form (cond ((and (consp s) (eq (car s) '%site)) s)
				    ((and (consp s) (keyword-p (car s) "SET!")
					  (consp (caddr s)) (eq (car (caddr s)) '%site))
				     (caddr s)))))
	       (when site-form
		 (let ((var (third (assoc (second site-form) (m-sites *m*)))))
		   (push (list* i site-form
				(loop for v being the hash-keys of vars
				      when (and (not (eq v var))
						(let ((d (gethash v first-def)) (u (gethash v last-use)))
						  (and d u (< d i) (> u i))))
					collect v))
			 sites)))))
    (nreverse sites)))

(defparameter *stack-site-variables* 14
  "The most variables a stack site's frame holds: SB-VM::+QS-SITE-MARK-ARITY+
less the machine and its cache.")

(defun build-machine (formals body &optional self name)
  "The machine for a procedure with FORMALS and BODY.  SELF: its
variable, if its tail calls to itself can be jumps back to its start
(its parameters are a proper list, and its body makes no closures,
which would capture bindings the jump reuses).  NAME: the procedure's
name, which its machine's is made with, for backtraces."
  (let* ((params (formal-variables formals))
	 (*m* (make-machine :self self :params params))
	 (*in-line-lambdas* '()))
    (flat body :return)
    (let* ((statements (coerce (reverse (m-statements *m*)) 'vector))
	   (locals (remove-duplicates (set-difference (m-locals *m*) params)))
	   (vars (make-hash-table :test 'eq))
	   (captured '()) (parameters params) (sites '()))
      (dolist (v params) (setf (gethash v vars) t))
      (dolist (v locals) (setf (gethash v vars) t))
      (multiple-value-bind (outer renamed fresh) (captured-parameters statements vars)
	(when outer
	  (setq sites (live-at-sites renamed fresh params locals (m-letrecs *m*)))
	  ;; unless some site's frame would then be too big for a stack site's
	  (when (every (lambda (site) (<= (length (cddr site)) *stack-site-variables*)) sites)
	    (setq captured outer statements renamed parameters (append fresh params))))
	(unless captured
	  (setq sites (live-at-sites statements '() params locals (m-letrecs *m*)))))
      (let ((m (fresh-machine-name name (not (listp (cdr (last (if (listp formals) formals (list nil formals))))))
				   (length captured)))
	    (entry (fresh)) (resumption (fresh))
	    (n (length parameters))
	    (dispatch '()) (resumes '()))
	(loop for (nil site-form . live) in sites
	      do (let* ((site (second site-form))
			(info (assoc site (m-sites *m*)))
			(var (third info)))
		   (setf (second site-form)
			 `(vector ,m (,(sym "quote") ()) ,site ,n ,@live))
		   ;; Resuming the site: restore its live variables, set
		   ;; its variable to the value returned, and go on after it.
		   (let ((resume (new-label)))
		     (push (cons site resume) dispatch)
		     (setq resumes
			   (append resumes
				   `(',resume
				     (%resume ,resumption ,(length live)
					      ,@(loop for v in live for j from 1
						      collect `(,(sym "set!") ,v (%resumed ,j)))
					      ,@(when var `((,(sym "set!") ,var (%resumed 0)))))
				     (%go ',(second info))))))))
	`(,(sym "letrec")
	  ((,m (,(sym "lambda") (,entry ,resumption ,@parameters)
		((,(sym "lambda") ,locals
		  ,(let ((body `(%machine ,entry (,(sym "quote") ,dispatch)
					   (%ignorable ,resumption)
					   ,@(when (or resumes self) `((%go ',(new-label-named "%ENTRY"))))
					   ,@resumes
					   ,@(when (or resumes self) `(',(new-label-named "%ENTRY")))
					   ,@(coerce statements 'list))))
		     (if (m-letrecs *m*)
			 `(,(sym "letrec") ,(reverse (m-letrecs *m*)) ,body)
			 body)))
		 ,@(mapcar (lambda (v) (declare (ignore v)) `(,(sym "quote") ,qs:false)) locals)))))
	  (,(sym "lambda") ,formals
	   (,m 0 (,(sym "quote") ,qs:false) ,@captured ,@params)))))))

;;; ------------------------------------------------------------------
;;; Keeping machines small
;;;
;;; A procedure's machine is one Lisp function, its locals hoisted to its
;;; top; SBCL's analyses are superlinear in the size of a function, so a
;;; body of thousands of calls (a test suite's) won't compile.  A long
;;; sequence is cut into chunks, each called as ((lambda () ...)) and so
;;; a machine of its own.  The chunks start at the first element that may
;;; capture: the definitions before it stay where letrec* left them.

(defparameter *chunk-sites* 20
  "About how many calls that may capture a chunk of a sequence holds.")

(defvar *chunk-markers*)
(setf (documentation '*chunk-markers* 'variable)
      "The rest parameters of the chunks CHUNK-SEQUENCES made, in the form
CC-TRANSFORM is transforming.")

(defvar *lift-chunks* t
  "True to compile each chunk on its own: closure-converted, its free
variables passed as arguments (assigned ones boxed), and wrapped in
%LIFTED.  Without that, a procedure of thousands of calls (a test suite)
is one SBCL component, and SBCL's compile time grows with the square of
a component's size; nor can a component have more than 2047 entry
points.")

(defun chunk-call-p (e)
  (and (consp e) (null (cdr e)) (lambda-form-p (car e))
       (symbolp (cadr (car e))) (gethash (cadr (car e)) *chunk-markers*)))

(defun lexical-variables (form)
  "The variables FORM binds (lambda parameters and letrec variables)."
  (let ((table (make-hash-table :test 'eq)))
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e)
		      (dolist (v (formal-variables (cadr e))) (setf (gethash v table) t))
		      (walk (caddr e)))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e)) (setf (gethash (car b) table) t) (walk (cadr b)))
		      (walk (caddr e)))
		     (t (loop for x on e do (walk (car x)))))))
      (walk form))
    table))

(defun free-lexicals (e lexicals)
  "The variables of LEXICALS free in E, in a fixed order.  The bound
ones are counted in a table: a body of thousands of definitions binds
thousands at once."
  (let ((found '()) (seen (make-hash-table :test 'eq)) (bound (make-hash-table :test 'eq)))
    (labels ((note (e)
	       (when (and (gethash e lexicals) (zerop (gethash e bound 0)) (not (gethash e seen)))
		 (setf (gethash e seen) t)
		 (push e found)))
	     (within (vars body)
	       (dolist (v vars) (incf (gethash v bound 0)))
	       (funcall body)
	       (dolist (v vars) (decf (gethash v bound))))
	     (walk (e)
	       (cond ((symbolp e) (note e))
		     ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e)
		      (within (formal-variables (cadr e)) (lambda () (walk (caddr e)))))
		     ((keyword-p (car e) "LETREC")
		      (within (mapcar #'car (cadr e))
			      (lambda ()
				(dolist (b (cadr e)) (walk (cadr b)))
				(walk (caddr e)))))
		     (t (loop for x on e
			      do (walk (car x))
				 (unless (listp (cdr x)) (walk (cdr x))))))))
      (walk e))
    (reverse found)))

(defun lift-chunks (e lexicals)
  "E with each chunk call made a call to a closed procedure, compiled on
its own, of the chunk's free variables."
  (labels ((lift (e)
	     (cond ((atom e) e)
		   ((quote-form-p e) e)
		   ((chunk-call-p e)
		    (let ((fvs (free-lexicals e lexicals)))
		      `((%lifted (,(sym "lambda") ,fvs ,(lift (caddr (car e))))) ,@fvs)))
		   (t (map-tree e))))
	   (map-tree (x)
	     (cond ((consp x) (cons (lift (car x)) (map-tree (cdr x))))
		   (t x))))
    (lift e)))

(defun count-sites (e)
  "Calls in E (outside nested lambdas) that may capture."
  (cond ((atomic-p e) 0)
	((keyword-p (car e) "SET!") (count-sites (caddr e)))
	((keyword-p (car e) "LETREC")
	 (+ (loop for b in (cadr e) sum (count-sites (cadr b))) (count-sites (caddr e))))
	((or (keyword-p (car e) "IF") (keyword-p (car e) "BEGIN"))
	 (loop for x in (cdr e) sum (count-sites x)))
	((lambda-form-p (car e))
	 (+ (count-sites (caddr (car e))) (loop for x in (cdr e) sum (count-sites x))))
	(t (+ (if (capturing-call-p e) 1 0) (loop for x in (cdr e) sum (count-sites x))))))

(defparameter *lambdas-per-site* 5
  "How many lambdas count as one call that may capture, for how big a
chunk is.")

(defun count-lambdas (e)
  (let ((n 0))
    (labels ((walk (e)
	       (unless (quote-form-p e)
		 (when (lambda-form-p e) (incf n))
		 (loop while (consp e) do (walk (pop e))))))
      (walk e))
    n))

(defun chunk-weight (e)
  "How much of a chunk E takes: its calls that may capture, or what the
lambdas in it are worth.  (SBCL compiles no component of more than 2047
entry points, and a lambda here can become five.)"
  (max (count-sites e) (floor (count-lambdas e) *lambdas-per-site*)))

(defun chunk-sequences (e)
  (cond ((atomic-p e)
	 (if (lambda-form-p e)
	     `(,(car e) ,(cadr e) ,(chunk-sequences (caddr e)))
	     e))
	((keyword-p (car e) "BEGIN")
	 (let* ((elements (mapcar #'chunk-sequences (cdr e)))
		(counts (mapcar #'chunk-weight elements)))
	   (if (<= (reduce #'+ counts) (* 2 *chunk-sites*))
	       `(,(car e) ,@elements)
	       (let ((prefix '()) (chunks '()) (chunk '()) (n 0))
		 (loop while (and elements (zerop (count-sites (car elements))))
		       do (push (pop elements) prefix) (pop counts))
		 (loop for x in elements for c in counts
		       do (when (and chunk (> (+ n c) *chunk-sites*))
			    (push (reverse chunk) chunks)
			    (setq chunk '() n 0))
			  (push x chunk) (incf n c))
		 (when chunk (push (reverse chunk) chunks))
		 `(,(car e) ,@(reverse prefix)
		   ;; (lambda args ...), not (lambda () ...), which FLAT
		   ;; would take for a let and put back in place
		   ,@(mapcar (lambda (c)
			       (let ((marker (fresh)))
					 (setf (gethash marker *chunk-markers*) t)
					 `((,(sym "lambda") ,marker (,(sym "begin") ,@c)))))
			     (reverse chunks)))))))
	((quote-form-p e) e)
	((keyword-p (car e) "LETREC")
	 `(,(car e) ,(mapcar (lambda (b) (list (car b) (chunk-sequences (cadr b)))) (cadr e))
	   ,@(mapcar #'chunk-sequences (cddr e))))
	((keyword-p (car e) "CASE-LAMBDA")
	 `(,(car e) ,@(mapcar (lambda (c) (cons (car c) (mapcar #'chunk-sequences (cdr c)))) (cdr e))))
	((core-keyword-form-p e) (mapcar #'chunk-sequences e))
	(t (let ((e (mapcar #'chunk-sequences e)))
	     (if (and (not (lambda-form-p (car e)))
		      ;; (a few operands can't be many: no walk of each call's)
		      (> (length e) 8)
		      (or (> (loop for x in (cdr e) sum (count-sites x)) (* 2 *chunk-sites*))
			  (> (tree-size (cdr e)) (* 2 *chunk-size*))))
		 (chunked-call e)
		 e)))))

(defun core-keyword-form-p (e)
  (and (symbolp (car e))
       (some (lambda (k) (keyword-p (car e) k))
	     '("QUOTE" "IF" "BEGIN" "SET!" "DEFINE" "LETREC" "LETREC*" "LAMBDA" "PRIMITIVE" "CASE-LAMBDA"))))

(defparameter *chunk-size* 10000
  "About how big (in conses) a chunk of a call's operands is.")

(defun chunked-call (e)
  "Call E, whose operands are big or make many calls that may capture, as
(apply f (append chunk ...)): each chunk a list of operands of about
*CHUNK-SITES* such calls or *CHUNK-SIZE* conses, compiled on its own as
a sequence's chunk is.  Compiled with E, they could be past what SBCL
compiles: Typed Racket's base-env is a list of 2,000 entries, each with
a procedure, of 350,000 conses, code past arm64's branch reach."
  (let ((chunks '()) (chunk '()) (n 0) (size 0))
    (dolist (x (cdr e))
      (let ((c (count-sites x)) (z (tree-size x)))
	(when (and chunk (or (> (+ n c) *chunk-sites*) (> (+ size z) *chunk-size*)))
	  (push (reverse chunk) chunks)
	  (setq chunk '() n 0 size 0))
	(push x chunk)
	(incf n c)
	(incf size z)))
    (when chunk (push (reverse chunk) chunks))
    `(,(sym "apply") ,(car e)
      (,(sym "append")
       ,@(mapcar (lambda (c)
		   (let ((marker (fresh)))
		     (setf (gethash marker *chunk-markers*) t)
		     `((,(sym "lambda") ,marker (,(sym "begin") (,(sym "list") ,@c))))))
		 (reverse chunks))))))

(defun prepare (form)
  "FORM, chunked, its assigned variables boxed, and its chunks lifted."
  (let ((form (box-assigned (chunk-sequences form))))
    (if *lift-chunks*
	(lift-chunks form (lexical-variables form))
	form)))

(defvar *direct-call-hook* nil
  "NIL, or a function of a combination, once the procedures that can't
capture are known: a primitive's call that does the same, or NIL (Guile
mode's map of a procedure that can't).")

(defun direct-calls (form)
  "FORM with the calls *DIRECT-CALL-HOOK* has others for made those."
  (labels ((walk (e)
	     (cond ((or (atom e) (quote-form-p e)) e)
		   ((lambda-form-p e) (list* (car e) (cadr e) (walk-list (cddr e))))
		   ((keyword-p (car e) "LETREC")
		    (list* (car e) (mapcar (lambda (b) (list (car b) (walk (cadr b)))) (cadr e)) (walk-list (cddr e))))
		   (t (let ((e (walk-list e)))
			(or (and (consp (car e)) (listp (cdr e)) (funcall *direct-call-hook* e)) e)))))
	   (walk-list (l)
	     (if (consp l)
		 (let ((a (walk (car l))) (d (walk-list (cdr l))))
		   (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
		 l)))
    (if *direct-call-hook* (walk form) form)))

(defun cc-transform (form)
  "Top-level FORM for full continuations."
  (let* ((*chunk-markers* (make-hash-table :test 'eq))
	 (*known-calls* (make-hash-table :test 'eq))
	 (*safe-procedures* nil)
	 (*known-procedures* nil)
	 (*tail-cycles* '())
	 (*downward-parameters* nil)
	 (*downward-parameter-uses* nil)
	 (*top-level-downward* '())
	 (*assumed-safe-variables* (make-hash-table :test 'eq))
	 (form (return-continuations form))
	 (original form)
	 (form (clone-parametric-procedures (guard-top-level-self-calls (guard-self-calls form)))))
    (setq *safe-procedures* (find-safe-procedures form))
    (when (tail-calls-counted-p)
      (setq form (self-call-loops form) *safe-procedures* nil *known-procedures* nil
	    *safe-procedures* (find-safe-procedures form)))
    (when *frameless-stack-checks*
      (multiple-value-bind (new changed) (add-unchecked-recursions form)
	(when changed
	  (clrhash *known-calls*)
	  (setq form new *safe-procedures* nil *known-procedures* nil
		*safe-procedures* (find-safe-procedures form)))))
    (multiple-value-setq (*downward-parameters* *downward-parameter-uses*) (find-downward-parameters))
    ;; the original's definitions: GUARD-SELF-CALLS made some others
    (setq *top-level-downward* (let ((*known-procedures* nil) (*downward-parameters* nil))
				 (find-top-level-downward original)))
    (setq form (direct-calls (note-downward-definitions form)))
    (find-safe-locations form)
    (when (tail-calls-counted-p) (setq form (count-tail-calls form)))
    (cc-transform-1 (note-safe-definitions (mark-safe-lambdas form)))))


(defparameter *grown-form-limit* 50000
  "A top-level form this big once transformed, in conses, and three times
what it was, is transformed again with its definitions hoisted
(TRANSFORM-TOP-LEVEL).")

;;; Which machines can be compiled without the entries for their sites
;;; (%LAZILY): those closed, or closed over variables that keep the value
;;; they have when one is resumed.  A variable assigned only among the
;;; statements of the machine that binds it does (it's bound once, by the
;;; statement that computes it, or is boxed: BOX-ASSIGNED).  A procedure
;;; bound around the machine is passed to the copy as a closure.

(defun lazify-machines (form)
  "Transformed FORM with the body of each machine that can be resumed in a
copy of its own a %LAZILY."
  (let ((scope (make-hash-table :test 'eq))	; variable -> the procedure that binds it
	(assigned (make-hash-table :test 'eq))) ; those assigned in another procedure
    (labels ((note (e owner)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e)
		      (dolist (v (formal-variables (cadr e))) (setf (gethash v scope) e))
		      (note (caddr e) e))
		     ((lambda-form-p (car e))
		      (dolist (v (formal-variables (cadr (car e)))) (setf (gethash v scope) owner))
		      (note (caddr (car e)) owner)
		      (dolist (x (cdr e)) (note x owner)))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e))
			(setf (gethash (car b) scope) :procedure)
			(note (cadr b) owner))
		      (note (caddr e) owner))
		     (t (when (and (keyword-p (car e) "SET!") (symbolp (cadr e))
				   (not (eq (gethash (cadr e) scope) owner)))
			  (setf (gethash (cadr e) assigned) t))
			(loop for x on e do (note (car x) owner) while (consp (cdr x))))))
	     (free (e bound)
	       ;; the variables of SCOPE free in E, but BOUND's.  By scope:
	       ;; copied code may bind a variable that's free elsewhere in E
	       (let ((depth (make-hash-table :test 'eq)) (found (make-hash-table :test 'eq)) (out '()))
		 (labels ((in (vs thunk)
			    (dolist (v vs) (incf (gethash v depth 0)))
			    (funcall thunk)
			    (dolist (v vs) (decf (gethash v depth))))
			  (walk (x)
			    (cond ((null x))
				  ((symbolp x)
				   (when (and (gethash x scope) (zerop (gethash x depth 0))
					      (not (gethash x found)))
				     (setf (gethash x found) t)
				     (push x out)))
				  ((atom x))
				  ((quote-form-p x))
				  ((lambda-form-p x)
				   (in (formal-variables (cadr x)) (lambda () (mapc #'walk (cddr x)))))
				  ((keyword-p (car x) "LETREC")
				   (in (mapcar #'car (cadr x))
				     (lambda ()
				       (dolist (b (cadr x)) (walk (cadr b)))
				       (mapc #'walk (cddr x)))))
				  (t (loop for y on x
					   do (walk (car y))
					      (unless (listp (cdr y)) (walk (cdr y))))))))
		   (in bound (lambda () (walk e))))
		 out))
	     (machine (name l)
	       ;; L, machine NAME's lambda, rewritten inside already
	       (destructuring-bind (entry resumption &rest parameters) (cadr l)
		 (let ((free (free (caddr l) (cons name (cadr l)))))
		   (if (or (not (has-resumptions-p (caddr l)))
			   (some (lambda (v) (gethash v assigned)) free))
		       l
		       `(,(car l) ,(cadr l)
			 (%lazily ,entry ,resumption (,(sym "quote") (,name ,@parameters)) ,@free ,(caddr l)))))))
	     (has-resumptions-p (body)
	       ;; BODY: a let of the locals around a letrec, or not, around a %machine
	       (loop (cond ((atom body) (return nil))
			   ((eq (car body) '%machine) (return (second (third body))))
			   ((lambda-form-p (car body)) (setq body (caddr (car body))))
			   ((keyword-p (car body) "LETREC") (setq body (caddr body)))
			   (t (return nil)))))
	     (rewrite (e)
	       (cond ((atom e) e)
		     ((quote-form-p e) e)
		     ((keyword-p (car e) "LETREC")
		      `(,(car e)
			,(mapcar (lambda (b)
				   (let ((value (rewrite (cadr b))))
				     (list (car b)
					   (if (and (machine-name-p (car b)) (lambda-form-p value))
					       (machine (car b) value)
					       value))))
				 (cadr e))
			,(rewrite (caddr e))))
		     (t (let ((a (rewrite (car e))) (d (if (consp (cdr e)) (rewrite-list (cdr e)) (cdr e))))
			  (if (and (eq a (car e)) (eq d (cdr e))) e (cons a d))))))
	     (rewrite-list (l)
	       (let ((a (rewrite (car l))) (d (if (consp (cdr l)) (rewrite-list (cdr l)) (cdr l))))
		 (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))))
      (note form :top-level)
      (rewrite form))))

(defun transform-top-level (form)
  "Top-level FORM transformed (TRANSFORM-TOP-LEVEL-1), its machines'
entries for their sites left for later (LAZIFY-MACHINES)."
  (let ((transformed (transform-top-level-1 form)))
    (if (lazy-resumption-p) (lazify-machines transformed) transformed)))

(defun transform-top-level-1 (form)
  "Top-level FORM opened (OPEN-TOP-LEVEL) and transformed for full
continuations.  A body of definitions and expressions kept one form has
all its variables saved at each call that may capture, so what it makes
grows as their product: SRFI 226's, 24,000 conses, made one function of
128,000, half a gigabyte to compile.  Such a body is run once: its
definitions are hoisted, as a bigger one's are, and it's many forms."
  (let* ((closed (shiftf *closed-program* nil))
	 ;; emptying the stack for a tail call is a capture
	 (closed (and closed (not (tail-calls-counted-p))))
	 (*no-captures* (and closed (never-captures-p form)))
	 (opened (open-top-level form))
	 ;; an escape that only returned is gone now
	 (*no-captures* (or *no-captures* (and closed (never-captures-p (return-continuations opened)))))
	 (transformed (cc-transform opened))
	 (size (tree-size transformed)))
    (if (and (> size *grown-form-limit*) (> size (* 3 (tree-size opened)))
	     (<= (tree-size form) *letrec-definitions-limit*))
	(cc-transform (let ((*letrec-definitions-limit* (floor (tree-size form) 2)))
			(open-top-level form)))
	transformed)))

(defun defined-lambda (value)
  "The lambda VALUE is, possibly under (%guile-with-meta lambda props)."
  (cond ((lambda-form-p value) value)
	((and (consp value) (scheme-symbol-p (car value))
	      (equal (qs:scheme-symbol-name (car value)) "%guile-with-meta")
	      (consp (cdr value)) (lambda-form-p (cadr value)))
	 (cadr value))))

(defun note-safe-definitions (form)
  "FORM with each top-level definition (by *DEFINITION-OPERATORS*) of a
lambda that can't capture wrapped in %note-safe, which records the
procedure in *SAFE-FUNCTIONS*; and so a definition as the value of a
variable the form binds to one (Guile mode's units: src/guile/units.lisp)."
  (if (null *definition-operators*)
      form
      (labels ((safe-variable-p (x)
		 (cond ((symbolp x) (and *safe-procedures* (gethash x *safe-procedures*)))
		       ((and (consp x) (scheme-symbol-p (car x))
			     (equal (qs:scheme-symbol-name (car x)) "%guile-with-meta"))
			(safe-variable-p (cadr x)))))
	       (walk-list (l) (if (consp l) (cons (walk (car l)) (walk-list (cdr l))) l))
	       (walk (e)
		 (cond ((atom e) e)
		       ((quote-form-p e) e)
		       ((lambda-form-p e) e)	; a definition inside isn't top-level
		       ((and (scheme-symbol-p (car e))
			     (member (qs:scheme-symbol-name (car e)) *definition-operators* :test #'string=)
			     (= (length e) 4))
			(let ((l (defined-lambda (fourth e))))
			  (if (if l (not (may-capture-p (caddr l))) (safe-variable-p (fourth e)))
			      (list (first e) (second e) (third e) (list (sym "%note-safe") (fourth e)))
			      e)))
		       ((or (keyword-p (car e) "BEGIN") (keyword-p (car e) "IF"))
			(cons (car e) (mapcar #'walk (cdr e))))
		       ;; what a unit's body is made
		       ((let-form-p e)
			(cons (list* (car (car e)) (cadr (car e)) (mapcar #'walk (cddr (car e)))) (walk-list (cdr e))))
		       ((keyword-p (car e) "LETREC")
			(list* (car e) (cadr e) (mapcar #'walk (cddr e))))
		       ((keyword-p (car e) "SET!") (list* (car e) (cadr e) (mapcar #'walk (cddr e))))
		       (t e))))
	(walk form))))

;;; A top-level procedure's calls of itself.  Where top-level variables
;;; can be defined again (Guile's), (define (fib n) ... (fib (- n 1)) ...)
;;; calls whatever the variable holds when the call is made, so each such
;;; call is a site, with a frame, though nothing but the variable stands
;;; between fib and a known procedure.  The definition is made three:
;;;
;;;    (letrec ((F (lambda (n) ... <guarded (fib (- n 1))> ...))
;;;             (M (lambda (n) ... (fib (- n 1)) ...))  ; as written
;;;             (W (lambda (n) (if (eq? <fib's variable> W) (F n) (M n)))))
;;;      W)
;;;
;;; with each call of fib in F made
;;;
;;;    ((lambda (g a) (if (eq? g W) (F a) (%self-call-barrier g a)))
;;;     <fib's variable> (- n 1))
;;;
;;; W, the procedure defined, runs F while the variable holds W, and M,
;;; the procedure as it would be without this, once it doesn't (an old
;;; reference called after a redefinition, a wrapper calling what it
;;; wraps): then every call of the variable is a site, as before.  F calls
;;; itself, a known procedure, while the variable still holds W, which is
;;; then exactly what the call would have called.  This is done only when
;;; F can't capture (it calls nothing else that can) and doesn't assign
;;; the variable, so F's calls of itself need no frames.  The variable
;;; can change during a call of F then only by something F's extent runs
;;; that assigns it without capturing (a primitive like module-define!
;;; or eval, a procedure F calls, another thread); a call of
;;; the new value then is made in a barrier frame, so a continuation
;;; captured in it, re-entered once its extent is over, is an error
;;; rather than a re-entry that skips F's frameless calls.  No program
;;; that doesn't do that sees a difference.
;;;
;;; An F whose body calls nothing but itself and inert primitives
;;; (*INERT-PRIMITIVES*: no procedure of the program's, and no variable
;;; assigned) can't change the variable in its own extent, and calls
;;; itself as (F a), unguarded: W's test, at the call from outside, holds
;;; for all of them.  Only another thread, an interrupt's handler, or a
;;; method a mode's primitive dispatches to (Guile's comparisons call
;;; their root procedure, which GOOPS can make generic, past the numbers)
;;; could change the variable during such a call; its calls of itself
;;; then go on with the old value until the outermost returns.

(defvar *self-reference-hook* nil
  "NIL, or a function of a form (or an operator's variable) and a top-level definition
(by one of *DEFINITION-OPERATORS*): :READS if the form reads the variable
the definition defines, :ASSIGNS if it assigns or defines it, else NIL.")

(defvar *self-test-hook* nil
  "NIL, or a function of an operator form that reads a definition's
variable and of W's name: a form true while the variable holds W, read
without the reference's checks (Guile mode's (%guile-holds-p 'site W)),
or NIL.  A guarded call made with it reads the operator only in the
barrier, after the operands, rather than before them to compare it.")

(defvar *guard-reference-hook* nil
  "NIL, or a function of an operator form: a form true while the
top-level variable the operator reads holds a procedure that can't
capture (Guile mode's (%guile-safe-ref-p 'site)), if it reads one; else
NIL.  GUARD-DEFINITION guards the calls of such variables as it guards a
procedure's calls of itself.")

(defvar *guard-calling-hook* nil
  "NIL, or a function of an operator form and an argument count: (CHECK
. NAME) if the operator reads a top-level variable holding the mode's
procedure that the host primitive NAME (one of *PROCEDURE-ARGUMENTS*)
does the work of with those arguments, CHECK a form true while it still
does (Guile mode's map: %guile-map1); else NIL.  In a guarded F, such a
call passing it safe procedures (lambdas, safe operators, the procedure
itself) is NAME's call while CHECK holds: no frame for each call of the
procedure.")

(defvar *safe-entry-hook* nil
  "NIL, or a function of an operator form *GUARD-REFERENCE-HOOK* guards
and an argument count: a form, once its guard holds, for what to call
frameless with that many arguments: the variable's
procedure's F if it is a guarded W (%note-frameless), else the
procedure.  W's tests hold then (its guards are what made it safe), and
no stack limit can be in force in a frameless extent.")

(defvar *frameless-entries* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "A guarded definition's W -> (F . its argument count) (%note-frameless).")

(defvar *parametric-check-hook* nil
  "NIL, or a function of an operator form, a list of argument positions
and an argument count: (CHECK . GETTER) if the operator reads a
top-level variable (Guile mode's (%guile-ref 'site)), CHECK a form true
while it holds a procedure that can't capture, or one recorded
parametric (*PARAMETRIC-NOTE-HOOK*) whose positions are among those and
which takes that many arguments, GETTER a form for its frameless F (or
the safe procedure itself) once CHECK is true; else NIL.")

(defvar *parametric-mask-hook* nil
  "NIL, or a function of an operator form: the positions a parametric
procedure the operator's variable holds now needs safe procedures in,
or NIL.  Only for finding a parametric procedure's own positions.")

(defvar *parametric-note-hook* nil
  "NIL, or a function of a definition's procedure W (a form), its F, F's
positions, its argument count and its guards: a form that records W as
parametric (W is M, F frameless given safe procedures in the positions)
and returns W.")

(defvar *guarded-note-hook* nil
  "With *GUARD-REFERENCE-HOOK*: a function of a guarded definition's W (a
form) and its guards, a form that records W as safe while they hold.
Such a W isn't recorded safe outright (%note-safe): it runs M, which can
capture, when one doesn't.")

(defmacro %safe-call (f &rest args)
  "A call of F, just found to be a procedure that can't capture: not a site."
  `(funcall ,f ,@args))

(defparameter *guard-lambda-arguments-limit* 100
  "The most conses of lambda arguments a guarded call (GUARD-DEFINITION's
fast and slow paths) may copy: each is in both paths, with the guarded
calls inside it, so the copies double at each level of nesting.  Without
a limit, Guile's compute-contification (499 conses of core) became
229,000 conses of Lisp, and link-objects 205,000, which SBCL couldn't
compile in 4 GB; with 400, link-objects still did.")

(defun small-lambda-arguments-p (call)
  "Whether CALL's lambda arguments are small enough to copy (*GUARD-LAMBDA-ARGUMENTS-LIMIT*)."
  (<= (loop for a in (cdr call) when (lambda-form-p a) sum (tree-size a))
      *guard-lambda-arguments-limit*))

(defparameter *self-call-size-limit* 8000
  "The biggest procedure, in conses, whose calls of itself are guarded:
it is compiled twice.  At 4,000, r7rs-benchmarks' simplex, 3,421 before its
loops have fixnum versions (src/cptypes.lisp) and 4,431 after, was left a
state machine by them, and took 23% longer in Guile mode.")

(defun self-call-barrier (f &rest args)
  "F called with ARGS in a barrier frame.  Out of line: the barrier's
frame and binding in a guarded procedure would keep its variables in
memory, rather than registers, on its fast path too."
  (declare (dynamic-extent args))
  (%barrier (:reason . "a continuation captured in a call of a top-level procedure's new value, made by its old one while it ran, can't be re-entered")
	    (apply f args)))

(defun self-call-barrier-via (reference datum &rest args)
  "SELF-CALL-BARRIER of (REFERENCE DATUM)'s value: the operator's read
out of line too."
  (declare (dynamic-extent args))
  (apply #'self-call-barrier (funcall reference datum) args))

(defmacro %self-call-barrier (f &rest args)
  ;; F a global's call with a quoted argument, (%guile-ref 'site): read
  ;; in the barrier's call, for the fewest calls in the procedure
  (if (and (consp f) (symbolp (car f)) (not (special-operator-p (car f)))
	   (not (macro-function (car f)))
	   (consp (cdr f)) (null (cddr f)) (consp (cadr f)) (eq (car (cadr f)) 'quote))
      `(self-call-barrier-via #',(car f) ,(cadr f) ,@args)
      `(self-call-barrier ,f ,@args)))

(defun guard-self-calls (form)
  "FORM with the top-level definitions of procedures that call themselves
through their variable made as above, where F can't capture, and recorded
as safe (%note-safe) as NOTE-SAFE-DEFINITIONS records a lambda."
  (if (or (null *self-reference-hook*) (null *definition-operators*))
      form
      (let ((guarded '()))		; (definition . F) of each rewritten
	(labels ((walk (e only)
		   (cond ((atom e) e)
			 ((quote-form-p e) e)
			 ((lambda-form-p e) e)
			 ((and (scheme-symbol-p (car e))
			       (member (qs:scheme-symbol-name (car e)) *definition-operators* :test #'string=)
			       (= (length e) 4))
			  (or (and (or (eq only :all) (member e only :test #'eq))
				   (guard-definition e (lambda (f) (push (cons e f) guarded))))
			      e))
			 ((or (keyword-p (car e) "BEGIN") (keyword-p (car e) "IF"))
			  (cons (car e) (mapcar (lambda (x) (walk x only)) (cdr e))))
			 (t e))))
	  (let ((new (walk form :all)))
	    (if (null guarded)
		form
		;; again, with only those whose F can't capture
		(let* ((safe (let ((*known-procedures* nil) (*tail-cycles* '())) (find-safe-procedures new)))
		       (keep (loop for (definition . f) in guarded
				   when (gethash f safe) collect definition)))
		  (cond ((null keep) form)
			((= (length keep) (length guarded)) new)
			(t (walk form keep))))))))))

(defparameter *inert-primitives*
  '("+" "-" "*" "=" "<" ">" "<=" ">=" "zero?" "positive?" "negative?" "odd?" "even?"
    "quotient" "remainder" "modulo" "max" "min" "abs" "not" "null?" "pair?" "eq?" "eqv?"
    "number?" "integer?" "rational?" "real?" "complex?" "exact?" "inexact?" "exact-integer?"
    "char?" "boolean?" "symbol?" "string?" "vector?" "procedure?" "fixnum?" "flonum?"
    "char=?" "char<?" "char>?" "char<=?" "char>=?" "char->integer" "integer->char"
    "1+" "1-" "cons" "car" "cdr" "caar" "cadr" "cdar" "cddr" "set-car!" "set-cdr!"
    "vector-ref" "vector-set!" "vector-length" "string-ref" "string-length"
    "fx+" "fx-" "fx*" "fx=?" "fx<?" "fx>?" "fx<=?" "fx>=?" "fxzero?"
    "fl+" "fl-" "fl*" "fl/" "fl=?" "fl<?" "fl>?" "fl<=?" "fl>=?"
    "%letrec-check")
  "Primitives that call no procedure of the program's, whatever their
arguments, and assign no variable (an error they raise doesn't return):
a guarded F that calls only them and itself needs no guards (see above).
A mode adds its own (REGISTER-INERT-PRIMITIVES).")

(defvar *inert-primitive-table* nil)

(defun register-inert-primitives (names)
  (setq *inert-primitives* (union names *inert-primitives* :test #'string=)
	*inert-primitive-table* nil))

(defun inert-primitive-p (x)
  (let ((name (primitive-name x)))
    (and name
	 (gethash name (or *inert-primitive-table*
			   (let ((h (make-hash-table :test 'equal)))
			     (dolist (n *inert-primitives* h) (setf (gethash n h) t))
			     (setq *inert-primitive-table* h)))))))

(defun inert-body-p (e definition arity)
  "Whether E calls nothing but DEFINITION's variable, with ARITY arguments,
and inert primitives (with lambdas applied in place: lets)."
  (labels ((inert (e)
	     (cond ((atom e) t)
		   ((quote-form-p e) t)
		   ((lambda-form-p e) nil)
		   ((or (keyword-p (car e) "IF") (keyword-p (car e) "BEGIN"))
		    (every #'inert (cdr e)))
		   ((keyword-p (car e) "SET!")
		    (and (scheme-symbol-p (cadr e)) (inert (caddr e))))
		   ((not (listp (cdr e))) nil)
		   ((lambda-form-p (car e))
		    (and (listp (cadr (car e))) (every #'inert (cddr (car e))) (every #'inert (cdr e))))
		   ((or (consp (car e)) (scheme-symbol-p (car e)))
		    (and (or (and (eq (funcall *self-reference-hook* (car e) definition) :reads)
				  (= (length (cdr e)) arity))
			     (and (scheme-symbol-p (car e)) (inert-primitive-p (car e))))
			 (every #'inert (cdr e))))
		   (t nil))))
    (inert e)))

(defun guarded-reference-p (a definition)
  "Whether A reads a top-level variable other than DEFINITION's that
*GUARD-REFERENCE-HOOK* can check holds a safe procedure: an argument a
guarded call may pass as one, (%safe-procedure a), once checked."
  (and *guard-reference-hook* (consp a)
       (not (eq (funcall *self-reference-hook* a definition) :reads))
       (funcall *guard-reference-hook* a)
       t))

(defun guarded-calling-call (e definition)
  "(CHECK . NAME), if call E is one GUARD-DEFINITION makes NAME's call
(*GUARD-CALLING-HOOK*), else NIL."
  (and *guard-calling-hook* (consp e) (consp (car e)) (listp (cdr e))
       (let ((hook (funcall *guard-calling-hook* (car e) (length (cdr e)))))
	 (and hook
	      (let ((positions (cdr (assoc (cdr hook) *procedure-arguments* :test #'string=))))
		(and positions
		     (every (lambda (i)
			      ;; a lexical variable too (a local procedure): F's
			      ;; analysis keeps F only if it's safe
			      (let ((a (nth i (cdr e))))
				(or (lambda-form-p a) (safe-operator-p a) (scheme-symbol-p a)
				    (eq (funcall *self-reference-hook* a definition) :reads)
				    ;; another top-level procedure, checked safe
				    (guarded-reference-p a definition))))
			    positions)
		     hook))))))

(defun assigned-variables (e)
  "The variables E assigns (set!)."
  (let ((vars '()))
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     (t (when (and (keyword-p (car e) "SET!") (consp (cdr e)) (symbolp (cadr e)))
			  (pushnew (cadr e) vars))
			(loop for x on e do (walk (car x)) while (consp (cdr x)))))))
      (walk e))
    vars))

(defun called-variable-p (v e)
  "Whether E calls variable V (V in operator position)."
  (cond ((atom e) nil)
	((quote-form-p e) nil)
	((eq (car e) v) t)
	(t (loop for x on e thereis (called-variable-p v (car x)) while (consp (cdr x))))))

(defun local-procedures (e)
  "The variables E binds to lambdas (let, letrec, a letrec*'s set!): the
arguments a parametric procedure's call may take as safe procedures."
  (let ((vars '()))
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     (t (cond ((and (keyword-p (car e) "SET!") (consp (cdr e)) (symbolp (cadr e))
				    (consp (cddr e)) (lambda-form-p (caddr e)))
			       (pushnew (cadr e) vars))
			      ((keyword-p (car e) "LETREC")
			       (dolist (b (cadr e))
				 (when (and (consp b) (lambda-form-p (cadr b))) (pushnew (car b) vars))))
			      ((let-form-p e)
			       (loop for v in (cadr (car e)) for a in (cdr e)
				     when (lambda-form-p a) do (pushnew v vars))))
			(loop for x on e do (walk (car x)) while (consp (cdr x)))))))
      (walk e))
    vars))

(defun assumed-safe-positions (formals body definition)
  "The positions of FORMALS, DEFINITION's lambda's, that BODY calls, or
passes where a safe procedure is needed (to the procedure itself in one
of these, to map's procedure, to a parametric procedure's positions as
its variable holds now): those its parametric F assumes safe procedures
(see above).  Not one BODY assigns."
  (let* ((assigned (assigned-variables body))
	 (candidates (loop for x in formals for i from 0
			   unless (member x assigned :test #'eq) collect (cons x i)))
	 (positions (loop for (x . i) in candidates when (called-variable-p x body) collect i)))
    (labels ((note (a)
	       (let ((k (and (symbolp a) (cdr (assoc a candidates :test #'eq)))))
		 (when (and k (not (member k positions)))
		   (push k positions)
		   t)))
	     (needed (e)
	       (cond ((and (or (consp (car e)) (scheme-symbol-p (car e)))
			   (eq (funcall *self-reference-hook* (car e) definition) :reads)
			   (= (length (cdr e)) (length formals)))
		      positions)
		     ((guarded-calling-call e definition)
		      (cdr (assoc (cdr (guarded-calling-call e definition)) *procedure-arguments* :test #'string=)))
		     ((and *parametric-mask-hook* (consp (car e)))
		      (funcall *parametric-mask-hook* (car e)))))
	     (walk (e)
	       (if (or (atom e) (quote-form-p e))
		   nil
		   (let ((changed nil))
		     (when (listp (cdr e))
		       (dolist (i (needed e))
			 (when (note (nth i (cdr e))) (setq changed t))))
		     (loop for x on e do (when (walk (car x)) (setq changed t)) while (consp (cdr x)))
		     changed))))
      (loop while (walk body))
      (sort positions #'<))))

(defun guard-definition (definition note &optional dispatch-reference)
  "DEFINITION's value made W, F and M as above, if the defined lambda
calls itself through its variable, with F passed to NOTE; else NIL.
DISPATCH-REFERENCE, if given, is what W reads the variable with, in
place of the reference the lambda makes."
  (let* ((value (fourth definition))
	 (l (defined-lambda value))
	 (formals (and l (cadr l)))
	 (calls 0)
	 (checks '()))			; the other variables' guards
    (when (and l (listp formals) (null (cdr (last formals))) (every #'symbolp formals)
	       (<= (tree-size l) *self-call-size-limit*))
      (let* ((f (fresh-named (or (lambda-marker-name l)
				 (and (symbolp (second definition)) (get (second definition) :source-name)))))
	     (w (fresh)) (m (fresh))
	     (inert (inert-body-p (caddr l) definition (length formals)))
	     ;; the positions a parametric F takes safe procedures in
	     (assumed (and *parametric-note-hook* *assumed-safe-variables*
			   (assumed-safe-positions formals (caddr l) definition)))
	     ;; F's own variables: not M's (a named let in both
	     ;; would bind one variable to two lambdas)
	     (renamed (rename-binders (caddr l)))
	     ;; the arguments that may be safe procedures
	     (candidates (append (mapcar (lambda (i) (nth i formals)) assumed) (local-procedures renamed)))
	     (body (labels ((candidate-p (a)
			      (or (lambda-form-p a) (safe-operator-p a)
				  (and (symbolp a) (member a candidates :test #'eq))
				  (guarded-reference-p a definition)))
			    (guard (e)
			      (cond ((atom e) e)
				    ((quote-form-p e) e)
				    ((eq (funcall *self-reference-hook* e definition) :assigns)
				     ;; the procedure assigns its own variable: not
				     ;; guarded, the change being in its own extent
				     (return-from guard-definition nil))
				    ((and (or (consp (car e)) (scheme-symbol-p (car e)))
					  (eq (funcall *self-reference-hook* (car e) definition) :reads)
					  (listp (cdr e)) (= (length (cdr e)) (length formals))
					  ;; a parametric F's call of itself: safe procedures
					  ;; in its positions
					  (every (lambda (i) (candidate-p (nth i (cdr e)))) assumed))
				     (incf calls)
				     (when inert
				       (return-from guard `(,f ,@(mapcar #'guard (cdr e)))))
				     (let ((g (fresh)) (temps (mapcar (lambda (a) (declare (ignore a)) (fresh)) (cdr e)))
					   (test (and *self-test-hook* (funcall *self-test-hook* (car e) w))))
				       (if test
					   `((,(sym "lambda") ,temps
					      (,(sym "if") ,test
					       (,f ,@temps)
					       (%self-call-barrier ,(car e) ,@temps)))
					     ,@(mapcar #'guard (cdr e)))
					   `((,(sym "lambda") (,g ,@temps)
					      (,(sym "if") (,(sym "eq?") ,g ,w)
					       (,f ,@temps)
					       (%self-call-barrier ,g ,@temps)))
					     ,(car e) ,@(mapcar #'guard (cdr e))))))
				    ;; a call of a top-level variable that holds a
				    ;; calling primitive's procedure, passed safe ones
				    ((and (guarded-calling-call e definition) (small-lambda-arguments-p e))
				     (destructuring-bind (check . name) (guarded-calling-call e definition)
				       (let* ((positions (cdr (assoc name *procedure-arguments* :test #'string=)))
					      ;; a procedure argument as it is (a lambda, a safe
					      ;; operator: the analysis sees it safe), the
					      ;; procedure's own reference read once, compared
					      (args (loop for a in (cdr e) for i from 0
							  collect (cond ((not (member i positions)) (cons :value (fresh)))
									((eq (funcall *self-reference-hook* a definition) :reads)
									 (cons :self (fresh)))
									((guarded-reference-p a definition) (cons :reference (fresh)))
									(t (cons :inline (guard a))))))
					      (temps (loop for (kind . x) in args unless (eq kind :inline) collect x))
					      (fast `(,(sym name) ,@(loop for (kind . x) in args
									  collect (case kind
										    (:self f)
										    (:reference `(,(sym "%safe-procedure") ,x))
										    (t x)))))
					      ;; a lambda again, its binders fresh (each binds once)
					      (slow `(%self-call-barrier ,(car e)
									 ,@(loop for (kind . x) in args
										 collect (if (eq kind :inline) (rename-binders x) x))))
					      (references (loop for arg in args for a in (cdr e)
								when (eq (car arg) :reference)
								  collect (funcall *guard-reference-hook* a)))
					      (tests (append (list check) references
							     (loop for (kind . x) in args
								   when (eq kind :self) collect `(,(sym "eq?") ,x ,w)))))
					 (dolist (test (cons check references)) (pushnew test checks :test #'equal))
					 `((,(sym "lambda") ,temps
					    ,(reduce (lambda (test inner) `(,(sym "if") ,test ,inner ,slow))
						     tests :from-end t :initial-value fast))
					   ,@(loop for a in (cdr e) for arg in args
						   unless (eq (car arg) :inline) collect (guard a))))))
				    ;; a call of a top-level variable passing it what may
				    ;; be safe procedures: the procedure it holds, if safe,
				    ;; or its parametric F, if it needs them only there
				    ((and *parametric-check-hook* (consp (car e)) (listp (cdr e))
					  (small-lambda-arguments-p e)
					  (not (eq (funcall *self-reference-hook* (car e) definition) :reads))
					  (some #'candidate-p (cdr e))
					  (funcall *parametric-check-hook* (car e)
						   (loop for a in (cdr e) for i from 0 when (candidate-p a) collect i)
						   (length (cdr e))))
				     (let* ((positions (loop for a in (cdr e) for i from 0 when (candidate-p a) collect i))
					    (hook (funcall *parametric-check-hook* (car e) positions (length (cdr e))))
					    (check (car hook))
					    (args (loop for a in (cdr e) for i from 0
							collect (cond ((not (member i positions)) (cons :value (fresh)))
								      ((guarded-reference-p a definition) (cons :reference (fresh)))
								      (t (cons :inline (guard a))))))
					    (temps (loop for (kind . x) in args unless (eq kind :inline) collect x))
					    (fast `(,(sym "%parametric-call") (,(sym "quote") ,positions) ,(cdr hook)
						    ,@(loop for (kind . x) in args
							    collect (if (eq kind :reference) `(,(sym "%safe-procedure") ,x) x))))
					    (references (loop for arg in args for a in (cdr e)
							      when (eq (car arg) :reference) collect (funcall *guard-reference-hook* a)))
					    ;; a lambda again, its binders fresh (each binds once)
					    (slow `(%self-call-barrier ,(car e)
								       ,@(loop for (kind . x) in args
									       collect (if (eq kind :inline) (rename-binders x) x)))))
				       (dolist (test (cons check references)) (pushnew test checks :test #'equal))
				       `((,(sym "lambda") ,temps
					  ,(reduce (lambda (test inner) `(,(sym "if") ,test ,inner ,slow))
						   (cons check references) :from-end t :initial-value fast))
					 ,@(loop for a in (cdr e) for arg in args
						 unless (eq (car arg) :inline) collect (guard a)))))
				    ;; a call of another top-level variable that holds
				    ;; a safe procedure while CHECK is true
				    ((and *guard-reference-hook* (consp (car e)) (listp (cdr e))
					  (funcall *guard-reference-hook* (car e)))
				     (let ((check (funcall *guard-reference-hook* (car e)))
					   (entry (and *safe-entry-hook* (funcall *safe-entry-hook* (car e) (length (cdr e)))))
					   (g (fresh)) (temps (mapcar (lambda (a) (declare (ignore a)) (fresh)) (cdr e))))
				       (pushnew check checks :test #'equal)
				       (if entry
					   ;; the operator read only in the barrier, as above
					   `((,(sym "lambda") ,temps
					      (,(sym "if") ,check
					       (%safe-call ,entry ,@temps)
					       (%self-call-barrier ,(car e) ,@temps)))
					     ,@(mapcar #'guard (cdr e)))
					   `((,(sym "lambda") (,g ,@temps)
					      (,(sym "if") ,check
					       (%safe-call ,g ,@temps)
					       (%self-call-barrier ,g ,@temps)))
					     ,(car e) ,@(mapcar #'guard (cdr e))))))
				    (t (loop for x on e
					     collect (guard (car x)) into new
					     unless (listp (cdr x)) do (return (nconc new (cdr x)))
					     finally (return new))))))
		     (guard renamed))))
	(when assumed
	  ;; parametric: the variable holds M (W, here), and F, frameless
	  ;; given safe procedures in its positions, is recorded for the
	  ;; calls that pass them; its parameters there are taken as safe
	  (let ((fl (rename-binders `(,(car l) ,formals ,body))))
	    (dolist (i assumed) (setf (gethash (nth i (cadr fl)) *assumed-safe-variables*) t))
	    (funcall note f)
	    (setf (gethash f *guarded-frameless*) t)
	    (let* ((letrec `(,(sym "letrec") ((,f ,fl) (,w ,l))
			     ,(funcall *parametric-note-hook* w f assumed (length formals) checks)))
		   (value (if (eq value l) letrec (list* (car value) letrec (cddr value)))))
	      (return-from guard-definition
		(list (first definition) (second definition) (third definition) value)))))
	(when (or (plusp calls) checks)
	  (multiple-value-bind (stripped name) (strip-procedure-name (caddr l))
	    (declare (ignore stripped))
	    (let* ((reference (and (plusp calls)
				   (or dispatch-reference (find-self-reference (caddr l) definition))))
		   ;; F while the variable holds W and each other guarded
		   ;; variable a safe procedure, else M
		   ;; ... and no stack limit is in force (Guile's
		   ;; call-with-stack-overflow-handler): F's frameless calls
		   ;; check none, M's come back here, which does
		   (otherwise (if *frameless-stack-checks*
				  `(,(sym "begin") (%check-stack-limit) (,m ,@formals))
				  `(,m ,@formals)))
		   (dispatch (reduce (lambda (test inner) `(,(sym "if") ,test ,inner ,otherwise))
				     (append '((%no-stack-limit))
					     (and reference `((,(sym "eq?") ,reference ,w))) checks)
				     :from-end t :initial-value `(,f ,@formals)))
		   (letrec `(,(sym "letrec")
			     ((,f (,(car l) ,formals ,body))
			      (,m ,l)
			      (,w (,(car l) ,formals
				   ,(if name
					`(,(sym "begin") (,(sym "quote") (:procedure-name . ,name)) ,dispatch)
					dispatch))))
			     (,(sym "%note-frameless") ,w ,f (,(sym "quote") ,(length formals))))))
	      (funcall note f)
	      (setf (gethash f *guarded-frameless*) t)
	      (let ((value (if (eq value l) letrec (list* (car value) letrec (cddr value)))))
		(list (first definition) (second definition) (third definition)
		      (if checks
			  (funcall *guarded-note-hook* value checks)
			  (list (sym "%note-safe") value)))))))))))

(defun rename-binders (e &optional env)
  "E with each variable it binds (lambda formals, letrec variables) made
fresh: a copy that binds nothing the original does, so that each binding
stays one (FIND-SAFE-PROCEDURES knows a variable bound to one lambda)."
  (labels ((rename (x env) (let ((p (assoc x env :test #'eq))) (if p (cdr p) x)))
	   (formal-renames (formals)
	     (let ((renames '()))
	       (labels ((walk (f)
			  (cond ((null f) nil)
				((symbolp f) (let ((n (fresh-from f))) (push (cons f n) renames) n))
				(t (cons (walk (car f)) (walk (cdr f)))))))
		 (values (walk formals) renames))))
	   (walk (x env)
	     (cond ((symbolp x) (rename x env))
		   ((atom x) x)
		   ((quote-form-p x) x)
		   ((lambda-form-p x)
		    (multiple-value-bind (formals renames) (formal-renames (cadr x))
		      (list* (car x) formals
			     (mapcar (lambda (b) (walk b (append renames env))) (cddr x)))))
		   ((keyword-p (car x) "LETREC")
		    (let* ((renames (mapcar (lambda (b) (cons (car b) (fresh-from (car b)))) (cadr x)))
			   (env (append renames env)))
		      (list* (car x)
			     (mapcar (lambda (b) (list (rename (car b) env) (walk (cadr b) env))) (cadr x))
			     (mapcar (lambda (b) (walk b env)) (cddr x)))))
		   (t (loop for y on x
			    collect (walk (car y) env) into new
			    unless (listp (cdr y)) do (return (nconc new (walk (cdr y) env)))
			    finally (return new))))))
    (walk e env)))

(defun find-self-reference (e definition)
  "The first operator form in E that reads DEFINITION's variable."
  (cond ((atom e) nil)
	((quote-form-p e) nil)
	((and (or (consp (car e)) (scheme-symbol-p (car e)))
	      (eq (funcall *self-reference-hook* (car e) definition) :reads))
	 (car e))
	(t (loop for x on e
		 thereis (find-self-reference (car x) definition)
		 while (listp (cdr x))))))

;;; The same at psyntax's top level (a REPL's, Chez mode's, the R5RS and
;;; earlier reports' programs), where a definition's variable is a
;;; location (a gensym) that may be defined again, and psyntax evaluates
;;; the defined lambda by itself (eval-core) before assigning it to the
;;; location (set-symbol-value!).  The transformation doesn't see the
;;; definition, so the variable is recognized as the one location the
;;; lambda calls that has no value yet: a new definition's, unless the
;;; lambda calls a procedure defined later.  Then W never finds the
;;; location holding it and always runs M, as the lambda would have run;
;;; and W reads the location only if it has a value (%BOUND-LOCATION-VALUE),
;;; since the lambda may not have called it.  fib at Chez mode's top
;;; level went from 9.0 to 3.0 s (R7RS mode: 2.9 s).

(defvar *top-level-self-calls* nil
  "True while psyntax evaluates top-level forms (EVAL-TOP-LEVEL, src/psyntax.lisp).")

(defmacro %bound-location-value (name)
  "The value of the location of NAME, a quoted Scheme symbol, or NIL if it
has none."
  (let ((l (location (if (quote-form-p name) (cadr name) name))))
    `(locally (declare (special ,l))
       (and (boundp ',l) ,l))))

(defun unassigned-called-location (l)
  "The one variable L, a lambda, calls whose location has no value, if
it is free in L, not a primitive, and the only one; else NIL."
  (let ((bound (lexical-variables l)) (found '()))
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     (t (let ((op (car e)))
			  (when (and (scheme-symbol-p op) (not (gethash op bound))
				     (not (primitive-name op))
				     (let ((loc (location op)))
				       (not (or (boundp loc) (fboundp loc)))))
			    (pushnew op found)))
			(loop for x on e
			      do (walk (car x))
			      while (consp (cdr x)))))))
      (walk (caddr l)))
    (and found (null (cdr found)) (car found))))

(defun guard-top-level-self-calls (form)
  "FORM, a lambda psyntax evaluates at the top level, made W, F and M as
GUARD-DEFINITION makes a definition's, where it calls itself (it seems)
and F can't capture; else FORM."
  (when (and *top-level-self-calls* (lambda-form-p form) (listp (cadr form))
	     (every (lambda (v) (and (symbolp v) (search "%%shared-c" (symbol-name v) :test #'char-equal)))
		    (cadr form))
	     (lambda-form-p (caddr form)) (null (cdddr form)))
    ;; a shared lambda's maker, (lambda (constant ...) lambda) (CANONICAL-LAMBDA)
    (return-from guard-top-level-self-calls
      (list (car form) (cadr form) (guard-top-level-self-calls (caddr form)))))
  (let ((self (and *top-level-self-calls* (lambda-form-p form) (unassigned-called-location form))))
    (if (null self)
	form
	(let* ((*self-reference-hook*
		 (lambda (e definition)
		   (declare (ignore definition))
		   (cond ((eq e self) :reads)
			 ((and (consp e) (or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
			       (consp (cdr e)) (eq (cadr e) self))
			  :assigns))))
	       (f nil)
	       (new (guard-definition (list nil nil nil form) (lambda (x) (setq f x))
				      `(%bound-location-value (,(sym "quote") ,self))))
	       ;; (%note-safe letrec)
	       (value (and new (second (fourth new)))))
	  (if (and value (gethash f (let ((*known-procedures* nil) (*tail-cycles* '())) (find-safe-procedures value))))
	      value
	      form)))))


(defparameter *cc-transform-limit* 175000
  "The largest top-level form, in conses after the transformation, that
is transformed.  The transformation multiplies a procedure's size (a
site restores each of its live variables), and SBCL can't compile a
code object past a megabyte on arm64; Guile's compiler passes (peval's
procedure, a Scheme form of 46,000 conses, is 297,000 transformed) are
left as they are, so continuations captured in them are escape-only.")

(defun cc-transform-1 (form)
  (cond ((and (consp form) (keyword-p (car form) "DEFINE") (consp (cadr form)))
	 ;; (define (f . formals) body ...), from the runtime's own sources
	 (cc-transform-1 `(,(car form) ,(car (cadr form))
			   (,(sym "lambda") ,(cdr (cadr form))
			    ,(if (cdddr form) `(,(sym "begin") ,@(cddr form)) (caddr form))))))
	((and (consp form) (keyword-p (car form) "BEGIN") (cdr form))
	 `(,(car form) ,@(mapcar #'cc-transform-1 (cdr form))))
	((and (consp form) (keyword-p (car form) "DEFINE"))
	 (if (simple-p (caddr form))
	     (let ((prepared (prepare (caddr form))))
	       `(,(car form) ,(cadr form)
		 ,(with-classified-variables (prepared) (transform-bound-lambda (cadr form) prepared))))
	     ;; defined first, so that the assignment can be in a frame
	     `(,(sym "begin")
	       (,(car form) ,(cadr form) (,(sym "quote") ,qs:false))
	       ,(cc-transform-1 `(,(sym "set!") ,(cadr form) ,(caddr form))))))
	(t (let* ((prepared (prepare form))
		  (transformed (with-classified-variables (prepared)
				 (if (tail-simple-p prepared)
				     (simple prepared)
				     `(,(build-machine '() prepared))))))
	     (if (> (largest-component-size transformed) *cc-transform-limit*)
		 form
		 transformed)))))

(defun largest-component-size (form)
  "The size in conses of the biggest part of FORM SBCL compiles as one
code object: FORM without its %LIFTED procedures, or one of them (each
compiled on its own)."
  (let ((largest 0))
    (labels ((size (x)
	       ;; X's conses, not counting the %LIFTED forms in it, each
	       ;; measured on its own
	       (cond ((atom x) 0)
		     ;; a quoted datum counts as one (it may be circular)
		     ((quote-form-p x) 2)
		     ((eq (car x) '%lifted)
		      (setq largest (max largest (size (cadr x))))
		      1)
		     (t (let ((n 0))
			  (loop for y on x
				do (incf n (1+ (size (car y))))
				while (consp (cdr y)))
			  n)))))
      (max largest (size form)))))

;;; ------------------------------------------------------------------
;;; The host's side

(defun install-continuation-primitives ()
  (defhost "%call-with-frame" (thunk k) (call-with-frame thunk k))
  (defhost "%full-call/cc" (f) (full-call/cc f))
  (defhost "%full-dynamic-wind" (before thunk after) (full-dynamic-wind before thunk after))
  (defhost "%full-call-with-values" (producer consumer) (full-call-with-values producer consumer))
  (defhost "%guard-reraise" (k thunk) (guard-reraise k thunk))
  (defhost "%escape-call/cc" (f) (escape-call/cc f))
  (defhost "%guarded-escape-call/cc" (test f)
    (if (eq test qs:false) (full-call/cc f) (escape-call/cc f)))
  (defhost "%note-downward" (f flags uses)
    (setf (gethash f *downward-functions*) (cons flags uses))
    f)
  (defhost "%note-safe" (f) (setf (gethash f *safe-functions*) t) f)
  ;; (%parametric-call 'positions f arg ...): F's call, a parametric
  ;; procedure's frameless F found by a guard (GUARD-DEFINITION); the
  ;; analysis takes it as safe when the arguments in POSITIONS are
  ;; (SAFE-PRIMITIVE-CALL-P)
  (defhost "%parametric-call" (positions f &rest args) (progn positions (apply f args)))
  (set-compiler-macro (location (sym "%parametric-call"))
	(lambda (form env)
	  (declare (ignore env))
	  (if (and (not (eq (car form) 'funcall)) (cddr form))
	      `(funcall ,(third form) ,@(cdddr form))
	      form)))
  ;; (%safe-procedure x): X, a procedure a guard found safe (the analysis
  ;; takes it so: SAFE-PROCEDURE-P)
  (defhost "%safe-procedure" (x) x)
  (set-compiler-macro (location (sym "%safe-procedure"))
	(lambda (form env) (declare (ignore env)) (if (and (not (eq (car form) 'funcall)) (= (length form) 2)) (cadr form) form)))
  (defhost "%note-frameless" (w f nargs) (setf (gethash w *frameless-entries*) (cons f nargs)) w)
  ;; (%note-safe-code lambda): its closure, its code noted safe the
  ;; first time (MARK-SAFE-LAMBDAS); (%runtime-safe-procedure-p x): a
  ;; parametric procedure's W's test
  (defhost "%note-safe-code" (f) (note-safe-code f))
  (set-compiler-macro (location (sym "%note-safe-code"))
	(lambda (form env)
	  (declare (ignore env))
	  (if (and (not (eq (car form) 'funcall)) (= (length form) 2))
	      (let ((f (gensym "F")) (cell (gensym "CELL")))
		`(let ((,f ,(cadr form)) (,cell (load-time-value (list nil))))
		   (unless (car ,cell) (note-safe-code ,f) (setf (car ,cell) t))
		   ,f))
	      form)))
  (defhost "%runtime-safe-procedure-p" (f) (qs:true? (runtime-safe-procedure-p f)))
  ;; %letrec-check raises an error or calls nothing, as car does
  (register-primitive-names '("%letrec-check" "%note-safe" "%parametric-call" "%note-frameless" "%safe-procedure"
			      "%note-safe-code" "%runtime-safe-procedure-p"))
  (defhost "call-with-prompt" (tag thunk handler) (call-with-prompt tag thunk handler))
  (defhost "abort-to-prompt" (tag &rest values) (apply #'abort-to-prompt tag values))
  (defhost "%full-map" (f list &rest lists) (apply #'full-map f list lists))
  (defhost "%full-for-each" (f list &rest lists) (apply #'full-for-each f list lists))
  (defhost "%full-vector-map" (f v &rest more) (full-index-loop :vector-map f v more))
  (defhost "%full-vector-for-each" (f v &rest more) (full-index-loop :vector-for-each f v more))
  (defhost "%full-string-map" (f s &rest more) (full-index-loop :string-map f s more))
  (defhost "%full-string-for-each" (f s &rest more) (full-index-loop :string-for-each f s more)))
