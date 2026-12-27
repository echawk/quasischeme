; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; cp0: a source-level optimizer for core forms (docs/optimizations.md,
;;;; "Plan (2026-10-18)", item 1), after the model of Chez Scheme's cp0
;;;; (Waddell and Dybvig, "Fast and Effective Procedure Inlining", 1997),
;;;; much simplified.
;;;;
;;;; OPTIMIZE-CORE runs on every core form between OPEN-PRIMITIVES (or
;;;; OPEN-TOP-LEVEL) and the continuation transformation, whatever made
;;;; the form: psyntax (R6RS, R7RS, R5RS and the older reports, Chez
;;;; mode), Guile's Tree-IL compiler, Racket's linklet compiler.  It
;;;;
;;;;  - inlines calls of small known procedures: a variable bound by a
;;;;    letrec all of whose inits are lambdas (a library's or a program's
;;;;    body of definitions, made so by DEFINITIONS-AS-LETREC), or by a
;;;;    let, and never assigned;
;;;;  - propagates constants and copies bound by lets (an unassigned
;;;;    variable bound to a constant, a primitive, or another such
;;;;    variable);
;;;;  - folds calls of pure primitives on constants, and IFs on constant
;;;;    tests;
;;;;  - drops code whose value isn't used and that has no effect, and the
;;;;    bindings nothing refers to.
;;;;
;;;; Then CPTYPES (src/cptypes.lisp) recovers types, and CPDX
;;;; (src/cpdx.lisp) finds what can be allocated on the stack.
;;;;
;;;; Soundness.  Only lexical variables are known, and only within one
;;;; core form: top-level variables (a REPL's, Chez mode's, Guile's
;;;; modules', the R5RS top level's) are late-bound, as before.  A
;;;; procedure is inlined only at a call, never copied to where its value
;;;; is used, so procedures keep their identity.  A call is inlined only
;;;; with exactly the arguments the procedure takes: a wrong count is left
;;;; to raise its error.  Folding calls the primitive itself, and keeps
;;;; the call if that raises anything or the result is not a plain number
;;;; (finite, if a flonum), character or boolean.  The continuation
;;;; transformation runs on the result, so it sees inlined bodies as
;;;; they are.  Letrec bindings are inlined only when every init is a
;;;; lambda, so no init can run before a variable it calls is defined.
;;;;
;;;; QUASISCHEME_OPTIMIZE=0 turns the pass off, =1 runs cp0 only, and
;;;; anything else (the default) runs cp0, cptypes and cpdx.  The level is part
;;;; of BUILD-SIGNATURE, so compiled-library caches don't mix levels.

(in-package "QUASISCHEME-PSYNTAX")

;;; ------------------------------------------------------------------
;;; The switch

(defvar *optimize-off* nil
  "True to skip OPTIMIZE-CORE (compiling psyntax's own image).")

(defun optimize-level ()
  "0: no optimization; 1: cp0; 2: cp0 and cptypes (QUASISCHEME_OPTIMIZE)."
  (if *optimize-off*
      0
      (let ((v (uiop:getenv "QUASISCHEME_OPTIMIZE")))
	(cond ((or (null v) (string= v "")) 2)
	      ((string= v "0") 0)
	      ((string= v "1") 1)
	      (t 2)))))

(defparameter *cp0-trace* nil
  "True to print each form before and after optimization (for debugging;
QUASISCHEME_OPTIMIZE_TRACE=1).")

(defvar *cp0-stats* (list 0 0 0 0 nil 0 0)
  "Forms optimized, forms given up on, calls inlined, calls folded, the
reasons for giving up, and cpdx's closures and rest lists put on the
stack (src/cpdx.lisp).")

(defun report-optimizer-stats ()
  "With QUASISCHEME_OPTIMIZE_STATS=1, print *CP0-STATS* on exit: whether,
and how much, the optimizer ran in a mode."
  (when (equal (uiop:getenv "QUASISCHEME_OPTIMIZE_STATS") "1")
    (destructuring-bind (ok bailed inlined folded reasons dx-closures dx-rests) *cp0-stats*
      (format *error-output* "~&;; optimizer: ~D forms optimized, ~D given up on~@[ (~{~A~^; ~})~]; ~D calls inlined, ~D folded; ~D closures and ~D rest lists on the stack~%"
	      ok bailed (subseq reasons 0 (min 5 (length reasons))) inlined folded dx-closures dx-rests))))

(defun reset-optimizer-stats ()
  (setq *cp0-stats* (list 0 0 0 0 nil 0 0)))

#+sbcl (pushnew 'report-optimizer-stats sb-ext:*exit-hooks*)
#+sbcl (pushnew 'reset-optimizer-stats sb-ext:*init-hooks*)   ; a saved image's own count

;;; ------------------------------------------------------------------
;;; Core syntax

(defvar *cp-keywords* nil)

(defun cp-keyword (x)
  "The core keyword X is, as a Lisp keyword (:LAMBDA, ...), or NIL."
  (and (symbolp x) x
       (gethash x (or *cp-keywords*
		      (setq *cp-keywords*
			    (let ((h (make-hash-table :test 'eq)))
			      (loop for (name key) in '(("quote" :quote) ("if" :if) ("begin" :begin)
							("set!" :set!) ("define" :define) ("lambda" :lambda)
							("case-lambda" :case-lambda) ("letrec" :letrec)
							("letrec*" :letrec*) ("primitive" :primitive))
				    do (setf (gethash (sym name) h) key))
			      h))))))

(defvar *cp-variable-cache* (qs::make-shared-hash-table :test 'eq :weakness :key))

(defun host-variable-name-p (x)
  "Whether X, a symbol of SCHEME, names a variable of *HOST* rather than a
keyword (a macro or special form of the translator's)."
  (let ((entry (gethash x *cp-variable-cache*)))
    (if (and entry (eq (car entry) *host*))
	(cdr entry)
	(let ((v (qsl:variable-node-p (qsl:tr "PROGRAM-ENV-LOOKUP" *host* x))))
	  (setf (gethash x *cp-variable-cache*) (cons *host* v))
	  v))))

(defun cp-quote (datum) (list (sym "quote") datum))
(defun cp-void () (cp-quote qs:unspecific))
(defun quote-p (e) (and (consp e) (eq (cp-keyword (car e)) :quote)))
(defun cp-lambda-p (e) (and (consp e) (eq (cp-keyword (car e)) :lambda)))

(defun constant-p (e)
  "Whether E is a constant expression; its value second."
  (cond ((quote-p e) (values t (cadr e)))
	((and (atom e) (not (symbolp e))) (values t e))
	(t (values nil nil))))

(defun scheme-true-p (datum) (not (eq datum qs:false)))

(defun formals-list (formals)
  "The variables of lambda FORMALS, a proper or dotted list or a symbol."
  (loop with l = formals
	while (consp l) collect (pop l) into vars
	finally (return (if (and l (symbolp l)) (append vars (list l)) vars))))

(defun name-marker-p (e)
  ;; psyntax's, --racket's (src/racket/linklet/compiler.lisp), or a
  ;; REPL definition's (HOST-EVAL)
  (and (quote-p e) (consp (cadr e)) (member (car (cadr e)) '(:procedure-name :racket-name :scheme-name))))

;;; ------------------------------------------------------------------
;;; Analysis: every variable the form binds, how, and whether it's assigned

(defstruct (vi (:constructor make-vi ()))
  (binds 0)		; binding occurrences (more than one: names not unique)
  (sets 0)		; set!s
  kind			; :param or :letrec
  lambda-letrec)	; bound by a letrec whose inits are all lambdas

(defvar *vi*)

(defun vi (x) (and (symbolp x) (gethash x *vi*)))

(defun cp-bail (why)
  (throw 'cp-bail why))

(defun proper-list-p (l)
  (loop (cond ((null l) (return t)) ((atom l) (return nil)) (t (pop l)))))

(defun analyze (form)
  "Fill *VI* for FORM; give up (CP-BAIL) on a form this pass doesn't know."
  (labels ((bind (v kind &optional lambda-letrec)
	     (unless (and (symbolp v) v) (cp-bail "bad binder"))
	     (let ((info (or (gethash v *vi*) (setf (gethash v *vi*) (make-vi)))))
	       (incf (vi-binds info))
	       (setf (vi-kind info) kind (vi-lambda-letrec info) lambda-letrec)))
	   (body (forms)
	     (unless (and (consp forms) (proper-list-p forms)) (cp-bail "bad body"))
	     (mapc #'walk forms))
	   (walk (e)
	     (cond ((atom e))
		   ((not (proper-list-p e)) (cp-bail "dotted form"))
		   ((and (symbolp (car e)) (cp-keyword (car e)))
		    (ecase (cp-keyword (car e))
		      ((:quote :primitive))
		      (:if (unless (<= 3 (length e) 4) (cp-bail "bad if"))
		       (mapc #'walk (cdr e)))
		      (:begin (when (null (cdr e)) (cp-bail "empty begin"))
		       (mapc #'walk (cdr e)))
		      ((:set! :define)
		       (unless (and (= (length e) 3) (symbolp (cadr e))) (cp-bail "bad set!"))
		       (when (eq (cp-keyword (car e)) :set!)
			 (let ((info (gethash (cadr e) *vi*)))
			   ;; a set! before the binder is seen is counted when it is
			   (if info (incf (vi-sets info)) (push (cadr e) pending-sets))))
		       (walk (caddr e)))
		      (:lambda (unless (consp (cdr e)) (cp-bail "bad lambda"))
		       (dolist (v (formals-list (cadr e))) (bind v :param))
		       (body (cddr e)))
		      (:case-lambda
		       (dolist (clause (cdr e))
			 (unless (consp clause) (cp-bail "bad case-lambda"))
			 (dolist (v (formals-list (car clause))) (bind v :param))
			 (body (cdr clause))))
		      ((:letrec :letrec*)
		       (unless (and (consp (cdr e)) (proper-list-p (cadr e))) (cp-bail "bad letrec"))
		       (let ((all-lambdas (every (lambda (b) (and (consp b) (consp (cdr b)) (cp-lambda-p (cadr b))))
						 (cadr e))))
			 (dolist (b (cadr e))
			   (unless (and (consp b) (consp (cdr b)) (null (cddr b))) (cp-bail "bad binding"))
			   (bind (car b) :letrec all-lambdas))
			 (dolist (b (cadr e)) (walk (cadr b)))
			 (body (cddr e))))))
		   ((and (symbolp (car e)) (car e) (eq (symbol-package (car e)) (find-package "SCHEME"))
			 (not (gethash (car e) *vi*)) (not (host-variable-name-p (car e))))
		    ;; a keyword this pass doesn't know (a translator macro)
		    (cp-bail (car e)))
		   (t (mapc #'walk e))))
	   (pending-sets-fixup ()
	     (dolist (v pending-sets)
	       (let ((info (gethash v *vi*)))
		 (when info (incf (vi-sets info)))))))
    (declare (special pending-sets))
    (let ((pending-sets '()))
      (declare (special pending-sets))
      (walk form)
      (pending-sets-fixup))))

(defun assigned-p (x) (let ((i (vi x))) (and i (> (vi-sets i) 0))))

(defun unique-binders-p ()
  (loop for info being the hash-values of *vi* always (= (vi-binds info) 1)))

;;; ------------------------------------------------------------------
;;; Primitives

(defun cp-primitive-p (x)
  "Whether X is a reference to a host primitive: a symbol the form doesn't
bind that names one."
  (and (symbolp x) x (not (vi x)) (primitive-symbol-p x)))

(defun primitive-call-name (e)
  "The name (a string) of the primitive E calls, or NIL."
  (and (consp e) (cp-primitive-p (car e)) (qs:scheme-symbol-name (car e))))

(defparameter *foldable-primitives*
  '("+" "-" "*" "/" "=" "<" ">" "<=" ">=" "zero?" "positive?" "negative?" "odd?" "even?"
    "quotient" "remainder" "modulo" "max" "min" "abs" "not" "null?" "pair?" "eq?" "eqv?"
    "number?" "integer?" "rational?" "real?" "complex?" "exact?" "inexact?" "exact-integer?"
    "exact->inexact" "inexact->exact" "exact" "inexact" "char->integer" "integer->char"
    "char?" "boolean?" "symbol?" "string?" "vector?" "procedure?" "fixnum?" "flonum?"
    "char=?" "char<?" "char>?" "char<=?" "char>=?" "char-upcase" "char-downcase"
    "floor" "ceiling" "round" "truncate" "gcd" "lcm" "square" "nan?" "finite?" "infinite?"
    "fx+" "fx-" "fx*" "fx=?" "fx<?" "fx>?" "fx<=?" "fx>=?" "fxzero?"
    "fl+" "fl-" "fl*" "fl/" "fl=?" "fl<?" "fl>?" "fl<=?" "fl>=?" "boolean=?")
  "Primitives with no effect whose result depends only on their arguments:
calls of them on constants are folded.")

(defparameter *type-predicates*
  '("null?" "pair?" "number?" "integer?" "rational?" "real?" "complex?" "exact-integer?"
    "char?" "boolean?" "symbol?" "string?" "vector?" "procedure?" "fixnum?" "flonum?" "not")
  "Predicates that take any object: folded on any constant.")

(defparameter *pure-primitives*
  '("not" "null?" "pair?" "eq?" "eqv?" "number?" "integer?" "rational?" "real?" "complex?"
    "exact-integer?" "char?" "boolean?" "symbol?" "string?" "vector?" "procedure?" "fixnum?"
    "flonum?" "cons" "list" "vector" "values" "void")
  "Primitives that can't raise an error or have an effect, whatever their
arguments: a call of one whose value isn't used is dropped (its
arguments' effects kept).")

(defvar *primitive-sets* nil)

(defun primitive-in-p (name set)
  (unless *primitive-sets*
    (setq *primitive-sets* (make-hash-table :test 'eq))
    (loop for (key list) in `((:fold ,*foldable-primitives*) (:type ,*type-predicates*)
			      (:pure ,*pure-primitives*))
	  do (let ((h (make-hash-table :test 'equal)))
	       (dolist (n list) (setf (gethash n h) t))
	       (setf (gethash key *primitive-sets*) h))))
  (and name (gethash name (gethash set *primitive-sets*))))

(defun foldable-datum-p (x)
  "Whether X can be a folded result: an atom of fixed identity."
  (typecase x
    (fixnum t)
    (integer (<= (integer-length x) 128))
    (ratio (and (<= (integer-length (numerator x)) 128) (<= (integer-length (denominator x)) 128)))
    (double-float (and (not (qs:infinite-p x)) (not (qs:nan-p x))))
    (character t)
    (t (or (eq x t) (eq x qs:false) (null x)))))

(defun eq-comparable-datum-p (x)
  (or (typep x 'fixnum) (characterp x) (eq x t) (eq x qs:false) (null x)
      (and (symbolp x) (qs:scheme-symbol-p x))))

(defun try-fold (name args)
  "The constant form of NAME's call on the constant forms ARGS, or NIL."
  (let ((values (mapcar (lambda (a) (nth-value 1 (constant-p a))) args)))
    (when (and (primitive-in-p name :fold)
	       (if (primitive-in-p name :type)
		   t
		   (every (lambda (v) (or (numberp v) (characterp v) (eq v t) (eq v qs:false)
					  (and (symbolp v) (qs:scheme-symbol-p v))))
			  values))
	       (or (not (member name '("eq?" "eqv?") :test #'string=))
		   (every #'eq-comparable-datum-p values))
	       (every (lambda (v) (or (not (integerp v)) (<= (integer-length v) 128))) values))
      (let ((f (ignore-errors (host-ref name))))
	(when (functionp f)
	  (multiple-value-bind (result ok)
	      (handler-case (values (apply f values) t)
		(error () (values nil nil)))
	    (when (and ok (foldable-datum-p result))
	      (incf (fourth *cp0-stats*))
	      (cp-quote result))))))))

(defun pure-p (e)
  "Whether evaluating E can't raise an error or have an effect (or fail to
terminate)."
  (cond ((symbolp e)
	 (if (vi e)
	     (let ((i (vi e))) (or (eq (vi-kind i) :param) (vi-lambda-letrec i)))
	     (or (cp-primitive-p e) (and (library-inline e) t))))
	((atom e) t)
	((quote-p e) t)
	((member (cp-keyword (car e)) '(:lambda :case-lambda :primitive)) t)
	((cp-keyword (car e)) nil)
	(t (and (primitive-in-p (primitive-call-name e) :pure)
		(every #'pure-p (cdr e))))))

;;; ------------------------------------------------------------------
;;; The walk

(defstruct (cpb (:constructor make-cpb (name &optional kind value)))
  name		; the variable in the output (renamed in a copy)
  kind		; NIL, :const or :copy (VALUE replaces it), :lambda (VALUE is its source)
  value)

(defvar *env*)				; variable -> CPB, scoped dynamically
(defvar *copying* nil)			; true in an inlined copy: binders renamed
(defvar *inline-stack* '())		; lambdas being inlined or walked
(defvar *inline-depth* 0)		; inlined calls being optimized
(defvar *effort*)			; inlines left for this form
(defvar *returned-lambdas* nil)		; whether the form binds a lambda a call gave (CP-BIND)
(defvar *cp-counter* 0)
(defvar *imported-procedures*)		; a library's location -> CPB (src/cplibrary.lisp)

(defparameter *inline-size-limit* 60
  "The biggest lambda, in conses, inlined at a call.")

(defparameter *inline-result-limit* 200
  "The biggest an inlined call may become, in conses, after optimization.")

(defparameter *inline-depth-limit* 4)
(defparameter *inline-effort* 2000 "Inlines per top-level form.")

(defun fresh-variable (v)
  (let ((new (make-lexical (format nil "~A_~D" (if (symbol-package v)
						   (qs:scheme-symbol-name v)
						   (symbol-name v))
				   (incf *cp-counter*)))))
    (setf (gethash new *vi*) (gethash v *vi*))
    ;; the program's name for it, for backtraces
    (let ((source (and (symbolp v) (get v :source-name))))
      (when source (setf (get new :source-name) source)))
    new))

(defmacro with-cp-bindings ((vars cpbs) &body body)
  "Run BODY with each of VARS bound in *ENV* to the CPB in the same place
of CPBS."
  (let ((saved (gensym)) (v (gensym)) (b (gensym)))
    `(let ((,saved (loop for ,v in ,vars for ,b in ,cpbs
			 collect (gethash ,v *env*)
			 do (setf (gethash ,v *env*) ,b))))
       (multiple-value-prog1 (progn ,@body)
	 (loop for ,v in ,vars for ,b in ,saved
	       do (if ,b (setf (gethash ,v *env*) ,b) (remhash ,v *env*)))))))

(defun binder-name (v) (if *copying* (fresh-variable v) v))

(defun rename-formals (formals names)
  "FORMALS with its variables replaced by NAMES, in order."
  (cond ((null formals) nil)
	((symbolp formals) (car names))
	(t (cons (car names) (rename-formals (cdr formals) (cdr names))))))

(defun cp (e ctx)
  "E optimized, in context CTX: :value, :test or :effect.  In :effect,
NIL if nothing of E need remain."
  (cond ((symbolp e) (cp-ref e ctx))
	((atom e) (if (eq ctx :effect) nil e))
	(t (case (and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
	     (:quote (if (and (eq ctx :effect) (not (name-marker-p e))) nil e))
	     (:primitive (if (eq ctx :effect) nil e))
	     (:if (cp-if e ctx))
	     (:begin (cp-sequence-form (cdr e) ctx))
	     (:set! (list (car e) (cp-variable-name (cadr e)) (cp (caddr e) :value)))
	     (:define (list (car e) (cadr e) (cp (caddr e) :value)))
	     (:lambda (if (eq ctx :effect) nil (cp-lambda e)))
	     (:case-lambda (if (eq ctx :effect) nil (cp-case-lambda e)))
	     ((:letrec :letrec*) (cp-letrec e ctx))
	     (t (cp-call e ctx))))))

(defun cp-variable-name (x)
  (let ((b (gethash x *env*)))
    (if b (cpb-name b) x)))

(defun cp-ref (x ctx)
  (let ((b (gethash x *env*)))
    (cond ((null b)
	   ;; free: a primitive, or a top-level variable (which may be unbound)
	   (cond ((and (eq ctx :effect) (or (cp-primitive-p x) (library-inline x))) nil)
		 ((imported-constant x))
		 (t x)))
	  ((member (cpb-kind b) '(:const :copy))
	   (if (eq ctx :effect) nil (cpb-value b)))
	  ((and (eq ctx :effect) (pure-p x)) nil)
	  (t (cpb-name b)))))

(defun cp-sequence (forms ctx)
  "FORMS, a body, optimized: a list of forms, empty only in :effect."
  (let ((out '()))
    (loop for (e . rest) on forms
	  do (let ((x (cp e (if rest :effect ctx))))
	       (cond ((null x))
		     ((and (consp x) (eq (cp-keyword (car x)) :begin))
		      (dolist (y (cdr x)) (push y out)))
		     (t (push x out)))))
    (when (and (null out) (not (eq ctx :effect)))
      (push (cp-void) out))
    ;; constants and markers that aren't last are kept only if markers
    (let ((l (nreverse out)))
      (if (cdr l)
	  (append (remove-if (lambda (x) (and (constant-p x) (not (name-marker-p x)))) (butlast l))
		  (last l))
	  l))))

(defun make-sequence-form (forms)
  (cond ((null forms) nil)
	((null (cdr forms)) (car forms))
	(t (cons (sym "begin") forms))))

(defun cp-sequence-form (forms ctx)
  (make-sequence-form (cp-sequence forms ctx)))

(defun cp-if (e ctx)
  (destructuring-bind (test then &optional (else nil else-p)) (cdr e)
    (let ((test (cp test :test)))
      ;; (if (not x) a b) => (if x b a)
      (loop while (and else-p (equal (primitive-call-name test) "not") (= (length test) 2))
	    do (setq test (cadr test))
	       (rotatef then else))
      (setq test (simplify-or-test test))
      (multiple-value-bind (known value) (constant-p test)
	(cond (known
	       (if (scheme-true-p value)
		   (cp then ctx)
		   (if else-p (cp else ctx) (if (eq ctx :effect) nil (cp-void)))))
	      ((cp-lambda-p test) (cp then ctx))
	      (t
	       (let ((then (cp then ctx))
		     (else (and else-p (cp else ctx))))
		 (if (and (eq ctx :effect) (null then) (null else))
		     (cp-effect-of test)
		     (or (and else-p then else (if-of-if (car e) test then else))
			 `(,(car e) ,test ,(or then (cp-void))
			   ,@(when (or else-p (eq ctx :effect)) (list (or else (cp-void))))))))))))))

;;; An or or an and in a test (Chez's cp0 does the like).  (or a b) is
;;; (let ((t a)) (if t t b)), whose value a test uses only for its truth:
;;; (if a #t b).  And an if whose test is an if with a constant branch
;;; becomes two tests, copying a branch that is small and binds nothing:
;;;   (if (if a #t b) X Y)  =>  (if a X (if b X Y))
;;;   (if (if a b #f) X Y)  =>  (if a (if b X Y) Y)
;;; so (if (or (null? l) (null? (cdr l))) l ...) makes no temporary.

(defparameter *if-copy-limit* 8
  "The largest branch, in conses, IF-OF-IF copies.")

(defun simplify-or-test (test)
  "TEST, an optimized test, with an or's let made an if (see above)."
  (if (and (consp test) (cp-lambda-p (car test)) (= (length test) 2)
	   (let ((l (car test)))
	     (and (consp (cadr l)) (null (cdr (cadr l))) (null (cdddr l))
		  (let ((v (car (cadr l))) (body (caddr l)))
		    (and (consp body) (eq (cp-keyword (car body)) :if) (= (length body) 4)
			 (eq (second body) v) (eq (third body) v)
			 (not (occurs-in-p v (fourth body))))))))
      (let ((body (caddr (car test))))
	(list (car body) (cadr test) (cp-quote t) (fourth body)))
      test))

(defun copyable-branch-p (x)
  "Whether X is small and binds nothing, so that it can be copied."
  (labels ((binds-p (e)
	     (and (consp e)
		  (or (member (cp-keyword (car e)) '(:lambda :case-lambda :letrec :letrec*))
		      (and (consp (car e)) (cp-lambda-p (car e)))
		      (and (not (quote-p e)) (some #'binds-p (remove-if-not #'consp e)))))))
    (and (<= (tree-size x) *if-copy-limit*) (not (binds-p x)))))

(defun if-of-if (if test then else)
  "(IF TEST THEN ELSE) as two tests when TEST is an if with a constant
branch (see above), or NIL."
  (when (and (consp test) (eq (cp-keyword (car test)) :if) (= (length test) 4))
    (destructuring-bind (a b c) (cdr test)
      (multiple-value-bind (b-known b-value) (constant-p b)
	(multiple-value-bind (c-known c-value) (constant-p c)
	  (cond ((and b-known (scheme-true-p b-value) (copyable-branch-p then))
		 `(,if ,a ,then (,if ,c ,then ,else)))
		((and b-known (not (scheme-true-p b-value)) (copyable-branch-p else))
		 `(,if ,a ,else (,if ,c ,then ,else)))
		((and c-known (not (scheme-true-p c-value)) (copyable-branch-p else))
		 `(,if ,a (,if ,b ,then ,else) ,else))
		((and c-known (scheme-true-p c-value) (copyable-branch-p then))
		 `(,if ,a (,if ,b ,then ,else) ,then))))))))

(defun cp-effect-of (e)
  "Already-optimized E for its effect only, or NIL."
  (cond ((pure-p e) nil)
	((and (primitive-in-p (primitive-call-name e) :pure))
	 (make-sequence-form (remove nil (mapcar #'cp-effect-of (cdr e)))))
	(t e)))

(defun cp-body (body)
  "A lambda's BODY (its list of forms) optimized, keeping a leading name
marker first."
  (cond ((and (null (cdr body)) (consp (car body)) (eq (cp-keyword (car (car body))) :begin)
	      (consp (cdr (car body))) (name-marker-p (cadr (car body))))
	 (list (list* (car (car body)) (cadr (car body)) (cp-sequence (cddr (car body)) :value))))
	((name-marker-p (car body))
	 (list (list* (sym "begin") (car body) (cp-sequence (cdr body) :value))))
	(t (list (make-sequence-form (cp-sequence body :value))))))

(defun cp-lambda (e)
  (let* ((vars (formals-list (cadr e)))
	 (names (mapcar #'binder-name vars)))
    (with-cp-bindings (vars (mapcar #'make-cpb names))
      (list* (car e) (rename-formals (cadr e) names) (cp-body (cddr e))))))

(defun cp-case-lambda (e)
  (cons (car e)
	(mapcar (lambda (clause)
		  (let* ((vars (formals-list (car clause)))
			 (names (mapcar #'binder-name vars)))
		    (with-cp-bindings (vars (mapcar #'make-cpb names))
		      (cons (rename-formals (car clause) names) (cp-body (cdr clause))))))
		(cdr e))))

(defun cp-letrec (e ctx)
  (let* ((bindings (cadr e))
	 (vars (mapcar #'car bindings))
	 (names (mapcar #'binder-name vars))
	 (cpbs (mapcar (lambda (v name b)
			 ;; not one that calls itself: that would unroll it
			 (if (and (vi-lambda-letrec (vi v)) (not (assigned-p v))
				  (not (occurs-in-p v (cadr b))))
			     (make-cpb name :lambda (cadr b))
			     (make-cpb name)))
		       vars names bindings)))
    (with-cp-bindings (vars cpbs)
      (let ((inits (mapcar (lambda (b)
			     (let ((*inline-stack* (cons (cadr b) *inline-stack*)))
			       (cp (cadr b) :value)))
			   bindings))
	    (body (cp-sequence (cddr e) ctx)))
	(multiple-value-bind (names inits) (live-bindings names inits body)
	  (cond ((and (null body) (every #'pure-p inits)) nil)
		((null names) (make-sequence-form body))
		(t (list (car e) (mapcar #'list names inits) (or (make-sequence-form body) (cp-void))))))))))

(defun live-bindings (names inits body)
  "NAMES and INITS less the bindings of pure inits that neither BODY (a
list of forms) nor a binding kept references: a procedure whose calls
were all inlined, for one."
  (let ((refs (make-hash-table :test 'eq)) (dead '()))
    (dolist (n names) (setf (gethash n refs) 0))
    (labels ((count-refs (e self delta)
	       ;; each reference in E to a name but SELF, DELTA to its count
	       (cond ((symbolp e)
		      (when (and (not (eq e self)) (gethash e refs))
			(incf (gethash e refs) delta)))
		     ((atom e))
		     ((quote-p e))
		     (t (loop for x on e
			      do (count-refs (car x) self delta)
				 (when (and (cdr x) (atom (cdr x))) (count-refs (cdr x) self delta))))))
	     (kill (n)
	       (let ((k (position n names)))
		 (when (and (not (member n dead)) (pure-p (nth k inits)) (zerop (gethash n refs)))
		   (push n dead)
		   (count-refs (nth k inits) n -1)
		   (dolist (m names) (when (zerop (gethash m refs)) (kill m)))))))
      (count-refs body nil 1)
      (loop for n in names for i in inits do (count-refs i n 1))
      (dolist (n names) (kill n))
      (if dead
	  (loop for n in names for i in inits
		unless (member n dead) collect n into ns and collect i into is
		finally (return (values ns is)))
	  (values names inits)))))

(defun occurs-in-p (v e)
  (cond ((eq e v) t)
	((atom e) nil)
	((quote-p e) nil)
	(t (loop for x on e
		 thereis (or (occurs-in-p v (car x)) (and (atom (cdr x)) (eq (cdr x) v)))))))

(defun called-in-p (v e)
  "Whether E, a list of forms or a form, has a call of the variable V."
  (cond ((atom e) nil)
	((quote-p e) nil)
	((eq (car e) v) t)
	(t (loop for x on e thereis (and (consp x) (consp (car x)) (called-in-p v (car x)))))))

(defun copyable-p (x)
  "Whether X, an optimized expression, can replace a variable bound to it:
a constant, a primitive, or an unassigned variable whose reference can't
raise an error."
  (or (constant-p x)
      (cp-primitive-p x)
      (and (symbolp x) (not (vi x)) (library-inline x))
      (and (symbolp x) (vi x) (not (assigned-p x)) (pure-p x))))

(defun cp-bind (formals body args sources ctx)
  "((lambda FORMALS . BODY) . ARGS) optimized, ARGS already optimized
(SOURCES their unoptimized forms, NIL for none)."
  (let* ((vars (formals-list formals))
	 (names (mapcar #'binder-name vars))
	 (cpbs (loop for v in vars for name in names for a in args for s in sources
		     collect (cond ((assigned-p v) (make-cpb name))
				   ((constant-p a) (make-cpb name :const a))
				   ((copyable-p a) (make-cpb name :copy a))
				   ((cp-lambda-p s) (make-cpb name :lambda s))
				   (t (make-cpb name))))))
    (with-cp-bindings (vars cpbs)
      (let* ((body (cp-sequence body ctx))
	     (kept (loop for b in cpbs for a in args
			 unless (or (member (cpb-kind b) '(:const :copy))
				    ;; a lambda whose calls were all inlined
				    (and (eq (cpb-kind b) :lambda) (pure-p a)
					 (not (occurs-in-p (cpb-name b) body))))
			   collect (cons (cpb-name b) a))))
	;; a variable whose source isn't a lambda but whose value now is, as
	;; (let ((add2 (adder 2))) ...): another walk can inline its calls
	(unless *returned-lambdas*
	  (loop for (name . a) in kept
		when (and (cp-lambda-p a) (<= (tree-size a) *inline-size-limit*)
			  (let ((b (find name cpbs :key #'cpb-name)))
			    (and b (null (cpb-kind b))))
			  (not (assigned-p (nth (position name names) vars)))
			  (called-in-p name body))
		  do (setq *returned-lambdas* t)))
	(cond ((and (null kept) (null body)) nil)
	      ((null kept) (make-sequence-form body))
	      (t (list* (list (sym "lambda") (mapcar #'car kept) (or (make-sequence-form body) (cp-void)))
			(mapcar #'cdr kept))))))))

(defun clause-for (lambda nargs)
  "The formals and body of LAMBDA (a lambda or case-lambda source) for a call
with NARGS arguments, if it takes exactly NARGS fixed arguments."
  (flet ((fixed (formals) (and (proper-list-p formals) (= (length formals) nargs))))
    (if (cp-lambda-p lambda)
	(and (fixed (cadr lambda)) (values (cadr lambda) (cddr lambda) t))
	(let ((clause (find-if (lambda (c)
				 (let ((f (car c)))
				   (if (proper-list-p f) (= (length f) nargs) (<= (length (formals-list f)) (1+ nargs)))))
			       (cdr lambda))))
	  (and clause (fixed (car clause)) (values (car clause) (cdr clause) t))))))

(defun strip-name-marker (body)
  (cond ((and (null (cdr body)) (consp (car body)) (eq (cp-keyword (car (car body))) :begin)
	      (consp (cdr (car body))) (name-marker-p (cadr (car body))))
	 (or (cddr (car body)) (list (cp-void))))
	((and (name-marker-p (car body)) (cdr body)) (cdr body))
	(t body)))

(defun cp-call (e ctx)
  (let ((op (car e)) (sources (cdr e)))
    (cond
      ;; ((lambda (v ...) body) arg ...): a let
      ((and (cp-lambda-p op) (proper-list-p (cadr op)) (= (length (cadr op)) (length sources)))
       (cp-bind (cadr op) (cddr op) (mapcar (lambda (a) (cp a :value)) sources) sources ctx))
      (t
       (let* ((b (and (symbolp op)
		      (let ((b (gethash op *env*)))
			;; a parameter given a library's procedure is a call of that
			(if (or (null b) (and (eq (cpb-kind b) :copy) (symbolp (cpb-value b))))
			    (or (imported-procedure (if b (cpb-value b) op)) b)
			    b))))
	      (args (mapcar (lambda (a) (cp a :value)) sources)))
	 (or (and b (eq (cpb-kind b) :lambda) (cp-inline b args sources ctx))
	     (cp-primitive-call (cp op :value) args ctx)))))))

(defun cp-inline (b args sources ctx)
  "The call of B's procedure on ARGS inlined, or NIL."
  (let ((lambda (cpb-value b)))
    (when (and (> *effort* 0)
	       (< *inline-depth* *inline-depth-limit*)
	       (not (member lambda *inline-stack* :test #'eq))
	       (<= (tree-size lambda) *inline-size-limit*))
      (multiple-value-bind (formals body ok) (clause-for lambda (length args))
	(when ok
	  (decf *effort*)
	  (let ((result (let ((*copying* t)
			      (*inline-depth* (1+ *inline-depth*))
			      (*inline-stack* (cons lambda *inline-stack*)))
			  (cp-bind formals (strip-name-marker body) args sources ctx))))
	    (when (<= (tree-size result) *inline-result-limit*)
	      (incf (third *cp0-stats*))
	      (or result (if (eq ctx :effect) nil (cp-void))))))))))

(defun cp-primitive-call (op args ctx)
  "The call (OP . ARGS), its parts optimized."
  (let ((name (and (cp-primitive-p op) (qs:scheme-symbol-name op))))
    (or (and name (null args) (member name *void-names* :test #'string=) (not (eq ctx :effect)) (cp-void))
	(and name (every #'constant-p args) (try-fold name args))
	(and name (string= name "values") (= (length args) 1) (not (eq ctx :effect)) (car args))
	(and name (string= name "call-with-values") (= (length args) 2)
	     (cp-call-with-values (first args) (second args)))
	(and name (simplify-primitive-call name op args))
	(if (and (eq ctx :effect) name (or (primitive-in-p name :pure) (member name *void-names* :test #'string=)))
	    (make-sequence-form (remove nil (mapcar #'cp-effect-of args)))
	    (cons op args)))))

(defparameter *string-readers*
  '("string-ref" "string-length" "string=?" "string<?" "string>?" "string<=?" "string>=?"
    "string-ci=?" "string-append" "substring" "string-copy" "string->list" "string->number")
  "Primitives that only read the strings they're given, and return none of
them: symbol->string needn't copy a symbol's name for them.")

(defun only-reads-p (e)
  "Whether E, a string-append's argument, surely changes no string: a
variable, a constant, or arithmetic or string primitives on such."
  (or (atom e) (constant-p e)
      (let ((name (primitive-call-name e)))
	(and name
	     (or (primitive-in-p name :fold) (member name *string-readers* :test #'string=)
		 (member name '("number->string" "symbol->string" "string" "vector-ref" "car" "cdr") :test #'string=))
	     (every #'only-reads-p (cdr e))))))

(defun append-of-substrings (args)
  "(string-append (substring s i j) t ...), the parts copied once, straight
into the result, or NIL if ARGS aren't of that shape."
  (flet ((substring-p (a) (and (equal (primitive-call-name a) "substring") (<= 3 (length a) 4))))
    (and (<= 1 (length args) 3) (some #'substring-p args) (every #'only-reads-p args)
	 (cons (sym "%cp-append-parts")
	       (loop for a in args
		     append (if (substring-p a)
				(list (second a) (third a) (if (cdddr a) (fourth a) (cp-quote qs:false)))
				(list a (cp-quote qs:false) (cp-quote qs:false))))))))

(defun simplify-primitive-call (name op args)
  "A simpler form for the primitive call (OP . ARGS) to NAME, or NIL:
(car (cons a b)) is a when b is pure, (cdr (cons a b)) likewise, and
(apply f (list a ...)) is (f a ...); and (string-ref (symbol->string s)
i) reads S's name itself, not a copy."
  (let ((arg (first args)))
    (cond ((and (member name '("car" "cdr") :test #'string=) (= (length args) 1)
		(equal (primitive-call-name arg) "cons") (= (length arg) 3))
	   (let ((keep (if (string= name "car") (second arg) (third arg)))
		 (drop (if (string= name "car") (third arg) (second arg))))
	     (and (pure-p drop) keep)))
	  ((and (string= name "string-append") (append-of-substrings args)))
	  ((and (string= name "apply") (= (length args) 2)
		(equal (primitive-call-name (second args)) "list"))
	   (cons arg (cdr (second args))))
	  ;; (apply f), an error when it runs, is one of the whole form's in
	  ;; CCL's compiler, which takes APPLY's own form apart (and makes that
	  ;; same form of an APPLY of APPLY to a CONS)
	  #+ccl
	  ((and (string= name "apply") (= (length args) 1))
	   (list op op (list (sym "vector->list") (list (sym "vector") arg))))
	  ((and (some (lambda (a) (equal (primitive-call-name a) "symbol->string")) args)
		(member name *string-readers* :test #'string=))
	   (cons op (mapcar (lambda (a)
			      (if (and (equal (primitive-call-name a) "symbol->string") (= (length a) 2))
				  (list (sym "%cp-symbol-name") (second a))
				  a))
			    args))))))

(defparameter *sink-size-limit* 30
  "A consumer bigger than this isn't copied into both branches of an IF.")

(defun cp-call-with-values (producer consumer)
  "(call-with-values (lambda () body) (lambda (v ...) consumer-body)),
optimized; or NIL.  Where BODY ends in (values a ...), the consumer goes
there: (begin e (values)) and (lambda () (loop i)) make (begin e (loop
i)), which needs neither procedure nor a frame around e -- what Racket's
FOR makes of each iteration.  The consumer's body is moved past BODY's
bindings, whose variables are its own (every lexical is bound once)."
  (when (and (cp-lambda-p producer) (null (cadr producer))
	     (cp-lambda-p consumer) (proper-list-p (cadr consumer)))
    (sink-consumer (strip-name-marker (cddr producer))
		   (list* (car consumer) (cadr consumer) (strip-name-marker (cddr consumer))))))

(defun binds-variables-p (e)
  "Whether core form E has a lambda or letrec in it."
  (and (consp e) (not (quote-p e))
       (or (member (cp-keyword (car e)) '(:lambda :case-lambda :letrec :letrec*))
	   (loop for x = e then (cdr x)
		 while (consp x) thereis (binds-variables-p (car x))))))

(defvar *returned-counts* '()
  "While SINK-CONSUMER goes into a letrec: its variables bound to lambdas
that always return the same number of values, each with the number.")

(defun returned-count (e self)
  "How many values core form E returns: a number, :SELF if it only ever
goes on to a call of SELF, or NIL when that isn't known."
  (flet ((both (a b) (cond ((eq a :self) b) ((eq b :self) a) ((eql a b) a))))
    (cond ((or (constant-p e) (and (symbolp e) (vi e))) 1)
	  ((atom e) nil)
	  ((eq (car e) self) :self)
	  ((equal (primitive-call-name e) "values") (length (cdr e)))
	  ((assoc (car e) *returned-counts*) (cdr (assoc (car e) *returned-counts*)))
	  ((cp-lambda-p (car e)) (returned-count (car (last (car e))) self))
	  (t (case (cp-keyword (car e))
	       ((:begin :letrec :letrec*) (returned-count (car (last e)) self))
	       (:if (and (= (length e) 4)
			 (both (returned-count (third e) self) (returned-count (fourth e) self)))))))))

(defun counts-of-letrec (bindings)
  "*RETURNED-COUNTS* in the scope of a letrec's BINDINGS."
  (append (loop for (v e) in bindings
		for count = (and (cp-lambda-p e) (vi v) (not (assigned-p v)) (returned-count (car (last e)) v))
		when (integerp count) collect (cons v count))
	  *returned-counts*))

(defun sink-consumer (body consumer)
  "BODY, a list of forms, with the values of the last passed to CONSUMER,
a lambda; or NIL if it isn't known to return as many as it takes."
  (let* ((formals (cadr consumer))
	 (end (car (last body)))
	 (sunk
	   (cond ((equal (primitive-call-name end) "values")
		  (cond ((/= (length (cdr end)) (length formals)) nil)
			((null formals) (make-sequence-form (cddr consumer)))
			(t (cons consumer (cdr end)))))
		 ;; one value, from an expression that returns one
		 ((or (constant-p end) (and (symbolp end) (vi end)))
		  (and (= (length formals) 1) (list consumer end)))
		 ((atom end) nil)
		 ;; a loop that returns as many: FOR*'s inner one, whose value is (values)
		 ((and (null (cdr formals))
		       (eql (cdr (assoc (car end) *returned-counts*)) (length formals)))
		  (if formals
		      (list consumer end)
		      (make-sequence-form (cons end (cddr consumer)))))
		 ((cp-lambda-p (car end))
		  (let ((inner (sink-consumer (cddr (car end)) consumer)))
		    (and inner (cons (list (car (car end)) (cadr (car end)) inner) (cdr end)))))
		 (t (case (cp-keyword (car end))
		      (:begin (sink-consumer (cdr end) consumer))
		      ((:letrec :letrec*)
		       (let ((inner (let ((*returned-counts* (counts-of-letrec (cadr end))))
				      (sink-consumer (cddr end) consumer))))
			 (and inner (list (car end) (cadr end) inner))))
		      (:if
		       (and (= (length end) 4) (<= (tree-size consumer) *sink-size-limit*)
			    ;; copied, its variables would be bound twice
			    (null formals) (notany #'binds-variables-p (cddr consumer))
			    (let ((then (sink-consumer (list (third end)) consumer))
				  (else (sink-consumer (list (fourth end)) consumer)))
			      (and then else (list (car end) (second end) then else))))))))))
    (and sunk (make-sequence-form (append (butlast body) (list sunk))))))

;;; ------------------------------------------------------------------
;;; Dead bindings

(defun count-references (form)
  "A table of each variable FORM refers to (or assigns) to its count."
  (let ((counts (make-hash-table :test 'eq)))
    (labels ((walk (e)
	       (cond ((symbolp e) (when e (incf (gethash e counts 0))))
		     ((atom e))
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:quote :primitive))
			((:set! :define) (incf (gethash (cadr e) counts 0)) (walk (caddr e)))
			(:lambda (mapc #'walk (cddr e)))
			(:case-lambda (dolist (c (cdr e)) (mapc #'walk (cdr c))))
			((:letrec :letrec*) (dolist (b (cadr e)) (walk (cadr b))) (mapc #'walk (cddr e)))
			(t (mapc #'walk (cdr e)))))
		     (t (mapc #'walk e)))))
      (walk form))
    counts))

(defun drop-dead-bindings (form)
  "FORM without the letrec bindings and let bindings of variables nothing
refers to whose inits are pure.  Second value true if anything changed."
  (let ((counts (count-references form)) (changed nil))
    (labels ((dead-p (v init)
	       (and (not (assigned-p v)) (pure-p init)
		    (= (gethash v counts 0) (gethash v (count-references init) 0))))
	     (walk (e)
	       (cond ((atom e) e)
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:quote :primitive) e)
			((:set! :define) (list (car e) (cadr e) (walk (caddr e))))
			(:lambda (list* (car e) (cadr e) (mapcar #'walk (cddr e))))
			(:case-lambda (cons (car e) (mapcar (lambda (c) (cons (car c) (mapcar #'walk (cdr c)))) (cdr e))))
			((:letrec :letrec*)
			 (let ((live (remove-if (lambda (b) (dead-p (car b) (cadr b))) (cadr e))))
			   (unless (= (length live) (length (cadr e))) (setq changed t))
			   (let ((body (mapcar #'walk (cddr e))))
			     (if live
				 (list* (car e) (mapcar (lambda (b) (list (car b) (walk (cadr b)))) live) body)
				 (make-sequence-form body)))))
			(t (cons (car e) (mapcar #'walk (cdr e))))))
		     ((and (cp-lambda-p (car e)) (proper-list-p (cadr (car e)))
			   (= (length (cadr (car e))) (length (cdr e))))
		      (let* ((pairs (mapcar #'cons (cadr (car e)) (cdr e)))
			     (live (remove-if (lambda (p) (and (= (gethash (car p) counts 0) 0)
							       (not (assigned-p (car p)))
							       (pure-p (cdr p))))
					      pairs))
			     (body (mapcar #'walk (cddr (car e)))))
			(unless (= (length live) (length pairs)) (setq changed t))
			(if live
			    (cons (list* (car (car e)) (mapcar #'car live) body)
				  (mapcar (lambda (p) (walk (cdr p))) live))
			    (make-sequence-form body))))
		     (t (mapcar #'walk e)))))
      (values (walk form) changed))))

;;; ------------------------------------------------------------------
;;; The entry point

(defun without-dead-bindings (form)
  (loop repeat 3
	do (multiple-value-bind (new changed) (drop-dead-bindings form)
	     (setq form new)
	     (unless changed (return))))
  form)

(defun cp-analyzed (form)
  "FORM, its variables analyzed anew."
  ;; the notes of imported procedures' variables go with *VI*
  (clrhash *vi*) (clrhash *imported-procedures*)
  (analyze form)
  form)

(defun cp-again (new &optional (form new))
  "NEW, made from cp0's output, optimized again; FORM if that can't be."
  (let ((result
	  (catch 'cp-bail
	    (cp-analyzed new)
	    (unless (unique-binders-p) (cp-bail "names not unique"))
	    (let ((*env* (make-hash-table :test 'eq))
		  (*effort* *inline-effort*)
		  (*inline-stack* '()))
	      (list :ok (cp-analyzed (without-dead-bindings (or (cp new :value) (cp-void)))))))))
    (if (and (consp result) (eq (car result) :ok))
	(cadr result)
	(cp-analyzed form))))

(defun inline-returned (form)
  "FORM, cp0's output, optimized again while it binds a procedure that a
call returned and calls it (CP-BIND); twice at most, for one that returns
such a one.  (The first walk knows a variable's procedure only if the
source binds it to a lambda.)"
  (loop repeat 2 while *returned-lambdas*
	do (setq *returned-lambdas* nil
		 form (cp-again form)))
  (setq *returned-lambdas* nil)
  form)

(defun cp-specialized (form)
  "FORM, cp0's output, with procedures copied for the procedures passed to
them (src/cpspecialize.lisp), and optimized again if any was."
  (multiple-value-bind (new changed) (cpspecialize (cp-analyzed form))
    (if changed (cp-again new form) form)))

(defun optimize-core (form)
  "FORM, a core form ready for the translator (after OPEN-PRIMITIVES),
optimized; FORM itself if optimization is off or FORM has something this
pass doesn't know."
  (let ((level (optimize-level)))
    (if (or (= level 0) (atom form))
	form
	(let ((*vi* (make-hash-table :test 'eq))
	      (original form))
	  (let ((result
		  (catch 'cp-bail
		    ;; cpletrec, like cp0, takes each name to be bound once:
		    ;; given up on, a form is left as it was
		    (unless (equal (uiop:getenv "QUASISCHEME_CPLETREC") "0")
		      (analyze form)
		      (unless (unique-binders-p) (cp-bail "names not unique"))
		      (clrhash *vi*)
		      (setq form (cpletrec form)))
		    (analyze form)
		    (if (not (unique-binders-p))
			(cp-bail "names not unique")
			(let* ((*env* (make-hash-table :test 'eq))
			       (*imported-procedures* (make-hash-table :test 'eq))
			       (form (expose-records form))
			       (*effort* *inline-effort*)
			       (*inline-stack* '())
			       (*returned-lambdas* nil)
			       (out (without-dead-bindings (or (cp form :value) (cp-void)))))
			  (when (and (>= level 2) (specialize-p))
			    (setq out (inline-returned (cp-specialized (inline-returned out)))))
			  (note-library-inlines out)
			  (when (and (>= level 2) (modcons-p))
			    (setq out (cpmodcons out)))
			  (when (>= level 2)
			    (setq out (cpdx (cpcommonize (cptypes out)))))
			  (incf (first *cp0-stats*))
			  (list :ok out))))))
	    (when (or *cp0-trace* (uiop:getenv "QUASISCHEME_OPTIMIZE_TRACE"))
	      (let ((*print-right-margin* 110) (*package* (find-package "SCHEME")))
		(format *trace-output* "~&;; cp0 in:~%~S~%;; cp0 out:~%~S~%" form result)))
	    (if (and (consp result) (eq (car result) :ok))
		(cadr result)
		(progn (incf (second *cp0-stats*))
		       (pushnew (princ-to-string result) (fifth *cp0-stats*) :test #'string=)
		       original)))))))
