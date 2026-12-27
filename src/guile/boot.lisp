; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-

;;;; Booting Guile (docs/guile.md, stage 3): the module system's C half,
;;;; evaluation and loading, the root module's bindings, and loading an
;;;; installed Guile's own ice-9/boot-9.scm.
;;;;
;;;; Guile's Scheme sources are read from the Guile installation (or the
;;;; directory GUILE_SOURCE_DIR names), never copied here: they are
;;;; LGPL-3.0-or-later.  Where one of Guile's modules needs replacing,
;;;; because it is libguile's own business (the compiler, the VM), the
;;;; replacement is written afresh in src/guile/modules/, which comes
;;;; first on %load-path.

(in-package "QUASISCHEME-GUILE")

;;; ------------------------------------------------------------------
;;; Modules
;;;
;;; Before boot-9 has made modules, there is one obarray, the
;;; "pre-modules obarray", of symbol -> variable, and the current module
;;; is #f.  boot-9 then makes the (guile) module around that obarray.
;;; Module records are boot-9's (its `module' record type); these are
;;; their fields, which libguile reads by position as modules.h says.

(defconstant +module-obarray+ 0)
(defconstant +module-uses+ 1)
(defconstant +module-binder+ 2)
(defconstant +module-transformer+ 4)
(defconstant +module-name+ 5)
(defconstant +module-duplicates-handlers+ 7)
(defconstant +module-import-obarray+ 8)
(defconstant +module-public-interface+ 14)

(defvar *obarray* (make-ghash) "The pre-modules obarray.")
(defvar *current-module* qs:false)

(defun obarray-variable (name)
  (let ((handle (with-ghash-lock (*obarray*) (gethash name (ghash-table-for *obarray* :eql)))))
    (and handle (cdr handle))))

(defun obarray-define (name value)
  (let ((v (obarray-variable name)))
    (if v
	(setf (gvariable-value v) value)
	(with-ghash-lock (*obarray*)
	  (setf (gethash name (ghash-table-for *obarray* :eql))
		(cons name (setq v (make-gvariable value))))))
    v))

(defun root-value (name)
  (let ((v (obarray-variable (ssym name))))
    (and v (not (eq (gvariable-value v) +unbound+)) (gvariable-value v))))

(defun root-value-cached (name cell)
  "ROOT-VALUE of NAME, its variable kept in CELL (a call site's) for this
obarray: finding it interns the name."
  (let ((c (car cell)))
    (if (and c (eq (car c) *obarray*))
	(let ((x (gvariable-value (cdr c))))
	  (and (not (eq x +unbound+)) x))
	(let ((v (obarray-variable (ssym name))))
	  (when v (setf (car cell) (cons *obarray* v)))
	  (and v (not (eq (gvariable-value v) +unbound+)) (gvariable-value v))))))

(define-compiler-macro root-value (&whole whole name)
  (if (stringp name)
      `(root-value-cached ,name (load-time-value (list nil)))
      whole))

(defun module-slot (m i) (struct-field m i))

(defun ghash-lookup (h key)
  (if (ghash-p h)
      (let ((handle (with-ghash-lock (h) (gethash key (ghash-table-for h :eql)))))
	(and handle (cdr handle)))
      nil))

(defun module-p* (x) (and (struct-p x) (not (vtable-p x))))

(defun module-variable* (module name)
  "libguile's scm_module_variable: MODULE's own variable for NAME, else
an imported one, else its binder's.  MODULE :root is (guile)."
  (when (eq module :root)
    (setq module (or (root-value "the-root-module") qs:false)))
  (if (not (module-p* module))
      (obarray-variable name)
      (or (ghash-lookup (module-slot module +module-obarray+) name)
	  (imported-variable module name)
	  (let ((binder (module-slot module +module-binder+)))
	    (and (functionp binder)
		 (let ((v (funcall binder module name qs:false)))
		   (and (gvariable-p v) v)))))))

(defun module-local-variable* (module name)
  (if (not (module-p* module))
      (obarray-variable name)
      (or (ghash-lookup (module-slot module +module-obarray+) name)
	  (let ((binder (module-slot module +module-binder+)))
	    (and (functionp binder)
		 (let ((v (funcall binder module name qs:false)))
		   (and (gvariable-p v) v)))))))

(defun imported-variable (module name)
  (let ((imports (module-slot module +module-import-obarray+)))
    (or (ghash-lookup imports name)
	(let ((found nil) (found-iface nil))
	  (dolist (iface (module-slot module +module-uses+))
	    (let ((v (module-variable* iface name)))
	      (when v
		(if found
		    (let ((winner (resolve-duplicate-binding module name found-iface found iface v)))
		      (when (eq winner v) (setq found-iface iface))
		      (setq found winner))
		    (setq found v found-iface iface)))))
	  (when (and found (ghash-p imports))
	    (with-ghash-lock (imports)
	      (setf (gethash name (ghash-table-for imports :eql)) (cons name found))))
	  found))))

(defun resolve-duplicate-binding (module name iface1 var1 iface2 var2)
  (if (eq var1 var2)
      var1
      (let ((handlers (module-slot module +module-duplicates-handlers+)))
	(unless (consp handlers)
	  (let ((default (root-value "default-duplicate-binding-procedures")))
	    (setq handlers (and default (funcall default)))))
	(flet ((val (v) (if (eq (gvariable-value v) +unbound+) qs:false (gvariable-value v))))
	  (dolist (h (if (listp handlers) handlers '()) var2)
	    (let ((r (funcall h module name iface1 (val var1) iface2 (val var2) qs:false qs:false)))
	      (when (gvariable-p r) (return r))))))))

(defun resolve-module* (name)
  "boot-9's resolve-module, for (@ (module) name)."
  (let ((resolve (root-value "resolve-module")))
    (if resolve
	(let ((m (funcall resolve name)))
	  (and (truthy m) m))
	nil)))

(defun module-public-interface* (module)
  (let ((iface (module-slot module +module-public-interface+)))
    (and (truthy iface) iface)))

(defparameter *boot-overrides*
  '(("dynamic-wind" . dynamic-wind-value)
    ("with-fluid*" . with-fluid-value)
    ("with-dynamic-state" . with-dynamic-state-value)
    ("call-with-current-continuation" . call/cc-value)
    ("call-with-values" . call-with-values-value)
    ("apply" . apply-value)
    ("call-with-prompt" . call-with-prompt-value))
  "Procedures boot-9 defines on libguile's internal primitives (wind,
push-fluid, ...), which are Quasischeme's own procedures instead: the
name, and a function returning the replacement.")


(defparameter *boot-wrappers*
  '(("map" . fast-map-wrapper)
    ("for-each" . fast-for-each-wrapper))
  "Procedures boot-9 defines in Scheme that get a fast path: the name, and
a function of boot-9's procedure making the one to bind.")

(defun proper-list-p (x)
  "Is X a finite list ending in ()?"
  (let ((slow x))
    (loop
      (when (null x) (return t))
      (unless (consp x) (return nil))
      (setq x (cdr x))
      (when (null x) (return t))
      (unless (consp x) (return nil))
      (setq x (cdr x) slow (cdr slow))
      (when (eq x slow) (return nil)))))

(defun fast-list-procedure-wrapper (original host-name &optional one)
  "Guile's ORIGINAL map or for-each (boot-9's, in Scheme, which checks its
lists for being proper and not circular as it goes) with the host's
procedure HOST-NAME (frame-aware, in order, re-entrant) for one or two
proper lists (of one length) and a procedure, which is the same and several times faster.
Anything else, and so every error, is the original's.  ONE, given a
procedure and one proper list, does the host's work for it directly,
with full continuations: no rest lists, no APPLY, no second check."
  (let ((host nil))
    (lambda (f list &rest more)
      (cond ((and one (null more) qsx::*full-continuations* (functionp f) (proper-list-p list))
	     (funcall (the function one) f list))
	    ((and (functionp f) (proper-list-p list)
		  (or (null more) (and (null (cdr more)) (proper-list-p (car more))
				       (= (length list) (length (car more))))))
	     (apply (or host (setq host (host-procedure host-name))) f list more))
	    (t (apply original f list more))))))

(defun fast-map-wrapper (original)
  (let ((map (fast-list-procedure-wrapper original "map" (lambda (f list) (qsx::map1 f list)))))
    (push map *fast-maps*)
    map))

(defun fast-for-each-wrapper (original)
  (let* ((fast (fast-list-procedure-wrapper original "for-each"))
	 (for-each (lambda (f list &rest more)
		     (if (and (null more) qsx::*full-continuations* (functionp f) (proper-list-p list))
			 (progn (qsx::for-each1-loop f list) *unspecified*)
			 (let ((value (apply fast f list more)))
			   (declare (ignore value))
			   *unspecified*)))))
    (push for-each *fast-for-eachs*)
    for-each))

(defun host-procedure (name)
  "The host's procedure NAME, or with full continuations its frame-aware
version (src/continuations.lisp)."
  (let ((full (and qsx::*full-continuations*
		   (cdr (assoc name qsx::*full-replacements* :test #'string=)))))
    (qsx:host-ref (or full name))))

(defun dynamic-wind-value () (host-procedure "dynamic-wind"))
(defun with-fluid-value () (gethash "with-fluid*" *guile-primitives*))
(defun with-dynamic-state-value () (gethash "with-dynamic-state" *guile-primitives*))
(defun call/cc-value () (host-procedure "call-with-current-continuation"))
(defun call-with-values-value () (host-procedure "call-with-values"))
(defun apply-value ()
  ;; #nil ends a list as () does, for Emacs Lisp's sake
  (let ((apply (qsx:host-ref "apply")))
    ;; a procedure and a list at least, as Guile's
    (lambda (f arg &rest more &aux (args (cons arg more)))
      (let ((tail (last args)))
	(when (and tail (eq (car tail) *elisp-nil*))
	  (setq args (append (butlast args) (list '()))
		tail (last args)))
	(when (and tail (not (and (listp (car tail)) (ignore-errors (list-length (car tail))))))
	  (guile-error (ssym "wrong-type-arg") "apply" "Apply to non-list: ~S" (list (car tail))
		       (list (car tail)))))
      (apply apply f args))))
(defun call-with-prompt-value () (gethash "call-with-prompt" *guile-primitives*))

(defvar *raise-exception* nil "boot-9's raise-exception, once defined.")

(defvar *primitive-functions* nil
  "The functions of *GUILE-PRIMITIVES*, and Quasischeme's own ones that the
root module has: a set.")

(defun primitive-function-p (f)
  (unless *primitive-functions*
    (let ((set (make-hash-table :test 'eq)))
      (maphash (lambda (name g) (declare (ignore name)) (when (functionp g) (setf (gethash g set) t)))
	       *guile-primitives*)
      (setq *primitive-functions* set)))
  (gethash f *primitive-functions*))

(defun define-in-module (module name value)
  "A top-level definition of NAME in MODULE (#f before modules boot)."
  (let ((root (not (module-p* module))))
    (when root
      ;; before the module system: boot-9's own definitions
      (let ((override (cdr (assoc (qs:scheme-symbol-name name) *boot-overrides* :test #'string=))))
	(when override (setq value (funcall override)))
	(let ((wrapper (cdr (assoc (qs:scheme-symbol-name name) *boot-wrappers* :test #'string=))))
	  (when (and wrapper (functionp value)) (setq value (funcall wrapper value))))))
    ;; (scheme base)'s and (srfi srfi-1)'s own map and for-each, which
    ;; R7RS programs call: the same fast path
    (unless root
      (let ((wrapper (cdr (assoc (qs:scheme-symbol-name name) *boot-wrappers* :test #'string=)))
	    ;; base.scm's r7:error, exported as error
	    (error-p (string= (qs:scheme-symbol-name name) "r7:error")))
	(when (and (or wrapper error-p) (functionp value))
	  (let ((module-name (ignore-errors
			      (mapcar #'qs:scheme-symbol-name (funcall (root-value "module-name") module)))))
	    (when (and wrapper (member module-name '(("scheme" "base") ("srfi" "srfi-1")) :test #'equal))
	      (setq value (funcall wrapper value)))
	    ;; R7RS's error, which raises a non-continuable exception as the
	    ;; root's does (RAISING-PROCEDURE-P)
	    (when (and error-p (equal module-name '("scheme" "base")))
	      (setq *r7rs-error* value))))))
    ;; named after its definition, unless it's a primitive, which has its
    ;; own name ((define module-gensym gensym) doesn't rename gensym)
    (when (and (functionp value) (not (properties-of value))
	       (not (primitive-function-p value)))
      (setf (gethash value *procedure-properties*) (list (cons (ssym "name") name))))
    (if root
	(obarray-define name value)
	(funcall (root-value "module-define!") module name value))
    (when (or root (eq module (root-value "the-root-module")))
      (let ((s (qs:scheme-symbol-name name)))
	(cond ((string= s "throw") (setq *throw* value))
	      ((string= s "raise-exception") (setq *raise-exception* value)))))
    *unspecified*))

;;; ------------------------------------------------------------------
;;; Evaluation

(defun current-transformer ()
  (or (and (module-p* *current-module*)
	   (let ((tr (module-slot *current-module* +module-transformer+)))
	     (and (functionp tr) tr)))
      (root-value "macroexpand")
      #'pre-expand))

;;; A top-level form that makes no procedure runs once, straight through,
;;; and SBCL's compiler takes some 0.5 ms for even a call of a global
;;; (LilyPond evaluates a thousand such forms as it starts: quoted data,
;;; and definitions from declarations-init.ly), and 0.2 s for a list of
;;; 1,400 conses.  SBCL's interpreter runs it at once.  A form with a
;;; lambda is compiled: its procedures may run many times.

(defvar *interpret-eval* nil
  "True while the program's own eval or primitive-eval runs (and so
libguile's scm_eval, scm_primitive_eval and scm_c_eval_string): the form
is evaluated by SBCL's interpreter, as Guile's evaluator interprets what
eval is given, rather than compiled.  The procedures it makes are
interpreted too, as in Guile; a file loaded, or compile's 'value, is
still compiled.  QUASISCHEME_GUILE_EVAL=compile compiles every form.")

(defvar *eval-mode* nil "QUASISCHEME_GUILE_EVAL, read once per process: :interpret or :compile.")
#+sbcl (pushnew (lambda () (setq *eval-mode* nil)) sb-ext:*init-hooks*)

(defun call-with-interpreted-eval (thunk)
  "Call THUNK, an eval of the program's, with *INTERPRET-EVAL* as
QUASISCHEME_GUILE_EVAL says (interpreted unless it says compile)."
  (unless *eval-mode*
    (setq *eval-mode* (if (equal (uiop:getenv "QUASISCHEME_GUILE_EVAL") "compile") :compile :interpret)))
  (let ((*interpret-eval* (eq *eval-mode* :interpret)))
    (funcall thunk)))

(defvar *interpret-trivial-forms* t
  "True to evaluate a top-level form that makes no procedure with SBCL's
interpreter rather than its compiler.")

(defparameter *interpretable-heads*
  '("QUOTE" "BEGIN" "IF" "SET!" "%GUILE-REF" "%GUILE-DEFINE!" "%GUILE-SET!"
    "%GUILE-TRUE" "%GUILE-WITH-META")
  "The names of the core forms that make no procedure.")

(defun trivial-core-p (core)
  "Whether core form CORE makes no procedure: its operators are
constructs of *INTERPRETABLE-HEADS* or functions."
  (labels ((ok (x)
	     (cond ((atom x) t)
		   ((and (symbolp (car x)) (string= (symbol-name (car x)) "QUOTE")) t)
		   (t (and (let ((head (car x)))
			     (cond ((consp head) (ok head))
				   ((not (symbolp head)) nil)
				   ((member (symbol-name head) *interpretable-heads* :test #'string=) t)
				   (t (and (fboundp head) (not (macro-function head))
					   (not (special-operator-p head))))))
			   (every-ok (cdr x))))))
	   (every-ok (l)
	     (loop while (consp l) do (unless (ok (pop l)) (return-from every-ok nil)))
	     t))
    (ok core)))

(defun eval-tree-il (tree)
  (let* ((*lexicals* (make-hash-table :test 'eq))
	 (*compile-module* *current-module*)
	 (core (compile-tree-il tree))
	 (core (if (> (qsx::tree-size core) qsx::*letrec-definitions-limit*)
		   (flatten-top-level-lets core)
		   core)))
    ;; bound either way: what this form loads is its own
    (let ((sb-ext:*evaluator-mode* (if (or *interpret-eval*
					   (and *interpret-trivial-forms* (trivial-core-p core)))
				       :interpret
				       :compile)))
      ;; Guile's code checks a stack limit (call-with-stack-overflow-handler)
      (let ((qsx::*frameless-stack-checks* t))
	(if *interpret-eval*
	    ;; not HOST-EVAL's shared lambdas, which keep compiled code
	    (qsx::host-eval-1 (qsx::checked-core core))
	    (let ((qsx::*lazy-procedures* nil)) (qsx:host-eval core)))))))

;;; A big top-level form is compiled in pieces: src/psyntax.lisp hoists
;;; the definitions of a top-level letrec* (each procedure its own
;;; code object), and here the lets around it, such as psyntax-pp.scm's
;;; (let ((syntax? ...) ...) (letrec* (...) ...)), are made top-level
;;; definitions first.  Lexical names are unique in the session (~1,
;;; ~2, ...), so the definitions can't collide.

(defun flatten-top-level-lets (form)
  (labels ((kw (x name) (and (symbolp x) (string= (symbol-name x) name)))
	   (false-p (x) (and (consp x) (kw (car x) "QUOTE") (eq (cadr x) qs:false)))
	   (let-p (x)
	     (and (consp x) (consp (car x)) (kw (caar x) "LAMBDA")
		  (listp (cadar x)) (null (cdr (last (cadar x))))
		  (= (length (cddar x)) 1)
		  (= (length (cadar x)) (length (cdr x)))
		  (cadar x)
		  (notevery #'false-p (cdr x)))))
    (if (let-p form)
	`(,(core "begin")
	  ,@(mapcar (lambda (v e) (list (core "define") v e)) (cadar form) (cdr form))
	  ,(flatten-top-level-lets (caddar form)))
	form)))

(defun primitive-eval (x)
  (eval-tree-il (if (node-type x) x (funcall (current-transformer) x))))

(defun guile-eval (x module)
  (let ((*current-module* (if (module-p* module) module *current-module*)))
    (primitive-eval x)))

;;; ------------------------------------------------------------------
;;; Errors: a Lisp error in Guile code is raised as a Guile exception,
;;; in the dynamic context of the error, as libguile's own errors are.

(defun index-type-p (type)
  "Whether TYPE, a type error's expected type, is that of an index."
  (or (member type '(sb-int:index sb-kernel:index-or-minus-1))
      (and (consp type)
	   (or (eq (car type) 'mod)
	       (and (eq (car type) 'unsigned-byte) (integerp (second type)) (>= (second type) 32))
	       (and (eq (car type) 'integer) (eql (second type) 0))))))

(defun index-type-bounds (type)
  (let ((hi (cond ((and (consp type) (eq (car type) 'mod)) (1- (second type)))
		  ((and (consp type) (eq (car type) 'unsigned-byte)) (1- (ash 1 (second type))))
		  ((and (consp type) (eq (car type) 'integer))
		   (let ((h (third type))) (cond ((consp h) (1- (car h))) ((integerp h) h) (t qs:false))))
		  (t most-positive-fixnum))))
    (list 0 hi)))

(defun keyword-error-p (text)
  (or (search "Unknown &KEY argument: " text) (search "odd number of &KEY arguments" text)))

(defun keyword-error-arguments (text)
  "Guile's keyword-argument-error key and (proc message args data) for
Lisp's message TEXT about keyword arguments."
  (let ((at (search "Unknown &KEY argument: " text)))
    (if at
	(let ((key (string-trim " " (subseq text (+ at 23)))))
	  (values (ssym "keyword-argument-error")
		  (list qs:false "Unrecognized keyword" '()
			(list (if (and (plusp (length key)) (char= (char key 0) #\:))
				  (intern (string-upcase (subseq key 1)) "KEYWORD")
				  (ssym (string-downcase (subseq key (1+ (or (position #\: key :from-end t) -1))))))))))
	(values (ssym "keyword-argument-error")
		(list qs:false "Keyword argument has no value" '() qs:false)))))

(defun apply-type-error-p (c)
  "Whether type error C is that of calling what isn't a function."
  (equal (type-error-expected-type c) '(or function symbol)))

(defun condition-throw-arguments (c)
  "The key and throw arguments for Lisp condition C."
  ;; a call with the wrong number of arguments in code SBCL's interpreter
  ;; runs (*INTERPRET-EVAL*): sb-eval's own condition, "Too many
  ;; arguments in (1 2) to satisfy lambda list (A)"
  (let ((type (find-symbol "INTERPRETED-PROGRAM-ERROR" "SB-EVAL")))
    (when (and type (typep c type) (search "arguments in" (princ-to-string c)))
      (return-from condition-throw-arguments
	(values (ssym "wrong-number-of-args")
		(list qs:false "Wrong number of arguments (~A)"
		      (list (remove #\Newline (princ-to-string c))) qs:false)))))
  (flet ((message (key subr message args)
	   (values (ssym key) (list subr message args qs:false))))
    (typecase c
      (guile-throw (values (guile-throw-key c) (guile-throw-args c)))
      ;; applying what isn't a procedure: Lisp's FUNCALL of a symbol (#t
      ;; is T) or of anything else
      (undefined-function
       (message "wrong-type-arg" qs:false "Wrong type to apply: ~S" (list (cell-error-name c))))
      ((and type-error (satisfies apply-type-error-p))
       (message "wrong-type-arg" qs:false "Wrong type to apply: ~S" (list (type-error-datum c))))
      ;; the inline checks that name their procedure (qs:the-who), as libguile words them
      ((and type-error (satisfies qs:condition-who))
       (let* ((who (qs:condition-who c)) (v (type-error-datum c))
	      (what (case (type-error-expected-type c)
		      (cons "pair") (simple-vector "vector") (string "string") (t "object"))))
	 (values (ssym "wrong-type-arg")
		 (if (member who '("car" "cdr" "vector-ref" "vector-set!" "vector-length"
				   "string-ref" "string-length")
			     :test #'string=)
		     (list who (format nil "Wrong type argument in position 1 (expecting ~A): ~~S" what)
			   (list v) (list v))
		     ;; cadr and the other compositions
		     (list who "Wrong type (expecting ~A): ~S" (list what v) (list v))))))
      (type-error
       (if (index-type-p (type-error-expected-type c))
	   ;; a negative or huge index: Guile's arguments are the bounds and the index
	   (message "out-of-range" qs:false "Value out of range ~S to ~S: ~S"
		    (append (index-type-bounds (type-error-expected-type c))
			    (list (type-error-datum c))))
	   (message "wrong-type-arg" qs:false "Wrong type argument: ~S"
		    (list (type-error-datum c)))))
      (division-by-zero (message "numerical-overflow" qs:false "Numerical overflow" '()))
      ;; a failed system call, as libguile's are: system-error with its errno
      (sb-posix:syscall-error
       (let ((errno (sb-posix:syscall-errno c)))
	 (values (ssym "system-error")
		 (list (let ((name (sb-posix::syscall-name c)))
			 (string-downcase (if (symbolp name) (symbol-name name) (princ-to-string name))))
		       "~A" (list (sb-int:strerror errno)) (list errno)))))
      (sb-int:simple-program-error
       (let ((text (princ-to-string c)))
	 (cond
	   ((keyword-error-p text) (keyword-error-arguments text))
	   ((search "number of arguments" text)
	    (message "wrong-number-of-args" qs:false "Wrong number of arguments (~A)" (list text)))
	   (t (message "wrong-number-of-args" qs:false "~A" (list text))))))
      (t (let ((text (remove #\Newline (princ-to-string c))))
	   (cond
	     ((keyword-error-p text) (keyword-error-arguments text))
	     ((search "no prompt with tag" text)
	      (message "misc-error" qs:false "Abort to unknown prompt" '()))
	     ((search "out of range" text)
	      (message "out-of-range" qs:false "Value out of range: ~A" (list text)))
	     ((some (lambda (pattern) (search pattern text))
		     ;; the type errors of Quasischeme's own libraries
		     '("isn't a pair" ": not a " ": not an " "neither char-set" "not predicate, char or char-set"
		       "bad argument" "Non-string value"))
	      (message "wrong-type-arg" qs:false "Wrong type argument: ~A" (list text)))
	     (t (message "misc-error" qs:false "~A" (list text)))))))))

(defvar *trace-lisp-errors* nil "Print a backtrace of each Lisp error raised in Guile code.")

(defun lisp-error->guile (c)
  (when (and *trace-lisp-errors* (not (typep c 'guile-throw)))
    (format *trace-output* "~&;; Lisp error: ~A~%" c)
    (sb-debug:print-backtrace :count 25 :stream *trace-output*))
  (when (and *throw* (not (typep c 'guile-throw)))
    (multiple-value-bind (key args) (condition-throw-arguments c)
      (handler-bind ((error #'lisp-error->guile))
	(call-throw key args)))))

(defmacro with-guile-errors (&body body)
  "Run BODY as Guile code: Lisp errors raised as Guile exceptions, and
inside one continuation base (src/continuations.lisp), so that the
forms it evaluates see the prompts (catch, with-exception-handler)
set up around them.  Floating-point traps are off, so that overflow
gives an infinity and 0.0/0.0 a NaN, as in Guile."
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
     (handler-bind ((error #'lisp-error->guile))
       (call-with-guile-ports
	(lambda () (qsx::call-with-continuation-base (lambda () ,@body)))))))

;;; ------------------------------------------------------------------
;;; Loading

(defvar *guile-source-directory* nil "Where Guile's Scheme sources are.")

(defun guile-build-info ()
  "%guile-build-info's alist: the directories of the Guile whose sources
these are (DIR/share/guile/3.0/), which (ice-9 slib) and others look in."
  (let* ((dir (ignore-errors (namestring (or *guile-source-directory* (find-guile-sources)))))
	 (share (and dir (search "/guile/3.0/" dir) (subseq dir 0 (search "/guile/3.0/" dir))))
	 ;; sources in no installation (GUILE_SOURCE_DIR): Guile's own default
	 (prefix (if (and share (search "/share" share :from-end t))
		     (subseq share 0 (search "/share" share :from-end t))
		     "/usr/local"))
	 (share (or share "/usr/local/share"))
	 ;; Debian's is lib/x86_64-linux-gnu, or the like
	 (lib (or (loop for dir in (cons (format nil "~A/lib/" prefix)
					 (ignore-errors
					  (mapcar #'uiop:native-namestring
						  (uiop:subdirectories (uiop:parse-native-namestring
									(format nil "~A/lib/" prefix))))))
			when (uiop:directory-exists-p (uiop:parse-native-namestring (format nil "~Aguile/3.0/" dir)))
			  return (string-right-trim "/" dir))
		  (format nil "~A/lib" prefix))))
    (loop for (k . v) in `(("prefix" . ,prefix) ("datadir" . ,share) ("pkgdatadir" . ,(format nil "~A/guile" share))
			   ("libdir" . ,lib) ("bindir" . ,(format nil "~A/bin" prefix))
			   ;; guile-procedures.txt, the primitives' documentation
			   ("pkglibdir" . ,(format nil "~A/guile" lib))
			   ("ccachedir" . ,(format nil "~A/guile/3.0/ccache" lib))
			   ("includedir" . ,(format nil "~A/include" prefix))
			   ("pkgincludedir" . ,(format nil "~A/include/guile" prefix))
			   ;; where (system foreign-library) looks for a library
			   ("extensiondir" . ,(format nil "~A/guile/3.0/extensions" lib))
			   ("guileversion" . "3.0.11") ("effective-version" . "3.0"))
	  collect (cons (ssym k) v))))

(defun find-guile-sources ()
  (let ((env (uiop:getenv "GUILE_SOURCE_DIR")))
    (or (and env (probe-file (uiop:ensure-directory-pathname env)))
	(let ((dir (ignore-errors
		    (string-trim '(#\Newline #\Space)
				 (uiop:run-program '("guile" "-c" "(display (%package-data-dir))")
						   :output :string :ignore-error-status t)))))
	  (and dir (plusp (length dir))
	       (probe-file (format nil "~A/3.0/ice-9/boot-9.scm" dir))
	       (uiop:ensure-directory-pathname (format nil "~A/3.0" dir))))
	(loop for d in '("/opt/homebrew/share/guile/3.0/" "/usr/local/share/guile/3.0/"
			 "/usr/share/guile/3.0/")
	      when (probe-file (merge-pathnames "ice-9/boot-9.scm" d)) return (pathname d))
	(error "Guile's Scheme sources weren't found: set GUILE_SOURCE_DIR to the directory with ice-9/boot-9.scm"))))

(defun our-modules-directory ()
  (qs::installed-file "src/guile/modules/"))

(defvar *bundled-load-directory* nil
  "The bundled modules directory installed in Guile's %load-path.")

(defun relocate-bundled-load-path ()
  (when *bundled-load-directory*
    (let ((directory (uiop:native-namestring (our-modules-directory))))
      (unless (equal directory *bundled-load-directory*)
        (let ((variable (obarray-variable (ssym "%load-path"))))
          (when (and variable (listp (gvariable-value variable)))
            (setf (gvariable-value variable)
                  (substitute directory *bundled-load-directory*
                              (gvariable-value variable) :test #'equal))))
        (setf *bundled-load-directory* directory)))))

(declaim (ftype function vm-settings-from-environment)) ; vm-jit.lisp

(defvar *fallback-path* nil "GUILE-FALLBACK-PATH's answer, this process's.")

;;; GUILE_LOAD_PATH and GUILE_LOAD_COMPILED_PATH, as libguile reads them
;;; when it starts: their directories (colon-separated) go before
;;; %load-path's and %load-compiled-path's.  %load-compiled-path also has
;;; the module cache's directory (cache.lisp), as Guile's has its ccache:
;;; programs expect it not to be empty (Guix's (guix describe)).  The VM's
;;; settings are read again too (vm-jit.lisp).  Called when a program
;;; starts, not when the image is built (contrib/cli/cli.lisp).
(defun add-environment-load-path ()
  (vm-settings-from-environment)
  (let ((trace (uiop:getenv "QUASISCHEME_GUILE_TRACE_THROWS")))
    ;; [backtrace][:KEY,...]: "1", "backtrace", "system-error",
    ;; "backtrace:system-error,wrong-type-arg"
    (when (and trace (plusp (length trace)))
      (let* ((colon (position #\: trace))
	     (mode (if colon (subseq trace 0 colon) trace))
	     (keys (if colon (subseq trace (1+ colon)) "")))
	(unless (or colon (string-equal mode "backtrace") (every #'digit-char-p mode))
	  (setq keys mode mode ""))
	(setq *trace-throws* (if (string-equal mode "backtrace") :backtrace t)
	      *trace-throw-keys* (mapcar #'ssym (remove "" (uiop:split-string keys :separator ",")
							:test #'string=))))))
  (flet ((prepend (variable-name env-name &optional default)
	   (let ((dirs (remove "" (uiop:split-string (or (uiop:getenv env-name) "") :separator ":")
			       :test #'string=))
		 (v (obarray-variable (ssym variable-name))))
	     (when v
	       (let ((old (let ((x (gvariable-value v))) (if (listp x) x '()))))
		 (when (and default (null old)) (setq old (list default)))
		 (setf (gvariable-value v)
		       (append dirs (remove-if (lambda (d) (member d dirs :test #'equal)) old))))))))
    (prepend "%load-path" "GUILE_LOAD_PATH")
    (prepend "%load-compiled-path" "GUILE_LOAD_COMPILED_PATH"
	     (string-right-trim "/" (namestring (guile-cache-directory)))))
  ;; QUASISCHEME_GUILE_GO=user: files Guile has auto-compiled are found
  ;; where it put them, by boot-9's load as by modules' loading
  (setq *fallback-path* nil)
  (let ((v (obarray-variable (ssym "%compile-fallback-path"))))
    (when v
      (setf (gvariable-value v)
	    (or (and (member :user (go-modules)) (guile-fallback-path)) qs:false)))))

(defun load-path ()
  (let ((v (obarray-variable (ssym "%load-path"))))
    (if v (gvariable-value v) '())))

(defun load-extensions (filename)
  "What to try after FILENAME: %load-extensions, which -x adds to, or
nothing if it ends in one of them."
  (let* ((v (obarray-variable (ssym "%load-extensions")))
	 (extensions (or (and v (remove-if-not #'stringp (gvariable-value v))) '(".scm" ""))))
    (if (some (lambda (e) (and (plusp (length e)) (uiop:string-suffix-p filename e))) extensions)
	'("")
	extensions)))

(defun search-load-path (filename &optional (extensions (load-extensions filename)))
  (let ((name (uiop:parse-native-namestring filename)))
    (if (uiop:absolute-pathname-p name)
        (and (probe-file name) name)
        (loop for dir in (load-path)
              thereis (loop for ext in extensions
                            for path = (uiop:parse-native-namestring
                                        (format nil "~A/~A~A" (string-right-trim "/" dir) filename ext))
                            when (uiop:file-exists-p path) return path)))))

(defvar *current-load-file* nil)
(defvar *current-reader* (make-fluid* qs:false) "Guile's current-reader fluid.")

(defvar *trace-loads* nil)

(defvar *cache-ready* nil "Set once Guile has booted (cache.lisp).")
(defvar *cacheable-load* nil
  "True in PRIMITIVE-LOAD of a module from the load path, or of the script
LOAD-FILE runs, or of a file given to load, which are cached (as guile
auto-compiles them); one given to primitive-load is evaluated as read, as
Guile's evaluator does.  :SCRIPT or :LOAD for the latter two.")
(defvar *auto-compile* nil
  "Is a file given to load compiled into the cache?  The command line says
so, unless --no-auto-compile or GUILE_AUTO_COMPILE=0 does otherwise.")
(defvar *vicinity-load* nil
  ":LOAD in load-in-vicinity (load), or :SCRIPT for the command line's
script, till it calls primitive-load.")

(defun top-level-form-start (text i)
  "The index in TEXT, from I, past whitespace and line comments."
  (loop
    (cond ((>= i (length text)) (return i))
	  ((member (char text i) '(#\Space #\Tab #\Newline #\Return #\Page)) (incf i))
	  ((char= (char text i) #\;)
	   (setq i (or (position #\Newline text :start i) (length text))))
	  (t (return i)))))

(defvar *load-text* nil
  "While a file's forms are read: (stream text filename line-starts), so
that the reader records where in it each datum is (record-source).")

(defun line-starts (text)
  "The index each line of TEXT starts at."
  (let ((starts (make-array 64 :adjustable t :fill-pointer 0)))
    (vector-push-extend 0 starts)
    (loop for i from 0 below (length text)
	  when (char= (char text i) #\Newline) do (vector-push-extend (1+ i) starts))
    starts))

(defun text-line-column (starts offset)
  "The line (from 0) and column OFFSET is at, by STARTS (LINE-STARTS)."
  (let ((lo 0) (hi (1- (length starts))))
    (loop while (< lo hi)
	  do (let ((mid (ceiling (+ lo hi) 2)))
	       (if (<= (aref starts mid) offset) (setq lo mid) (setq hi (1- mid)))))
    (values lo (- offset (aref starts lo)))))

(defun map-load-forms (function filename text &optional (position 0) (scanned 0) (line 0) (line-start 0))
  "Read the forms of TEXT, FILENAME's, from POSITION, and call FUNCTION on
each, once the one before returned, with the position after it, SCANNED,
LINE and LINE-START: LINE and LINE-START are where SCANNED, before
POSITION, is."
  (let* ((stream (make-string-input-stream text))
	 (*load-text* (list stream text filename (line-starts text))))
    (file-position stream position)
    (loop for start = (top-level-form-start text (file-position stream))
	  for form = (progn
		       ;; the line and column the form starts at
		       (loop for i from scanned below start
			     when (char= (char text i) #\Newline)
			       do (incf line) (setq line-start (1+ i)))
		       (setq scanned start)
		       (let ((reader (fluid-value *current-reader*)))
			 (if (functionp reader) (funcall reader stream) (guile-read stream))))
	  until (eq form qs:eof-object)
	  do (when (and (consp form) (not (source-properties-of form)))
	       ;; as Guile's reader records them: define-module takes the
	       ;; module's file name from them
	       (setf (source-properties-of form)
		     (list (cons (ssym "filename") filename) (cons (ssym "line") line)
			   (cons (ssym "column") (- start line-start)))))
	     (funcall function form (file-position stream) start line line-start))))

(defun load-forms (filename text position scanned line line-start kept value)
  "Read and evaluate the forms of TEXT, FILENAME's, from POSITION; LINE and
LINE-START are where SCANNED, before POSITION, is.  The last form's value.
Each form is evaluated in a frame that goes on with the rest of the file,
so that a continuation captured in it, re-entered, does (as Guile's
primitive-load, written in Scheme, does)."
  (map-load-forms
   (lambda (form position start line line-start)
     (when *trace-loads*
       (let ((text (with-output-to-string (s) (guile-write form s))))
	 (format *trace-output* "~&;;   ~A~%" (subseq text 0 (min 100 (length text))))))
     (when kept
       (note-last-form kept (= (top-level-form-start text position) (length text))))
     (setq value
	   (let ((frame (vector :resume nil 'continue-load filename text position
				start line line-start)))
	     (declare (dynamic-extent frame))
	     (qsx::with-frame (frame)
	       (eval-load-form form kept text position filename)))))
   filename text position scanned line line-start)
  value)

;;; A module's procedures are defined before its other forms run, as in
;;; Guile, whose module is declarative: its definitions a letrec*, the
;;; procedures in it bound first.  Here a file's forms run in order, so a
;;; form that refers to a procedure the file (or a file it includes)
;;; defines further on fails as unbound; then that definition is made,
;;; and the form run again.

(defun eval-load-form (form kept text position filename)
  (let ((done '()) (module *current-module*))
    (flet ((run (x) (if kept (eval-keeping x kept) (primitive-eval x))))
      (loop
	(let ((definition
		(catch 'hoist
		  (let ((*unbound-variable-hook*
			  (lambda (name in)
			    ;; a top-level variable of the module the form is in
			    (when (and (eq in module) (not (member name done)))
			      (let ((d (later-procedure-definition name text position filename)))
				(when d
				  (push name done)
				  (throw 'hoist (list d))))))))
		    (return-from eval-load-form (run form))))))
	  ;; the definition, made outside the form's dynamic extent; then the
	  ;; form again
	  (run (first definition)))))))

(defun later-procedure-definition (name text position filename)
  "The definition of NAME as a procedure in TEXT after POSITION, or in a
file it includes, in the same module: or NIL."
  (labels ((kw (x s) (and (qs:scheme-symbol-p x) (string= (qs:scheme-symbol-name x) s)))
	   (procedure-definition-p (f)
	     (and (consp f) (consp (cdr f))
		  (or (and (or (kw (car f) "define") (kw (car f) "define*") (kw (car f) "define-inlinable"))
			   (consp (second f)) (eq (car (second f)) name))
		      (and (kw (car f) "define") (eq (second f) name) (consp (cddr f)) (consp (third f))
			   (some (lambda (k) (kw (car (third f)) k)) '("lambda" "lambda*" "case-lambda"))))))
	   (included-file (f)
	     (and (consp f) (consp (cdr f)) (stringp (second f))
		  (cond ((kw (car f) "include-from-path") (search-load-path (second f)))
			((kw (car f) "include")
			 (namestring (merge-pathnames (second f) (directory-namestring filename)))))))
	   (scan (forms)
	     (dolist (f forms)
	       ;; another module's forms follow
	       (when (and (consp f) (kw (car f) "define-module")) (return nil))
	       (cond ((procedure-definition-p f) (return f))
		     ((included-file f)
		      (let ((found (scan (read-file-forms (included-file f)))))
			(when found (return found))))))))
    (scan (read-text-forms text position))))

(defun read-text-forms (text position)
  "The forms of TEXT from POSITION, as far as they read."
  (let ((stream (make-string-input-stream text position)))
    (loop for form = (handler-case (guile-read stream) (error () qs:eof-object))
	  until (eq form qs:eof-object)
	  collect form)))

(defun read-file-forms (path)
  (and path (probe-file path)
       (read-text-forms (uiop:read-file-string path) 0)))

(defun continue-load (value filename text position scanned line line-start)
  "Go on loading FILENAME after a form that returned VALUE (a re-entered
continuation captured in it)."
  (let ((*current-load-file* filename) (*guile-fold-case* nil) (*curly-infix* nil) (*bracket-lists* nil))
    (load-forms filename text position scanned line line-start nil value)))

(defun regular-file-p (filename)
  "False of a pipe, say (guile <(echo ...)): what it holds is there once."
  (let ((stat (ignore-errors (sb-posix:stat (uiop:native-namestring filename)))))
    (and stat (sb-posix:s-isreg (sb-posix:stat-mode stat)))))

(defun latin-1-text (octets start end)
  (map 'string #'code-char (subseq octets start end)))

(defun file-text (filename)
  "What FILENAME holds, in the encoding its coding: comment names, as Guile
reads it, else UTF-8.  It's opened only once."
  (let ((bytes (with-open-file (in filename :element-type '(unsigned-byte 8))
		 (let* ((buffer (make-octets (max 4096 (1+ (file-length in)))))
			(end 0))
		   (loop (let ((n (read-sequence buffer in :start end)))
			   (when (< n (length buffer)) (return (subseq buffer 0 n)))
			   (setq end n buffer (replace (make-octets (* 2 n)) buffer))))))))
    (sb-ext:octets-to-string
     bytes :external-format
     (let ((coding (scan-for-coding (latin-1-text bytes 0 (min 1024 (length bytes))))))
       (or (and coding (external-format-of coding)) :utf-8)))))

(defun primitive-load (filename)
  "Load FILENAME: from its compiled fasl if the cache has one (cache.lisp),
otherwise form by form, each compiled into the cache as it runs."
  (when *trace-loads* (format *trace-output* "~&;; loading ~A~%" filename))
  (let* ((*interpret-eval* nil)		; compiled, even from an eval
	 (fasl (and *cacheable-load* (guile-cache-p)
		    (regular-file-p filename)
		    ;; a reader of the program's own isn't in the key
		    (not (functionp (fluid-value *current-reader*)))
		    (cache-fasl filename *cacheable-load*)))
	 (value *unspecified*)		; the last form's, as Guile's primitive-load returns
	 (kind *cacheable-load*)
	 (*cacheable-load* nil)
	 (*current-load-file* filename)
	 (*guile-fold-case* nil)
	 (*curly-infix* nil)
	 (*bracket-lists* nil))
    (prog1
     (if (and fasl (load-cached filename fasl))
      *unspecified*
      (let ((kept (and fasl (make-incremental-cache filename)))
	    (done nil))
	(unwind-protect
	     (progn
	       ;; its definitions compiled together, if they can be (units.lisp)
	       (let ((text (file-text filename)))
		 (multiple-value-bind (last loaded) (and kind *cache-ready* (load-as-unit filename text kept kind))
		   (setq value (if loaded last (load-forms filename text 0 0 0 0 kept *unspecified*)))))
	       (setq done t))
	  ;; the chunks: the file's fasl if it loaded, gone either way.  A
	  ;; script that ends in (exit) never does, but is all there.
	  (when kept
	    (finish-incremental-cache kept (and (or done (cache-complete-p kept)) fasl))))
	value))
      ;; its gensyms and the like are garbage now, unless kept
      (qs::maybe-sweep-symbols))))

;;; How Guile's compiler runs, for (compile x #:to 'value) and the like
;;; (src/guile/modules/language/tree-il/spec.scm):
;;;
;;;   :native     Tree-IL goes straight to native code, compiled by the
;;;               host; Guile's own compiler (CPS, its passes, the
;;;               assembler) isn't loaded at all.
;;;   :vm         Guile's compiler compiles to bytecode, which the VM runs
;;;               (vm.lisp), as in Guile; the compiler itself is the
;;;               installed Guile's compiled .go files, run on the VM, so
;;;               nothing of it is compiled here.
;;;   :vm-source  likewise, but the compiler is loaded from its Scheme
;;;               sources, compiled natively (and cached) like any module.
;;;
;;; QUASISCHEME_GUILE_COMPILER=native|vm|vm-source chooses; so does
;;; setting *GUILE-COMPILER* before Guile's compiler is first used.

(defvar *guile-compiler* nil
  "How Guile's compiler runs: :native, :vm or :vm-source (see above);
NIL for QUASISCHEME_GUILE_COMPILER's choice, else :native.")

(defun guile-compiler ()
  (or *guile-compiler*
      (let ((env (uiop:getenv "QUASISCHEME_GUILE_COMPILER")))
	(cond ((member env '("vm") :test #'equal) :vm)
	      ((member env '("vm-source") :test #'equal) :vm-source)
	      ((member env '("native" "lisp") :test #'equal) :native)
	      ;; the older switch: QUASISCHEME_GUILE_COMPILE_VALUE=lisp
	      ((equal (uiop:getenv "QUASISCHEME_GUILE_COMPILE_VALUE") "lisp") :native)
	      (t :native)))))

(defun compiler-module-file-p (name)
  "Is NAME (\"language/cps/dce\") a file of Guile's compiler: what :vm
loads from the installed Guile's .go files?"
  (let ((name (if (and (> (length name) 4) (string= ".scm" name :start2 (- (length name) 4)))
		  (subseq name 0 (- (length name) 4))
		  name)))
    (and (or (and (> (length name) 9) (string= "language/" name :end2 9))
	     (member name '("system/vm/assembler" "system/vm/linker" "system/base/optimize"
			    "system/vm/disassembler")
		     :test #'string=))
	 name)))

(defun go-modules ()
  "What loads from compiled .go files, on the VM, rather than from its
source, natively: QUASISCHEME_GUILE_GO, words separated by commas.
`guile': Guile's own modules, from the installed Guile's .go files;
`user': any other module or file that has a .go file at least as new as
its source, in a directory of %load-compiled-path or in Guile's own cache
of auto-compiled files (~/.cache/guile/ccache/...), where guile would
find it (LOAD-USER-COMPILED); `all' (or `1'): both.  A list of :guile
and :user.  Guile's compiler loads from the installed .go files when the
:vm compiler runs it, whatever this says."
  (let ((words (uiop:split-string (or (uiop:getenv "QUASISCHEME_GUILE_GO") "") :separator ",")))
    (remove-duplicates
     (loop for word in words
	   append (cond ((member word '("all" "1") :test #'string-equal) (list :guile :user))
			((string-equal word "guile") (list :guile))
			((string-equal word "user") (list :user)))))))

(defun guile-own-file-p (path)
  (search (namestring *guile-source-directory*) (namestring path)))

(defun module-file-name (name)
  (if (and (> (length name) 4) (string= ".scm" name :start2 (- (length name) 4)))
      (subseq name 0 (- (length name) 4))
      name))

(defun load-installed-compiled (name path)
  "Load Guile's module NAME from the installed Guile's .go file on the
VM, if GO-MODULES says it should, there is one, and PATH (where the
source was found) is Guile's own, not one of src/guile/modules/'s
replacements.  True if it did."
  (let ((module (cond ((and *cache-ready*	; booted: boot-9 itself is ours
			    (member :guile (go-modules)) (not (uiop:absolute-pathname-p name))
			    (guile-own-file-p path))
		       (module-file-name name))
		      ((eq (guile-compiler) :vm) (compiler-module-file-p name)))))
    (when (and module (not (search "src/guile/modules/" (namestring path))))
      (let ((go (ignore-errors (funcall 'installed-go-file module))))
	(when (and go (probe-file go))
	  (when *trace-loads* (format *trace-output* "~&;; loading ~A on the VM~%" go))
	  (funcall (funcall 'load-go-file go))
	  t)))))

(defun fresh-compiled-file (name path)
  "A .go file of the module file NAME (\"demo/fib\"), whose source is at
PATH, at least as new as PATH, where Guile looks: NAME.go in a directory
of %load-compiled-path, then PATH's own in %compile-fallback-path, where
Guile's auto-compilation writes it (the source's canonical name with
.go after it).  NIL if there is none."
  (let ((source-date (file-write-date path)))
    (flet ((fresh (go)
	     (let ((date (and (probe-file go) (file-write-date go))))
	       (and date source-date (>= date source-date) go))))
      (or (and (not (uiop:absolute-pathname-p name))
	       (let ((dirs (root-value "%load-compiled-path")))
		 (loop for dir in (if (listp dirs) dirs '())
		       thereis (and (stringp dir)
				    (fresh (format nil "~A/~A.go" (string-right-trim "/" dir)
						   (module-file-name name)))))))
	  (let ((fallback (root-value "%compile-fallback-path")))
	    (and (stringp fallback)
		 (fresh (concatenate 'string fallback (namestring (truename path)) ".go"))))))))

(defun load-user-compiled (name path)
  "Load the module file NAME, found at PATH, on the VM from a .go file of
it (FRESH-COMPILED-FILE), if GO-MODULES has :user, PATH isn't Guile's own
nor one of src/guile/modules/'s, and there is one.  True if it did."
  (when (and *cache-ready* (member :user (go-modules))
	     (not (guile-own-file-p path))
	     (not (search "src/guile/modules/" (namestring path))))
    (let ((go (fresh-compiled-file name path)))
      (when go
	(when *trace-loads* (format *trace-output* "~&;; loading ~A on the VM~%" go))
	(funcall (funcall 'load-go-file go))
	t))))

(defun guile-fallback-path ()
  "The installed Guile's %compile-fallback-path, where it auto-compiles
files to (under XDG_CACHE_HOME, or ~/.cache), asked of it once: its name
holds Guile's version and its bytecode's."
  (or *fallback-path*
      (setq *fallback-path*
	    (let ((text (ignore-errors
			 (uiop:run-program '("guile" "-c" "(display %compile-fallback-path)")
					   :output :string :error-output nil :ignore-error-status t))))
	      (and text (plusp (length text)) (char= (char text 0) #\/) text)))))

(defun primitive-load-path (name &optional (exception-on-not-found qs:true))
  (multiple-value-prog1 (primitive-load-path-1 name exception-on-not-found)
    (when (equal name "system/vm/program") (name-lisp-code-addresses))))

(defun primitive-load-path-1 (name exception-on-not-found)
  (let ((path (search-load-path name)))
    (cond ((and path (or (load-installed-compiled name path) (load-user-compiled name path)))
	   *unspecified*)
	  (path (let ((*cacheable-load* t)) (primitive-load (namestring path))))
	  ;; a thunk to call instead of the error
	  ((functionp exception-on-not-found) (funcall exception-on-not-found))
	  ((truthy exception-on-not-found)
	   (guile-error (ssym "misc-error") "primitive-load-path"
			"Unable to find file ~S in load path" (list name)))
	  (t qs:false))))

;;; ------------------------------------------------------------------
;;; The root module's bindings

(defparameter *not-aliased*
  '("raise" "sort" "sort!" "format" "simple-format" "eval" "gensym" "random"
    "string-for-each" "string-map" "read" "delete" "delete!" "string-index"
    "string-rindex" "make-hash-table" "hash-table?" "hash-ref" "hash-set!" "hash-remove!"
    "string-split" "string-join" "list-index" "write" "display" "1+" "1-"
    "string-copy!" "vector-copy!" "string-fill!" "vector-fill!" "copy-file"
    "keyword?" "symbol->keyword" "keyword->symbol" "make-struct" "dynamic-wind"
    "call-with-prompt" "abort-to-prompt" "abort-to-prompt*" "error" "exit" "load")
  "Root primitives Quasischeme has a procedure of the same name for, but
not with Guile's behaviour.")

(defun root-primitive-names ()
  (with-open-file (in (qs::installed-file "src/guile/root-primitives.txt"))
    (loop for line = (read-line in nil) while line
	  unless (zerop (length line)) collect line)))

(defun host-bound-p (name)
  (let ((loc (ignore-errors (qsx:location (ssym name)))))
    (and loc (boundp loc))))

(defun install-root-bindings ()
  (setq *obarray* (make-ghash) *current-module* qs:false *throw* nil *raise-exception* nil)
  ;; Quasischeme's own procedures, where they are Guile's
  (dolist (name (root-primitive-names))
    (when (and (not (member name *not-aliased* :test #'string=))
	       (host-bound-p name))
      (let ((f (qsx:host-ref name)))
	(obarray-define (ssym name) f)
	;; (srfi srfi-1)'s (define first car) names nothing
	(when (and (functionp f) (not (primitive-function-p f)))
	  (setf (gethash f *primitive-functions*) t)))))
  (obarray-define (ssym "call/cc") (call/cc-value))
  (obarray-define (ssym "call-with-current-continuation") (call/cc-value))
  (obarray-define (ssym "call-with-values") (call-with-values-value))
  (obarray-define (ssym "dynamic-wind") (dynamic-wind-value))
  ;; the ones written for Guile (src/guile/runtime.lisp)
  (install-library-bindings)
  (maphash (lambda (name f) (obarray-define (ssym name) f)) *guile-primitives*)
  (install-port-root-bindings)
  (install-regex-root-bindings)
  (install-root-variables)
  (wrap-string-mutators))

;;; Root primitives that are SRFI 13's and SRFI 14's, as in Guile, taken
;;; from Quasischeme's (srfi 13) and (srfi 14).

(defparameter *library-bindings*
  '(("(srfi 13)" "string-null?" "string-tabulate" "reverse-list->string" "string-join"
     "substring/shared" "string-take" "string-take-right" "string-drop" "string-drop-right"
     "string-pad" "string-pad-right" "string-trim" "string-trim-right" "string-trim-both"
     "string-compare" "string-compare-ci" "string=" "string<>" "string<" "string>" "string<="
     "string>=" "string-ci=" "string-ci<>" "string-ci<" "string-ci>" "string-ci<=" "string-ci>="
     "string-hash" "string-hash-ci" "string-prefix-length" "string-suffix-length"
     "string-prefix-length-ci" "string-suffix-length-ci" "string-prefix?" "string-suffix?"
     "string-prefix-ci?" "string-suffix-ci?" "string-index" "string-index-right" "string-skip"
     "string-skip-right" "string-count" "string-contains" "string-contains-ci"
     "string-titlecase!" "string-reverse" "string-reverse!"
     "string-concatenate" "string-concatenate/shared" "string-concatenate-reverse"
     "string-concatenate-reverse/shared" "string-fold" "string-fold-right" "string-unfold"
     "string-unfold-right" "string-for-each" "string-map" "string-map!" "string-for-each-index"
     "string-replace" "string-tokenize" "string-filter" "string-delete" "xsubstring"
     "string-xcopy!")
    ("(srfi 14)" "char-set?" "char-set=" "char-set<=" "char-set-hash" "char-set-cursor"
     "char-set-ref" "char-set-cursor-next" "end-of-char-set?" "char-set-fold" "char-set-unfold"
     "char-set-unfold!" "char-set-for-each" "char-set-map" "char-set-copy" "char-set"
     "list->char-set" "string->char-set" "list->char-set!" "string->char-set!" "char-set-filter"
     "ucs-range->char-set" "->char-set" "char-set-filter!" "ucs-range->char-set!"
     "char-set->list" "char-set->string" "char-set-size" "char-set-count" "char-set-contains?"
     "char-set-every" "char-set-any" "char-set-adjoin" "char-set-delete" "char-set-adjoin!"
     "char-set-delete!" "char-set-complement" "char-set-union" "char-set-intersection"
     "char-set-complement!" "char-set-union!" "char-set-intersection!" "char-set-difference"
     "char-set-xor" "char-set-diff+intersection" "char-set-difference!" "char-set-xor!"
     "char-set-diff+intersection!" "char-set:lower-case" "char-set:upper-case"
     "char-set:title-case" "char-set:letter" "char-set:digit" "char-set:letter+digit"
     "char-set:graphic" "char-set:printing" "char-set:whitespace" "char-set:iso-control"
     "char-set:punctuation" "char-set:symbol" "char-set:hex-digit" "char-set:blank"
     "char-set:ascii" "char-set:empty" "char-set:full"))
  "(library name ...): root bindings that are these libraries' own.")

(defvar *library-values* (make-hash-table :test 'equal))

(defun library-values (library names)
  "The values of NAMES (strings) in LIBRARY (text, as R7RS names it)."
  (qs-r7rs::eval-forms
   (list (qs-r7rs::read-scheme (format nil "(import (only (scheme base) list) (only ~A ~{~A ~}))" library names))
	 (cons (ssym "list") (mapcar #'ssym names)))))

(defun library-value (library name)
  (or (gethash (cons library name) *library-values*)
      (setf (gethash (cons library name) *library-values*)
	    (car (library-values library (list name))))))

(defun install-library-bindings ()
  (loop for (library . names) in *library-bindings*
	do (loop for name in names
		 for value in (library-values library names)
		 do (setf (gethash (cons library name) *library-values*) value)
		    (obarray-define (ssym name) value))))

(defun install-root-variables ()
  (flet ((def (name value) (obarray-define (ssym name) value)))
    ;; libguile's: every assigned code point (no unassigned ones, no surrogates)
    (let ((list->char-set (gethash (cons "(srfi 14)" "list->char-set") *library-values*)))
      (when list->char-set
	(def "char-set:designated"
	  (funcall list->char-set
		   (loop for i below char-code-limit
			 for c = (code-char i)
			 when (and c (not (member (sb-unicode:general-category c) '(:cn :cs))))
			   collect c)))))
    (def "%expanded-vtables" *expanded-vtables*)
    (def "<standard-vtable>" *standard-vtable*)
    (def "<applicable-struct-vtable>" *applicable-struct-vtable*)
    (def "<applicable-struct-with-setter-vtable>" *applicable-struct-with-setter-vtable*)
    (def "standard-vtable-fields" *standard-vtable-fields*)
    (def "vtable-offset-user" +vtable-offset-user+)
    (def "vtable-index-layout" +vtable-index-layout+)
    (def "vtable-index-printer" +vtable-index-printer+)
    (def "vtable-index-size" +vtable-index-size+)
    (def "most-positive-fixnum" +guile-fixnum-max+)	; Guile's, narrower than SBCL's
    (def "most-negative-fixnum" (- -1 +guile-fixnum-max+))
    (def "*unspecified*" *unspecified*)
    (def "macroexpand" #'pre-expand)
    (setf *bundled-load-directory* (uiop:native-namestring (our-modules-directory)))
    (def "%load-path" (list *bundled-load-directory* (namestring *guile-source-directory*)))
    (def "%load-extensions" (list ".scm" ""))
    (loop for (name . value) in *locale-categories* do (def name value))
    ;; open flags and errno values, the platform's (sb-posix knows them)
    (dolist (name '("O_RDONLY" "O_WRONLY" "O_RDWR" "O_CREAT" "O_EXCL" "O_TRUNC" "O_APPEND"
		    "O_NONBLOCK" "O_NOCTTY" "O_SYNC" "O_DIRECTORY" "O_NOFOLLOW"
		    "EPERM" "ENOENT" "ESRCH" "EINTR" "EIO" "ENXIO" "E2BIG" "ENOEXEC" "EBADF" "ECHILD"
		    "EAGAIN" "ENOMEM" "EACCES" "EFAULT" "EBUSY" "EEXIST" "EXDEV" "ENODEV" "ENOTDIR"
		    "EISDIR" "EINVAL" "ENFILE" "EMFILE" "ENOTTY" "EFBIG" "ENOSPC" "ESPIPE" "EROFS"
		    "EMLINK" "EPIPE" "EDOM" "ERANGE" "EWOULDBLOCK" "EINPROGRESS" "EALREADY" "ENOSYS"
		    "ENOTEMPTY" "ELOOP" "ENAMETOOLONG" "ECONNREFUSED" "ECONNRESET" "ETIMEDOUT"
		    "EADDRINUSE" "ENOTSOCK" "ENOTCONN" "EHOSTUNREACH"
		    ;; waitpid options
		    "WNOHANG" "WUNTRACED"
		    ;; signals
		    "SIGHUP" "SIGINT" "SIGQUIT" "SIGILL" "SIGTRAP" "SIGABRT" "SIGFPE" "SIGKILL"
		    "SIGBUS" "SIGSEGV" "SIGSYS" "SIGPIPE" "SIGALRM" "SIGTERM" "SIGURG" "SIGSTOP"
		    "SIGTSTP" "SIGCONT" "SIGCHLD" "SIGTTIN" "SIGTTOU" "SIGIO" "SIGXCPU" "SIGXFSZ"
		    "SIGVTALRM" "SIGPROF" "SIGWINCH" "SIGUSR1" "SIGUSR2"))
      (let ((sym (find-symbol (substitute #\- #\_ name) "SB-POSIX")))
	(when (and sym (boundp sym)) (def name (symbol-value sym)))))
    (def "O_CLOEXEC" #+darwin #x1000000 #-darwin #o2000000)
    (loop for (name value) in '(("F_DUPFD" 0) ("F_GETFD" 1) ("F_SETFD" 2) ("F_GETFL" 3) ("F_SETFL" 4)
				("FD_CLOEXEC" 1)
				("SIG_DFL" 0) ("SIG_IGN" 1) ("SA_RESTART" #+darwin 2 #-darwin #x10000000)
				("SA_NOCLDSTOP" 1)
				("ITIMER_REAL" 0) ("ITIMER_VIRTUAL" 1) ("ITIMER_PROF" 2)
				("AT_SYMLINK_NOFOLLOW" #+darwin #x20 #-darwin #x100)
				("AT_REMOVEDIR" #+darwin #x80 #-darwin #x200)
				("AT_SYMLINK_FOLLOW" #+darwin #x40 #-darwin #x400)
				("AT_EACCESS" #+darwin #x10 #-darwin #x200))
	  do (def name value))
    (def "%load-compiled-path" '())
    (def "%load-compiled-extensions" (list ".go"))
    (def "%load-should-auto-compile" qs:false)
    (def "%fresh-auto-compile" qs:false)
    (def "%load-verbosely" qs:false)
    (def "%load-hook" qs:false)
    (def "%stacks" (make-fluid* qs:false))
    (def "*random-state*" *guile-random-state*)
    (def "after-gc-hook" (setq *after-gc-hook* (make-hook* 0)))
    (def "signal-handlers" (make-array 32 :initial-element qs:false))
    (def "source-whash" (make-ghash :key))
    (def "%sizeof-struct-pollfd" 8)
    (loop for (name . bit) in '(("validated" . 0) ("vtable" . 1) ("applicable-vtable" . 2)
				("applicable" . 3) ("setter-vtable" . 4) ("setter" . 5)
				("goops-class" . 9) ("goops-slot" . 10) ("goops-static-slot-allocation" . 11)
				("goops-indirect" . 12) ("goops-needs-migration" . 13))
	  do (def (format nil "vtable-flag-~A" name) (ash 1 bit)))
    (def "current-reader" *current-reader*)
    (def "%compile-fallback-path" qs:false)
    (def "%auto-compilation-options" '())
    (def "%file-port-name-canonicalization" (make-fluid* qs:false))
    ;; the installation's directories, where Guile's sources were found
    (def "%guile-build-info" (guile-build-info))
    (def "%host-type" (host-type))
    (def "*features*" (mapcar #'ssym '("guile" "r7rs" "srfi-0" "srfi-4" "srfi-6" "srfi-13" "srfi-14"
				       ;; what libguile adds, less fork, effective
				       ;; ids and O_PATH ports
				       "socket" "net-db" "record" "defmacro" "debug-extensions" "values" "array-for-each"
				       "array" "sort" "ITIMER_VIRTUAL" "ITIMER_PROF" "regex" "popen"
				       "posix" "chdir-port" "inexact" "complex" "random" "i/o-extensions"
				       "i18n" "current-time" "delay" "threads" "char-ready?" "system")))
    (def "%exception-handler" (make-fluid* qs:false t))
    (def "%exception-epoch" (make-fluid* 1))
    ;; Guile 3.0.9's boot-9.scm has this one in place of the epoch
    (def "%active-exception-handlers" (make-fluid* qs:false t))
    (def "%init-exceptions!" (lambda (&rest types) (declare (ignore types)) *unspecified*))
    (def "%read-hash-procedures" (setq *read-hash-fluid* (make-fluid* '())))
    (def "read-hash-extend" (install-read-hash-extend))
    (def "file-name-separator-string" "/")
    (def "internal-time-units-per-second" internal-time-units-per-second)
    (def "%get-pre-modules-obarray" (lambda () *obarray*))
    (def "current-module" (lambda () *current-module*))
    (def "interaction-environment" (lambda () *current-module*))
    ;; a core binding in Guile (libguile's goops.c), which C programs look up
    (def "instance?" (lambda (x) (goops-instance-p x)))
    (def "set-current-module" (lambda (m) (setq *current-module* m) *unspecified*))
    (def "module-variable" (lambda (m name) (or (module-variable* m name) qs:false)))
    (def "module-local-variable" (lambda (m name) (or (module-local-variable* m name) qs:false)))
    (def "module-transformer" (lambda (m) (if (module-p* m) (module-slot m +module-transformer+) qs:false)))
    (def "define!" (lambda (name value) (define-in-module *current-module* name value)))
    ;; the program's own evals are interpreted, as Guile's are (*INTERPRET-EVAL*)
    (def "primitive-eval" (lambda (x) (call-with-interpreted-eval (lambda () (primitive-eval x)))))
    ;; compile's `value' through Guile's compiler and the VM, or natively
    ;; (*GUILE-COMPILER*, above)
    (def "%compile-value-via-bytecode?"
	 (lambda () (bool (not (eq (guile-compiler) :native)))))
    (def "%eval-tree-il" (lambda (tree module)
			   (let ((*current-module* (if (module-p* module) module *current-module*))
				 (*literals-read-only* t)
				 (*interpret-eval* nil))
			     (eval-tree-il tree))))
    (def "eval" (lambda (x module) (call-with-interpreted-eval (lambda () (guile-eval x module)))))
    (def "primitive-load"
         (lambda (name)
	   (let ((*cacheable-load* (and *auto-compile* *vicinity-load*)) (*vicinity-load* nil))
	     (primitive-load (namestring (uiop:parse-native-namestring name))))))
    (def "primitive-load-path" #'primitive-load-path)
    (def "%search-load-path"
         (lambda (name)
           (let ((path (search-load-path name)))
             (if path (uiop:native-namestring path) qs:false))))
    (def "read" (lambda (&optional (port *standard-input*)) (guile-read port)))
    (def "primitive-read" (lambda (&optional (port *standard-input*)) (guile-read port)))
    (def "write" (lambda (x &optional (port *standard-output*)) (guile-write x port) *unspecified*))
    (def "display" (lambda (x &optional (port *standard-output*)) (guile-display x port) *unspecified*))
    (def "simple-format" #'simple-format)
    (def "format" #'root-format)
    (def "gensym" (gethash "gensym" *guile-primitives*))
    (def "memoize-expression" (lambda (x) x))
    ;; until boot-9 defines its own, for errors while booting
    (def "print-exception" (lambda (port frame key args)
			     (declare (ignore frame))
			     (format port "~A: " key)
			     (guile-write args port)
			     (terpri port)
			     *unspecified*))
    (def "macroexpanded?" (lambda (x) (bool (node-type x))))))

(defun host-type ()
  "%host-type: the GNU triplet Guile's configure would give this machine
(programs test it: Guix's (guix build syscalls) picks the Linux or Hurd
struct dirent layout by it)."
  (format nil "~A-~A"
	  (let ((m (string-downcase (machine-type))))
	    (cond ((member m '("arm64" "aarch64") :test #'string=) "aarch64")
		  ((member m '("x86-64" "x86_64" "amd64") :test #'string=) "x86_64")
		  ((member m '("x86" "i386" "i686") :test #'string=) "i686")
		  (t (substitute #\_ #\- m))))
	  (cond ((uiop:os-macosx-p) "apple-darwin")
		((uiop:featurep :linux) "unknown-linux-gnu")
		((uiop:featurep :freebsd) "unknown-freebsd")
		((uiop:featurep :openbsd) "unknown-openbsd")
		((uiop:featurep :netbsd) "unknown-netbsd")
		((uiop:os-windows-p) "w64-mingw32")
		(t "unknown-unknown"))))

(defun simple-format-string (message args unsupported)
  "MESSAGE with ARGS for its ~A and ~S (and ~%, ~~), as Guile's
simple-format makes it; any other directive calls UNSUPPORTED with its
character."
  (let ((out (make-string-output-stream)))
    (flet ((next-argument (directive)
	     (if args
		 (pop args)
		 (guile-error (ssym "misc-error") "simple-format" "FORMAT: Missing argument for ~~~A"
			      (list directive)))))
      (loop with i = 0
	    while (< i (length message))
	    do (let ((c (char message i)))
		 (if (and (char= c #\~) (< (1+ i) (length message)))
		     (let ((d (char message (1+ i))))
		       (case (char-downcase d)
			 (#\a (guile-display (next-argument d) out))
			 (#\s (guile-write (next-argument d) out))
			 (#\% (terpri out))
			 (#\~ (write-char #\~ out))
			 (t (funcall unsupported d)))
		       (incf i 2))
		     (progn (write-char c out) (incf i)))))
      (when args
	(guile-error (ssym "misc-error") "simple-format" "FORMAT: ~A superfluous arguments"
		     (list (length args)))))
    (get-output-stream-string out)))

(defun formatted (destination string)
  (cond ((eq destination qs:false) string)
	((eq destination qs:true) (write-string string *standard-output*) *unspecified*)
	(t (write-string string destination) *unspecified*)))

(defun simple-format (destination message &rest args)
  "Guile's simple-format."
  (formatted destination
	     (simple-format-string message args
				   (lambda (directive)
				     (guile-error (ssym "misc-error") "simple-format"
						  "FORMAT: Unsupported format option ~~~A - use (ice-9 format) instead"
						  (list directive))))))

(defun error-message-string (message args)
  "An error's MESSAGE with its ARGS, whatever they are."
  (let ((directives (loop for i from 0 below (1- (length message))
			  when (char= (char message i) #\~)
			    count (find (char message (incf i)) "asAS"))))
    (simple-format-string message
			  (loop repeat directives collect (if args (pop args) qs:false))
			  #'identity)))

(defvar *full-format* nil "(ice-9 format)'s format, once that module is loaded.")

(defun root-format (destination message &rest args)
  "The root module's format: simple-format, till (ice-9 format) is loaded
and makes itself that, as a side effect that modules rely on.  The binary
has loaded it, but it is slow, so it gets only what simple-format can't do."
  (let ((string (block simple
		  (simple-format-string message (if *full-format* (copy-list args) args)
					(lambda (directive)
					  (if *full-format*
					      (return-from simple nil)
					      (apply #'simple-format qs:false message (list directive))))))))
    (if string
	(formatted destination string)
	(apply *full-format* destination message args))))

;;; ------------------------------------------------------------------
;;; Boot

(defvar *booted* nil)

(defun install-load ()
  "Guile's load is boot-9's load-in-vicinity, which compiles the file and
keeps its .go; here its call of primitive-load does (*VICINITY-LOAD*)."
  (let ((load-in-vicinity (root-value "load-in-vicinity")))
    (obarray-define (ssym "load-in-vicinity")
		    (lambda (&rest args)
		      (let ((*vicinity-load* (if (eq *cacheable-load* :script) :script :load)))
			(apply load-in-vicinity args))))))

(defparameter *macros-of-later-macros*
  "(define-syntax current-filename
     (lambda (x)
       (false-if-exception
        (canonicalize-path (assq-ref (syntax-source x) 'filename)))))"
  "A macro of boot-9's whose code uses one that boot-9 defines after it.
Guile compiles boot-9 in a Guile that has the second already; here, where
boot-9 is loaded from source, the use was a call: it's defined again.")

(defun boot (&key (verbose nil))
  "Load Guile's boot-9.scm, once."
  (unless *booted*
    (quasischeme-api::ensure-psyntax)
    (setq *guile-source-directory* (find-guile-sources))
    ;; Guile's native bytevector accessors take unaligned indexes
    (setq qs-r6rs::*native-alignment* nil)
    (install-compiler-primitives)
    (install-root-bindings)
    ;; lists ending in Emacs Lisp's nil (elisp.lisp)
    (funcall 'install-elisp-list-procedures)
    (let ((start (get-internal-real-time)))
      (with-guile-errors
	(primitive-load-path "ice-9/boot-9"))
      ;; what loads from here on is cached (cache.lisp)
      (setq *cache-ready* t)
      (install-load)
      (funcall 'install-plain-read)	; read.lisp
      (with-guile-errors
	(with-input-from-string (in *macros-of-later-macros*)
	  (guile-eval (guile-read in) (root-value "the-root-module"))))
      ;; the modules (cl PACKAGE) (interop.lisp)
      (funcall 'install-cl-modules)
      (when verbose
	(format *error-output* "~&;; boot-9 loaded in ~,1F s~%"
		(/ (- (get-internal-real-time) start) internal-time-units-per-second))))
    (setq *booted* t))
  t)

;;; ------------------------------------------------------------------
;;; Entry points

(defun call-with-guile-catch (thunk)
  "Call THUNK; a Guile exception it doesn't handle is signalled as a
Lisp GUILE-THROW, rather than ending the process as Guile's uncaught
exceptions do."
  (with-guile-errors
    (funcall (root-value "catch") qs:true thunk
	     (lambda (key &rest args) (error 'guile-throw :key key :args args)))))

(defun eval-string (string)
  "Evaluate the forms in STRING at Guile's top level (guile-user, after
boot); the last form's values."
  (boot)
  (with-input-from-string (in string)
    (let ((values (list *unspecified*)))
      (loop for form = (guile-read in)
	    until (eq form qs:eof-object)
	    do (setq values (multiple-value-list
			     (call-with-guile-catch (lambda () (primitive-eval form))))))
      (values-list values))))

(defun load-file (path)
  "Load the Guile source file PATH at the current top level."
  (boot)
  ;; compiled into the cache, as guile auto-compiles the script it's given
  (let ((*cacheable-load* :script))
    (call-with-guile-catch (lambda () (primitive-load (namestring (merge-pathnames path)))))))

(defvar *quit-code* nil)

(defun quit-status (condition)
  "If CONDITION is an uncaught (exit ...) -- Guile's quit, a
&quit-exception -- the exit status it asks for: (exit) and (exit #t) 0,
(exit #f) 1, (exit n) n.  Else NIL."
  (flet ((status (x)
	   (cond ((eq x qs:true) 0)
		 ((eq x qs:false) 1)
		 ((integerp x) x)
		 (t 0))))
    ;; (throw 'quit n), as Guile's exit does
    (when (and (typep condition 'guile-throw)
	       (eq (guile-throw-key condition) (ssym "quit")))
      (let ((args (guile-throw-args condition)))
	(return-from quit-status (if args (status (first args)) 0)))))
  (when (and (typep condition 'guile-throw) (root-value "&quit-exception"))
    (let ((exn (first (guile-throw-args condition)))
	  (code (or *quit-code*
		    (setq *quit-code*
			  (eval-string "(lambda (exn)
                              (and ((exception-predicate &quit-exception) exn)
                                   (list ((exception-accessor &quit-exception
                                            (record-accessor &quit-exception 'code))
                                          exn))))")))))
      (let ((result (ignore-errors (funcall code exn))))
	(when (consp result)
	  (let ((status (car result)))
	    (cond ((eq status qs:true) 0)
		  ((eq status qs:false) 1)
		  ((integerp status) status)
		  (t 0))))))))

(defun error-text (condition)
  "CONDITION as Guile prints an uncaught exception: by print-exception."
  (if (and (typep condition 'guile-throw) (root-value "print-exception"))
      ;; a Guile string port: boot-9's print-exception writes through
      ;; Guile's port procedures, which a CL string stream isn't
      (let ((port (open-output-string*)))
	(ignore-errors
	 (funcall (root-value "print-exception") port qs:false
		  (guile-throw-key condition) (guile-throw-args condition)))
	(port-output-string port))
      (princ-to-string condition)))

(defun repl (&key (input *standard-input*) (output *standard-output*))
  "Guile's REPL, more or less: each value printed as $N = value."
  (boot)
  (let ((n 0))
    (loop
      (format output "scheme@~A> "
	      (with-output-to-string (s)
		(funcall qs:*scheme-write*
			 (funcall (root-value "module-name") *current-module*) s)))
      (finish-output output)
      (let ((form (handler-case (guile-read input)
		    (error (e) (format output "~&ERROR: ~A~%" e) (clear-input input) nil))))
	(cond ((eq form qs:eof-object) (terpri output) (return))
	      ((null form))
	      (t (handler-case
		     (dolist (v (multiple-value-list
				 (call-with-guile-catch (lambda () (primitive-eval form)))))
		       (unless (eq v *unspecified*)
			 (format output "$~D = ~A~%" (incf n)
				 (with-output-to-string (s) (guile-write v s)))))
		   (error (e) (format output "~&~A~%" (error-text e))))))))))
