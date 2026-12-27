; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-

;;;; Tree-IL, Guile's expanded code, compiled to Quasischeme's core
;;;; Scheme (docs/guile.md, stage 2), and evaluation.
;;;;
;;;; Guile's psyntax builds Tree-IL with the constructors in
;;;; %expanded-vtables: structs of 18 types (void, const, lexical-ref,
;;;; toplevel-ref, call, lambda-case, letrec, ...).  COMPILE-TREE-IL
;;;; makes core Scheme of them -- lambda, if, set!, begin, quote, calls --
;;;; which src/psyntax.lisp's HOST-EVAL translates and compiles, full
;;;; continuations and all.
;;;;
;;;;   lexical variables  are renamed apart (~1, ~2, ...), so that they
;;;;                      never shadow the host procedures the code calls;
;;;;   top-level and      are calls to %guile-ref etc. on a SITE: the
;;;;   module variables   module and name, and the variable once it's
;;;;                      been looked up, as Guile's compiled code caches
;;;;                      its variables;
;;;;   lambda-case        with optional and keyword arguments and several
;;;;                      clauses becomes a lambda of a rest list that
;;;;                      dispatches on its length and binds in order;
;;;;   primcall           is the host's procedure where Guile's is the
;;;;                      same (car, cons, apply, ...), which the
;;;;                      translator can open-code; else a call of the
;;;;                      (guile) module's binding, as Guile does.
;;;;
;;;; Before psyntax is loaded, `macroexpand' is PRE-EXPAND, standing in
;;;; for libguile's own expander (expand.c): it knows the core forms
;;;; boot-9's first pages and psyntax-pp.scm use, and makes the same
;;;; Tree-IL.

(in-package "QUASISCHEME-GUILE")

;;; ------------------------------------------------------------------
;;; Tree-IL nodes

(defparameter *tree-il-types*
  '(("void" "src") ("const" "src" "exp") ("primitive-ref" "src" "name")
    ("lexical-ref" "src" "name" "gensym") ("lexical-set" "src" "name" "gensym" "exp")
    ("module-ref" "src" "mod" "name" "public?") ("module-set" "src" "mod" "name" "public?" "exp")
    ("toplevel-ref" "src" "mod" "name") ("toplevel-set" "src" "mod" "name" "exp")
    ("toplevel-define" "src" "mod" "name" "exp")
    ("conditional" "src" "test" "consequent" "alternate") ("call" "src" "proc" "args")
    ("primcall" "src" "name" "args") ("seq" "src" "head" "tail") ("lambda" "src" "meta" "body")
    ("lambda-case" "src" "req" "opt" "rest" "kw" "inits" "gensyms" "body" "alternate")
    ("let" "src" "names" "gensyms" "vals" "body")
    ("letrec" "src" "in-order?" "names" "gensyms" "vals" "body"))
  "%expanded-vtables, in Guile's order: each type's stem and fields.")

(defvar *expanded-vtables*
  (let ((meta (make-struct* *standard-vtable*
			    (list (layout-symbol (concatenate 'string *standard-vtable-fields* "pwuwpw"))
				  qs:false))))
    (coerce (loop for (stem . fields) in *tree-il-types*
		  collect (make-struct* meta
					(list (layout-symbol (apply #'concatenate 'string
								    (mapcar (constantly "pw") fields)))
					      qs:false (ssym stem) (length fields)
					      (mapcar #'ssym fields))))
	    'simple-vector)))

(defvar *node-types*
  (let ((table (make-hash-table :test 'eq)))
    (loop for v across *expanded-vtables* for (stem) in *tree-il-types*
	  do (setf (gethash v table) (intern (string-upcase stem) "KEYWORD")))
    table))

(declaim (inline node-field))
(defun node-type (x)
  "X's Tree-IL type, a keyword; or NIL if it isn't Tree-IL.  Besides
psyntax's 18 core types, (language tree-il) defines <fix>, <let-values>,
<prompt> and <abort> as records, src first."
  (and (or (gstruct-p x) (grecord-p x))
       (or (gethash (struct-vtable-of x) *node-types*)
	   (let ((name (svref (gstruct-slots (struct-vtable-of x)) +vtable-index-name+)))
	     (and (symbolp name)
		  (cdr (assoc (qs:scheme-symbol-name name)
			      '(("<fix>" . :fix) ("<let-values>" . :let-values)
				("<prompt>" . :prompt) ("<abort>" . :abort))
			      :test #'string=)))))))
(defun node-field (x i) (if (grecord-p x) (grecord-ref x i) (svref (gstruct-slots x) i)))

(defun make-node (type &rest fields)
  (%make-gstruct (svref *expanded-vtables* (position type *tree-il-types* :key #'car :test #'string-equal))
		 (coerce fields 'simple-vector)))

;;; ------------------------------------------------------------------
;;; Sites: the variables top-level code refers to

(defstruct (site (:constructor make-site (module name public kind)) (:copier nil))
  module				; a module, or a module name (module-ref), or #f
  name
  public
  kind					; :toplevel or :module
  (variable nil))

(defmethod print-object ((s site) stream)
  (format stream "#<site ~A>" (qs:scheme-symbol-name (site-name s))))

;; Sites are compiled as quoted constants, and compiled code isn't put
;; in files, so they need no load form; this is for the compiler's
;; coalescing of constants, which mustn't merge two of them.
(defmethod make-load-form ((s site) &optional environment)
  (declare (ignore environment))
  (error "a Guile site can't be dumped"))

(defun site-lookup (site)
  "SITE's variable, or NIL if it isn't bound."
  (ecase (site-kind site)
    (:toplevel (module-variable* (site-module site) (site-name site)))
    (:module (let ((module (resolve-module* (site-module site))))
	       (when (and module (site-public site))
		 (setq module (module-public-interface* module)))
	       (and module (module-variable* module (site-name site)))))))

(defvar *unbound-variable-hook* nil
  "NIL, or a function of a name and its module, called as that top-level
variable is found unbound, before the error: a file being loaded makes
a later definition first (boot.lisp's EVAL-LOAD-FORM).")

(defun signal-unbound-variable (name &optional module)
  (when (and *unbound-variable-hook* module)
    (funcall *unbound-variable-hook* name module))
  (guile-error (ssym "unbound-variable") qs:false "Unbound variable: ~S" (list name) qs:false))

(defun site-ref-slowly (site)
  (let ((v (or (site-variable site)
	       (let ((v (site-lookup site)))
		 (unless v (signal-unbound-variable (site-name site) (and (eq (site-kind site) :toplevel) (site-module site))))
		 (setf (site-variable site) v)))))
    (let ((x (gvariable-value v)))
      (when (eq x +unbound+) (signal-unbound-variable (site-name site) (and (eq (site-kind site) :toplevel) (site-module site))))
      x)))

(declaim (inline site-ref))
(defun site-ref (site)
  ;; the fast path of every top-level reference: the variable found
  ;; already, and bound
  (declare (optimize speed (safety 0)) (type site site))
  (let ((v (site-variable site)))
    (if v
	(let ((x (gvariable-value (the gvariable v))))
	  (if (eq x **unbound**) (site-ref-slowly site) x))
	(site-ref-slowly site))))

(defun site-set (site value)
  (let ((v (or (site-variable site)
	       (let ((v (site-lookup site)))
		 (unless v (signal-unbound-variable (site-name site) (and (eq (site-kind site) :toplevel) (site-module site))))
		 (setf (site-variable site) v)))))
    (setf (gvariable-value v) value)
    *unspecified*))

;;; ------------------------------------------------------------------
;;; Compiling Tree-IL to core Scheme

(defvar *lexicals* nil "gensym -> the core variable it's renamed to")
(defvar *lexical-count* 0)
(defvar *compile-module* nil "The module the form being compiled is in.")

(defvar *unit-variables* nil
  "NIL, or a table: the name of a top-level variable whose definition is
compiled with the code being compiled, and is its only one, -> the core
variable that has its value too (units.lisp).")
(defvar *unit-module* nil "The module *UNIT-VARIABLES* are in.")

(defun unit-variable (x)
  "The core variable that toplevel-ref X can refer to instead, or NIL."
  (and *unit-variables* (eq (node-type x) :toplevel-ref)
       (let ((v (gethash (node-field x 2) *unit-variables*)))
	 (and v (eq (node-module x) *unit-module*) v))))

(defun core (name) (ssym name))

(defvar *lexical-tag* "b"
  "Part of each lexical name, new in each process: big top-level forms'
lexicals become global definitions (FLATTEN-TOP-LEVEL-LETS, psyntax's
hoisting), and those of a cached module's fasl (cache.lisp), of the
image and of this process mustn't collide.")

(defun new-lexical-tag ()
  (setq *lexical-tag* (format nil "~36R" (random (expt 36 6) (make-random-state t)))))

(pushnew 'new-lexical-tag sb-ext:*init-hooks*)

(defun fresh-lexical ()
  (qsx::make-lexical (qs::invert-case (format nil "~~~D.~A" (incf *lexical-count*) *lexical-tag*))))

(defun unit-lexical (name)
  "A core variable for the top-level variable NAME, whose name tells it."
  (qsx::make-lexical (qs::invert-case (format nil "~A~~~D.u~A" (qs:scheme-symbol-name name)
					      (incf *lexical-count*) *lexical-tag*))))

(defun unit-lexical-name (symbol)
  "The top-level variable's name UNIT-LEXICAL made SYMBOL for, or NIL."
  (let* ((name (qs:scheme-symbol-name symbol))
	 (tilde (position #\~ name :from-end t))
	 (dot (and tilde (position #\. name :start tilde))))
    (and dot (plusp tilde) (< (1+ dot) (length name)) (char= (char name (1+ dot)) #\u)
	 (every #'digit-char-p (subseq name (1+ tilde) dot))
	 (ssym (subseq name 0 tilde)))))

(defvar *letrec-check* nil "The host's %letrec-check as INSTALL-LETREC-CHECK last replaced it.")

(defun install-letrec-check ()
  "Make a use of a unit's variable (units.lisp) before its definition
Guile's error."
  (unless (and *letrec-check* (eq (qsx:host-ref "%letrec-check") *letrec-check*))
    (let* ((old (qsx:host-ref "%letrec-check"))
	   (new (lambda (flag value name)
		  (let ((variable (and (eq flag qs:false) (unit-lexical-name name))))
		    (if variable
			(guile-error (ssym "unbound-variable") qs:false "Unbound variable: ~S" (list variable))
			(funcall old flag value name))))))
      (qsx:host-set! "%letrec-check" new)
      (setq *letrec-check* new))))

(defvar *unassigned* '()
  "The gensyms of letrec variables not yet assigned where the code being
compiled runs: a read of one checks.")

(defun lexical (gensym)
  (or (gethash gensym *lexicals*)
      ;; free in the node being compiled: can't happen in psyntax's output
      (error "Tree-IL: unbound lexical ~S" gensym)))

(defun bind-lexical (gensym)
  (setf (gethash gensym *lexicals*) (fresh-lexical)))

(defun node-module (x)
  "The module a toplevel node refers to: the one psyntax expanded it in
(its mod field, which a define-module earlier in the same top-level
begin changes), else the one being compiled for."
  (let ((name (node-field x 1)))
    (or (and (consp name)
	     (module-p* *compile-module*)
	     (not (equal name (module-slot *compile-module* +module-name+)))
	     ;; an existing module only: resolving here mustn't load one
	     (let* ((resolve (root-value "resolve-module"))
		    (m (and resolve (ignore-errors
				     (funcall resolve name qs:false qs:false :ensure qs:false)))))
	       (and m (truthy m) (module-p* m) m)))
	*compile-module*)))

(defvar *literals-read-only* nil
  "True while compiling for (compile ... #:to 'value): string constants
are made read-only, as Guile's compiler makes them.")

(defun quoted (x) (list (core "quote") x))

(defparameter *open-primitives*
  '("car" "cdr" "cons" "list" "append" "vector" "list->vector" "apply" "values"
    "call-with-values" "call-with-current-continuation" "eq?" "eqv?" "equal?"
    "pair?" "string?" "vector?" "procedure?" "char?" "number?" "integer?" "zero?"
    "+" "-" "*" "<" ">" "<=" ">=" "=" "vector-ref" "vector-set!" "vector-length"
    "string-ref" "string-length" "length" "memq" "memv" "member" "assq" "assv" "assoc"
    "caar" "cadr" "cdar" "cddr" "caddr" "cdddr" "cadddr" "set-car!" "set-cdr!" "reverse"
    "list?" "boolean?" "char=?" "real-part" "imag-part" "magnitude" "floor" "ceiling"
    "round" "truncate" "even?" "odd?" "exact?" "real?" "rational?" "exact-integer?"
    "char->integer" "char-upcase" "char-downcase" "make-vector" "quotient" "remainder" "modulo" "map" "for-each"
    "eof-object?" "call-with-prompt" "abort-to-prompt" "dynamic-wind")
  "Guile primitives that are Quasischeme's host procedures of the same
name and behaviour: a primcall of one compiles to a call of the host's.")

(defparameter *primcall-renames*
  '(("call/cc" . "call-with-current-continuation") ("abort-to-prompt*" . "%guile-abort*")
    ("struct-ref" . "%guile-struct-ref") ("struct-set!" . "%guile-struct-set!")
    ("struct-vtable" . "%guile-struct-vtable"))
  "Guile primitives whose host procedure has another name.")

(defun primitive-operator (name)
  "The core expression for Guile primitive NAME (a symbol)."
  (let* ((string (qs:scheme-symbol-name name))
	 (rename (cdr (assoc string *primcall-renames* :test #'string=))))
    (cond (rename (core rename))
	  ((goops-generic-primitive-p string)
	   ;; GOOPS may give it methods, by rebinding its root variable
	   (root-reference name))
	  ((member string *open-primitives* :test #'string=) (core string))
	  ((member string '("wind" "unwind" "push-fluid" "pop-fluid" "push-dynamic-state"
			    "pop-dynamic-state")
		   :test #'string=)
	   ;; only boot-9's dynamic-wind, with-fluid* and with-dynamic-state
	   ;; use these, and they are replaced (BOOT-OVERRIDES)
	   (list (core "%guile-unsupported") (quoted name)))
	  ((and (not (obarray-variable name)) (primitive-module string))
	   (list (core "%guile-ref")
		 (quoted (make-site (mapcar #'ssym (primitive-module string)) name t :module))))
	  (t (root-reference name)))))

(defun primitive-module (name)
  "The module that exports primitive NAME (a string), if not (guile): as
(language tree-il primitives) has it, whose passes make primcalls of
references to these."
  (flet ((prefix-p (prefix) (and (>= (length name) (length prefix))
				 (string= prefix name :end2 (length prefix)))))
    (cond ((or (prefix-p "bytevector") (member name '("string->utf8" "utf8->string") :test #'string=))
	   '("rnrs" "bytevectors"))
	  ((or (prefix-p "make-atomic-box") (prefix-p "atomic-box")) '("ice-9" "atomic"))
	  ((string= name "current-thread") '("ice-9" "threads"))
	  ((string= name "class-of") '("oop" "goops"))
	  ((some (lambda (type) (prefix-p (format nil "~Avector-" type)))
		 '("u8" "s8" "u16" "s16" "u32" "s32" "u64" "s64" "f32" "f64"))
	   '("srfi" "srfi-4")))))

(defun root-reference (name)
  "A reference to NAME in the (guile) module."
  (list (core "%guile-ref") (quoted (make-site :root name nil :toplevel))))

;;; Calls of the root module's primitives by name: Guile's resolve-primitives
;;; pass turns (+ a b), where + is the (guile) module's variable, into a
;;; primcall; Quasischeme's native compiler doesn't run that pass, so this
;;; does the same for the hot ones.  Without it every + goes through
;;; %guile-ref and a generic, rest-argument procedure.  As Guile's, it is
;;; decided when the call is compiled: the module's variable is the root
;;; module's then, and not a later redefinition's.

(defparameter *resolvable-primitives*
  '(("+" 0 nil) ("*" 0 nil) ("-" 1 2) ("<" 2 2) (">" 2 2) ("<=" 2 2) (">=" 2 2) ("=" 2 2)
    ("car" 1 1) ("cdr" 1 1) ("cadr" 1 1) ("cddr" 1 1) ("caar" 1 1) ("cdar" 1 1) ("caddr" 1 1)
    ("cdddr" 1 1) ("cadddr" 1 1) ("pair?" 1 1) ("vector?" 1 1) ("string?" 1 1)
    ("procedure?" 1 1) ("symbol?" 1 1) ("char?" 1 1) ("eof-object?" 1 1) ("number?" 1 1) ("integer?" 1 1) ("zero?" 1 1)
    ("null?" 1 1) ("not" 1 1) ("vector-length" 1 1) ("string-length" 1 1)
    ("cons" 2 2) ("eq?" 2 2) ("eqv?" 2 2) ("equal?" 2 2)
    ("make-struct/simple" 1 nil) ("make-struct/no-tail" 1 nil)
    ("struct-ref" 2 2) ("struct-set!" 3 3) ("struct-vtable" 1 1) ("vector-ref" 2 2) ("string-ref" 2 2)
    ("set-car!" 2 2) ("set-cdr!" 2 2) ("char=?" 2 2) ("vector-set!" 3 3)
    ("memq" 2 2) ("memv" 2 2) ("length" 1 1) ("append" 2 nil) ("list" 0 nil)
    ("quotient" 2 2) ("remainder" 2 2) ("modulo" 2 2)
    ("/" 2 2) ("exact->inexact" 1 1) ("sqrt" 1 1) ("abs" 1 1) ("1+" 1 1) ("1-" 1 1)
    ("sin" 1 1) ("cos" 1 1) ("tan" 1 1) ("atan" 1 1)
    ("positive?" 1 1) ("negative?" 1 1)
    ("make-rectangular" 2 2) ("real-part" 1 1) ("imag-part" 1 1) ("magnitude" 1 1)
    ("floor" 1 1) ("ceiling" 1 1) ("round" 1 1) ("truncate" 1 1) ("even?" 1 1) ("odd?" 1 1)
    ("exact?" 1 1) ("real?" 1 1) ("rational?" 1 1) ("exact-integer?" 1 1)
    ("char->integer" 1 1) ("char-upcase" 1 1) ("char-downcase" 1 1)
    ("make-vector" 1 2) ("vector" 0 nil)
    ;; the host's, which the continuation transformation sees: an escape
    ;; (call/cc (lambda (k) ...)) of a K only called isn't a capture
    ("call-with-current-continuation" 1 1) ("call/cc" 1 1))
  "Root primitives a call of which is made a primcall, with their numbers of
arguments allowed: the others stay calls of the variable.  Not boolean?,
which the host's has #f for #nil.  Most are in Guile's
*interesting-primitive-names*, which its pass resolves; the rest (the parts
of complex numbers, floor and the like, characters' codes) are the host's
own procedure in the root module too, or MAKE-RECTANGULAR.")

(defun existing-module (name public)
  "The module named NAME, or its public interface if PUBLIC, if it exists:
resolving it mustn't load one (or NIL)."
  (let* ((resolve (root-value "resolve-module"))
	 (m (and resolve (consp name)
		 (ignore-errors (funcall resolve name qs:false qs:false :ensure qs:false)))))
    (and m (truthy m) (module-p* m)
	 (if public (module-public-interface* m) m))))

(defvar *resolve-primitives* t
  "Whether calls of the root module's primitives compile to primcalls.")

(defun root-primitive-name (name)
  "The name (a string) the root module has for what NAME, a variable's name,
is likely to be: R7RS's libraries export exact->inexact as inexact."
  (and (qs:scheme-symbol-p name)
       (let ((string (qs:scheme-symbol-name name)))
	 (if (string= string "inexact") "exact->inexact" string))))

(defun resolved-primitive (f args)
  "The name (a symbol) of the root primitive that the call (F . ARGS)
calls, if F is a reference to the root module's variable of a primitive in
*RESOLVABLE-PRIMITIVES* and ARGS fit it; else NIL."
  (when (and *resolve-primitives* (member (node-type f) '(:toplevel-ref :module-ref)) (not (unit-variable f)))
    (let* ((name (node-field f 2))
	   (root-name (root-primitive-name name))
	   (entry (and root-name (assoc root-name *resolvable-primitives* :test #'string=))))
      (when entry
	(let ((n (length args)))
	  (when (and (>= n (second entry)) (or (null (third entry)) (<= n (third entry)))
		     (not (goops-generic-primitive-p (car entry))))
	    ;; (@@ (guile) memv), say, from a macro of boot-9's (case): Guile's
	    ;; pass resolves a module reference too
	    (let ((root (obarray-variable (ssym root-name)))
		  (module (if (eq (node-type f) :module-ref)
			      (existing-module (node-field f 1) (truthy (node-field f 3)))
			      (node-module f))))
	      (and root (not (eq module :root)) (module-p* module)
		   (eq root (module-variable* module name))
		   (ssym root-name)))))))))

(defparameter *inline-root-ops*
  '(("+" 2 t) ("*" 2 t) ("-" 2) ("<" 2) (">" 2) ("<=" 2) (">=" 2) ("=" 2)
    ("quotient" 2) ("remainder" 2) ("modulo" 2) ("equal?" 2)
    ("1+" 1) ("1-" 1) ("zero?" 1) ("positive?" 1) ("negative?" 1) ("odd?" 1) ("even?" 1)
    ("/" 2) ("sqrt" 1) ("abs" 1) ("exact->inexact" 1)
    ("sin" 1) ("cos" 1) ("tan" 1) ("atan" 1) ("exp" 1))
  "Root procedures, with their arguments' number (and T if more fold to the
left), whose common case is done in line and whose others call the root
variable's value: those of *RESOLVABLE-PRIMITIVES* once GOOPS is loaded,
since a method may have been added to them (GOOPS-GENERIC-PRIMITIVE-P),
and those it lacks.  Guile's compiled code does the same: its add
instruction calls scm_add, which finds the method, for what isn't a
number.")

(defun resolved-inline-op (f args)
  "The name (a string) of the *INLINE-ROOT-OPS* that the call (F . ARGS)
calls, if F is a reference to the root module's variable of one; else NIL."
  (when (and *resolve-primitives* (member (node-type f) '(:toplevel-ref :module-ref)) (not (unit-variable f)))
    (let* ((name (node-field f 2))
	   (root-name (root-primitive-name name))
	   (entry (and root-name (assoc root-name *inline-root-ops* :test #'string=))))
      (when (and entry (if (third entry) (>= (length args) 2) (= (length args) (second entry))))
	(let ((root (obarray-variable (ssym root-name)))
	      (module (if (eq (node-type f) :module-ref)
			  (existing-module (node-field f 1) (truthy (node-field f 3)))
			  (node-module f))))
	  (and root (not (eq module :root)) (module-p* module)
	       (eq root (module-variable* module name))
	       (car entry)))))))

(defun compile-inline-op (name args)
  "The call of the *INLINE-ROOT-OPS* NAME on ARGS, compiled already."
  (let ((site (quoted (make-site :root (ssym name) nil :toplevel)))
	(operator (core (concatenate 'string "%guile-root:" name))))
    (if (third (assoc name *inline-root-ops* :test #'string=))
	(reduce (lambda (a b) (list operator site a b)) args)
	(list* operator site args))))

(defparameter *bytevector-ops*
  '(("bytevector-length" 1 "%guile-bv-length") ("bytevector-u8-ref" 2 "%guile-bv-u8-ref")
    ("bytevector-u8-set!" 3 "%guile-bv-u8-set!"))
  "(rnrs bytevectors) procedures whose calls are open-coded, as Guile's
resolve-primitives makes them primcalls: name, arguments, host helper.")

(defun resolved-bytevector-op (f args)
  "(helper . site) when the call (F . ARGS) calls one of *BYTEVECTOR-OPS*
through (rnrs bytevectors)'s own variable (else NIL): the helper does the
common case in line, and calls the site's value otherwise (its errors,
its read-only check)."
  (when (and *resolve-primitives* (member (node-type f) '(:toplevel-ref :module-ref)) (not (unit-variable f)))
    (let* ((name (node-field f 2))
	   (entry (and (qs:scheme-symbol-p name)
		       (assoc (qs:scheme-symbol-name name) *bytevector-ops* :test #'string=))))
      (when (and entry (= (length args) (second entry)))
	(let* ((module (if (eq (node-type f) :module-ref)
			   (existing-module (node-field f 1) (truthy (node-field f 3)))
			   (node-module f)))
	       (rnrs (existing-module (list (ssym "rnrs") (ssym "bytevectors")) t))
	       (v (and (module-p* module) (module-variable* module name))))
	  (when (and v rnrs (eq v (module-variable* rnrs name)))
	    (cons (third entry)
		  (if (eq (node-type f) :module-ref)
		      (make-site (node-field f 1) name (truthy (node-field f 3)) :module)
		      (make-site (node-module f) name nil :toplevel)))))))))

(defun compile-resolved-primitive (name args)
  (let ((string (qs:scheme-symbol-name name)))
    (when (member string '("1+" "1-") :test #'string=)
      (return-from compile-resolved-primitive
	(list (core (subseq string 1)) (compile-tree-il (first args)) (quoted 1))))
    (if (and (string= string "-") (= (length args) 2)
	     (not (and (eq (node-type (second args)) :const) (rationalp (node-field (second args) 1)))))
	;; exact 0 minus a flonum zero is -0.0 in Guile's (see "-" in runtime.lisp)
	(list (core "%guile-sub2") (compile-tree-il (first args)) (compile-tree-il (second args)))
	(let ((helper (cdr (assoc string '(("<" . "%guile-<") (">" . "%guile->") ("<=" . "%guile-<=")
					   ;; a record's constructor (MAKE-STRUCT-FORM)
					   ("make-struct/simple" . "%guile-make-struct/simple")
					   ("make-struct/no-tail" . "%guile-make-struct/no-tail")
					   ;; a record's accessors' (inline, *GUILE-INLINE-PRIMITIVES*)
					   ("struct-ref" . "%guile-struct-ref") ("struct-set!" . "%guile-struct-set!")
					   ("struct-vtable" . "%guile-struct-vtable")
					   (">=" . "%guile->=") ("=" . "%guile-=")
					   ("/" . "%guile-/") ("exact->inexact" . "%guile-inexact")
					   ("sqrt" . "%guile-sqrt") ("abs" . "%guile-abs")
					   ("sin" . "%guile-sin") ("cos" . "%guile-cos")
					   ("tan" . "%guile-tan") ("atan" . "%guile-atan")
					   ("positive?" . "%guile-positive?") ("negative?" . "%guile-negative?")
					   ("null?" . "%guile-null?") ("not" . "%guile-not")
					   ("make-rectangular" . "%guile-make-rectangular")
					   ("symbol?" . "%guile-symbol?")
					   ;; fixnums in line, else the root's (flonums, errors)
					   ("quotient" . "%guile-quotient") ("remainder" . "%guile-remainder")
					   ("modulo" . "%guile-modulo"))
				  :test #'string=))))
	  ;; not of a predicate's value, which can't be #nil: the host's
	  (when (and (string= string "not") (boolean-node-p (first args)))
	    (setq helper nil))
	  (cond ((and (string= string "append") (not (goops-generic-primitive-p string)))
		 (setq helper "%guile-append2")
		 ;; more lists: (append a (append b c)), each copied as
		 ;; append's are, the last shared, in the same order
		 (when (> (length args) 2)
		   (return-from compile-resolved-primitive
		     (reduce (lambda (x rest) (list (core helper) x rest))
			     (mapcar #'compile-tree-il args) :from-end t))))
		((and (member string '("memq" "memv") :test #'string=)
		      (constant-member-list-p (second args) (string= string "memv")))
		 (return-from compile-resolved-primitive
		   (compile-constant-member (first args) (node-field (second args) 1))))
		((member string '("memq" "memv" "length") :test #'string=)
		 ;; the procedures that take #nil as a list's end (elisp.lisp)
		 (return-from compile-resolved-primitive
		   (cons (primitive-operator name) (mapcar #'compile-tree-il args)))))
	  ;; the comparisons report a wrong type as Guile's do: the root
	  ;; procedure's, after the fixnum case
	  (cons (core (or helper string)) (mapcar #'compile-tree-il args))))))

(defparameter *constant-member-limit* 12
  "The longest constant list that memq or memv of is made tests in line.")

(defun constant-member-list-p (node eqv)
  "Whether NODE is a constant short proper list, of objects that eq? tells
apart as eqv? does if EQV."
  (and (eq (node-type node) :const)
       (let ((list (node-field node 1)))
	 (and (consp list) (proper-list-p* list)
	      (or (not eqv)
		  (every (lambda (x) (or (symbolp x) (typep x 'fixnum) (characterp x)
					 (eq x qs:false) (eq x qs:true)))
			 list))))))

(defun compile-constant-member (key list)
  ;; (memv k '(a b)), as Guile's peval makes it: a test of each element,
  ;; whose value is the list's own tail; of a longer list (a case of
  ;; letters), the host's memq, open-coded: no #nil is at its end
  (when (> (length list) *constant-member-limit*)
    (return-from compile-constant-member
      (list (core "memq") (compile-tree-il key) (quoted list))))
  (let ((v (fresh-lexical)))
    (list (list (core "lambda") (list v)
		(labels ((tests (tail)
			   (if (null tail)
			       (quoted qs:false)
			       (list (core "if") (list (core "eq?") v (quoted (car tail)))
				     (quoted tail)
				     (tests (cdr tail))))))
		  (tests list)))
	  (compile-tree-il key))))

(defun compile-tree-il (x)
  (ecase (node-type x)
    (:void (quoted *unspecified*))
    (:const (let ((value (node-field x 1)))
	      ;; compile's string literals are constant, as Guile's compiled code's
	      (quoted (cond ((not *literals-read-only*) value)
			    ((stringp value) (read-only-string value))
			    ((and (simple-vector-p value) (plusp (length value))) (read-only-vector value))
			    ((and (typep value '(simple-array (unsigned-byte 8) (*))) (plusp (length value)))
			     (read-only-bytevector value))
			    (t value)))))
    (:primitive-ref (primitive-operator (node-field x 1)))
    (:lexical-ref
     (let ((gensym (node-field x 2)))
       (if (member gensym *unassigned* :test #'eq)
	   ;; a letrec variable read by an init before it's assigned
	   (list (core "%guile-assigned") (lexical gensym) (quoted (node-field x 1)))
	   (lexical gensym))))
    (:lexical-set (list (core "set!") (lexical (node-field x 2)) (compile-tree-il (node-field x 3))))
    (:module-ref
     (list (core "%guile-ref")
	   (quoted (make-site (node-field x 1) (node-field x 2) (truthy (node-field x 3)) :module))))
    (:module-set
     (list (core "%guile-set!")
	   (quoted (make-site (node-field x 1) (node-field x 2) (truthy (node-field x 3)) :module))
	   (compile-tree-il (node-field x 4))))
    (:toplevel-ref
     (or (unit-variable x)
	 (list (core "%guile-ref") (quoted (make-site (node-module x) (node-field x 2) nil :toplevel)))))
    (:toplevel-set
     (list (core "%guile-set!") (quoted (make-site (node-module x) (node-field x 2) nil :toplevel))
	   (compile-tree-il (node-field x 3))))
    (:toplevel-define
     (list (core "%guile-define!") (quoted (node-module x)) (quoted (node-field x 2))
	   (let ((value (node-field x 3)))
	     ;; a procedure defined at top level is named, as Guile's are
	     (if (eq (node-type value) :lambda)
		 (with-lambda-meta (node-field value 1)
				   (name-lambda (node-field value 1) (compile-lambda (node-field value 2)))
				   t)
		 (compile-tree-il value)))))
    (:conditional
     (list (core "if") (compile-test (node-field x 1)) (compile-tree-il (node-field x 2))
	   (compile-tree-il (node-field x 3))))
    (:call (let* ((f (node-field x 1)) (args (node-field x 2))
		  (resolved (resolved-primitive f args))
		  (inline-op (and (not resolved) (resolved-inline-op f args)))
		  (bytevector-op (and (not resolved) (not inline-op) (resolved-bytevector-op f args)))
		  (body (inline-body-position f (length args))))
	     (when resolved
	       (return-from compile-tree-il (compile-resolved-primitive resolved args)))
	     (when inline-op
	       (return-from compile-tree-il (compile-inline-op inline-op (mapcar #'compile-tree-il args))))
	     (when bytevector-op
	       (return-from compile-tree-il
		 (list* (core (car bytevector-op)) (quoted (cdr bytevector-op))
			(mapcar #'compile-tree-il args))))
	     ;; a prompt's or fluid binding's body: inline in Guile
	     (cons (compile-tree-il f)
		   (loop for a in args for i from 0
			 collect (if (and (eql i body) (eq (node-type a) :lambda))
				     (inline-thunk (compile-tree-il a))
				     (compile-tree-il a))))))
    (:primcall (let ((name (node-field x 1)) (args (node-field x 2)))
		 (cons (if (or (and (/= (length args) 2)
				    (member (qs:scheme-symbol-name name) '("eq?" "eqv?" "equal?") :test #'string=))
			       (and (< (length args) 2)
				    (member (qs:scheme-symbol-name name) '("=" "<" ">" "<=" ">=") :test #'string=)))
			   ;; Guile's take any number of arguments; the host's two
			   (root-reference name)
			   (primitive-operator name))
		       (mapcar #'compile-tree-il args))))
    (:seq (let ((forms '()))
	    (loop while (eq (node-type x) :seq)
		  do (push (compile-tree-il (node-field x 1)) forms)
		     (setq x (node-field x 2)))
	    (push (compile-tree-il x) forms)
	    (cons (core "begin") (nreverse forms))))
    (:lambda (let ((*unassigned* '()))	; a lambda's body runs later
	       (with-lambda-meta (node-field x 1) (name-lambda (node-field x 1) (compile-lambda (node-field x 2))))))
    (:let (compile-let x nil))
    (:fix (compile-letrec (node-field x 2) (node-field x 3) (node-field x 4)))
    (:let-values
     (list (core "call-with-values")
	   (list (core "lambda") '() (compile-tree-il (node-field x 1)))
	   (compile-lambda (node-field x 2))))
    (:prompt				; the body is a thunk, inline in Guile
     (list (core "call-with-prompt") (compile-tree-il (node-field x 2))
	   (inline-thunk (compile-tree-il (node-field x 3))) (compile-tree-il (node-field x 4))))
    (:abort
     (list* (core "apply") (core "abort-to-prompt") (compile-tree-il (node-field x 1))
	    (append (mapcar #'compile-tree-il (node-field x 2))
		    (list (compile-tree-il (node-field x 3))))))
    (:letrec (compile-letrec (node-field x 3) (node-field x 4) (node-field x 5)
			     (eq (node-field x 1) qs:false)))))

(defun assigned-gensyms (x)
  "The gensyms of the lexical variables Tree-IL X (a node, or a list of
them) assigns."
  (let ((assigned '())
	(seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
	       ;; each cons and node once: shared or circular structure in a
	       ;; field isn't walked again
	       (unless (or (atom x) (gethash x seen))
		 (setf (gethash x seen) t)
		 (walk (car x)) (walk (cdr x)))
	       (let ((type (and (not (consp x)) (node-type x))))
		 (when (and type (not (eq type :const)) (not (gethash x seen)))
		   (setf (gethash x seen) t)
		   (when (eq type :lexical-set)
		     (pushnew (node-field x 2) assigned :test #'eq))
		   ;; not the source (field 0) nor a lambda's meta (field 1)
		   (loop for i from (if (eq type :lambda) 2 1)
			   below (if (grecord-p x) (grecord-field-count x) (length (gstruct-slots x)))
			 do (walk (node-field x i)))))))
      (walk x))
    assigned))

(defun compile-letrec (gensyms vals body &optional parallel)
  ;; as psyntax's letrec* for the translator: ((lambda (v ...) (set! v e) ... body) #f ...),
  ;; which src/psyntax.lisp makes a LABELS when the e are lambdas.  A
  ;; letrec (PARALLEL) whose inits aren't all lambdas evaluates them all
  ;; before assigning any, so that an init returning twice (by a
  ;; continuation) assigns every variable again (R7RS 4.2.2).
  (when (and parallel (cdr vals) (notevery (lambda (v) (eq (node-type v) :lambda)) vals))
    (let* ((vars (mapcar #'bind-lexical gensyms))
	   (temps (mapcar (lambda (v) (declare (ignore v)) (fresh-lexical)) vars))
	   ;; every init runs before any variable is assigned
	   (vals (let ((*unassigned* (append gensyms *unassigned*)))
		   (mapcar #'compile-tree-il vals))))
      (return-from compile-letrec
	(cons (list (core "lambda") vars
		    (cons (list (core "lambda") temps
				(list* (core "begin")
				       (append (mapcar (lambda (v tmp) (list (core "set!") v tmp)) vars temps)
					       (list (compile-tree-il body)))))
			  vals))
	      (mapcar (constantly (quoted qs:unassigned)) vars)))))
  ;; letrec* of lambdas and other inits (a body defining procedures and
  ;; variables): the lambdas never assigned made a LABELS, as Guile's
  ;; fix-letrec does, and the other variables bound outside it and
  ;; assigned in order after it (a lambda made early has no effect).
  ;; Not past QSX::*LETREC-DEFINITIONS-LIMIT*, as psyntax's bodies: one
  ;; LABELS of psyntax-pp's hundreds of procedures is past arm64's branch
  ;; reach, and was interpreted
  (when (and (not parallel) (notevery (lambda (v) (eq (node-type v) :lambda)) vals))
    (let* ((assigned (assigned-gensyms (cons body vals)))
	   (fixed (loop for g in gensyms for v in vals
			collect (and (eq (node-type v) :lambda) (not (member g assigned :test #'eq))))))
      (when (some #'identity fixed)
	(let* ((vars (mapcar #'bind-lexical gensyms))
	       ;; each init compiled once, for either layout: an init reads
	       ;; the variables from its own on checked, as below
	       (inits (loop for v in vals for rest on gensyms
			    collect (let ((*unassigned* (append rest *unassigned*)))
				      (compile-tree-il v))))
	       (sets (mapcar (lambda (v e) (list (core "set!") v e)) vars inits)))
	  (flet ((part (keep) (loop for s in sets for f in fixed when (eq (and f t) keep) collect s)))
	    (return-from compile-letrec
	      (if (<= (qsx::tree-size inits) qsx::*letrec-definitions-limit*)
		  (let ((lambda-sets (part t)) (other-sets (part nil)))
		    (cons (list (core "lambda") (mapcar #'second other-sets)
				(cons (list (core "lambda") (mapcar #'second lambda-sets)
					    (list* (core "begin")
						   (append lambda-sets other-sets (list (compile-tree-il body)))))
				      (mapcar (constantly (quoted qs:false)) lambda-sets)))
			  (mapcar (constantly (quoted qs:unassigned)) other-sets)))
		  (cons (list (core "lambda") vars
			      (list* (core "begin") (append sets (list (compile-tree-il body)))))
			(mapcar (constantly (quoted qs:unassigned)) vars)))))))))
  (let* ((vars (mapcar #'bind-lexical gensyms))
	 (all-lambdas (every (lambda (v) (eq (node-type v) :lambda)) vals))
	 ;; letrec*: an init may read the variables before it, not the
	 ;; ones from its own on (reads inside lambdas, which run later,
	 ;; aren't checked)
	 (vals (loop for v in vals
		     for rest on gensyms
		     collect (let ((*unassigned* (if all-lambdas *unassigned* (append rest *unassigned*))))
			       (compile-tree-il v)))))
    (cons (list (core "lambda") vars
		(list* (core "begin")
		       (append (mapcar (lambda (v e) (list (core "set!") v e)) vars vals)
			       (list (compile-tree-il body)))))
	  ;; the LABELS case (all lambdas) as psyntax makes it, with #f
	  (mapcar (constantly (quoted (if all-lambdas qs:false qs:unassigned))) vars))))

(defvar *boolean-lexicals* '()
  "The gensyms of the variables bound to what can't be #nil, where that's
known (COMPILE-LET).")

(defun compile-test (x)
  "Test X of a conditional.  Emacs Lisp's nil, #nil, is false to Guile's
if, though it isn't #f: a test that might be #nil goes through
%guile-true, which makes it #f.  The calls of predicates (name?) and
comparisons can't return it.  Of a conditional or a let in the test (an
and, an or) only what it ends in does, so that the optimizer sees through
it."
  (case (node-type x)
    (:conditional
     (list (core "if") (compile-test (node-field x 1)) (compile-test (node-field x 2))
	   (compile-test (node-field x 3))))
    (:let (compile-let x t))
    (t (let ((core (compile-tree-il x)))
	 (if (boolean-node-p x) core (list (core "%guile-true") core))))))

(defun lexical-ref-p (x gensym)
  (and (eq (node-type x) :lexical-ref) (eq (node-field x 2) gensym)))

(defun mentions-lexical-p (x gensym)
  "Whether GENSYM is anywhere in Tree-IL X."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
	       (cond ((eq x gensym) t)
		     ((consp x)
		      (loop for rest on x
			    thereis (and (not (gethash rest seen))
					 (progn (setf (gethash rest seen) t)
						(or (walk (car rest))
						    (and (cdr rest) (atom (cdr rest)) (walk (cdr rest))))))))
		     ((and (node-type x) (not (gethash x seen)))
		      (setf (gethash x seen) t)
		      (loop for i from 1 below (if (grecord-p x) (grecord-field-count x) (length (gstruct-slots x)))
			    thereis (walk (node-field x i)))))))
      (walk x))))

(defun compile-let (x test)
  "Tree-IL let X; as a test (COMPILE-TEST), if TEST.  An or's, (let ((v A))
(if v v B)), says of V that it can't be #nil where A can't, or in a test
where V, #f for #nil, isn't used in B."
  (let* ((gensyms (node-field x 2)) (inits (node-field x 3)) (body (node-field x 4))
	 (v (and gensyms (null (cdr gensyms)) (eq (node-type body) :conditional) (car gensyms)))
	 (or-p (and v (lexical-ref-p (node-field body 1) v) (lexical-ref-p (node-field body 2) v)))
	 (boolean (and or-p (or (boolean-node-p (car inits))
				(and test (not (mentions-lexical-p (node-field body 3) v))))))
	 (vals (mapcar (if (and boolean test) #'compile-test #'compile-tree-il) inits))
	 (vars (mapcar #'bind-lexical gensyms))
	 (compile (if test #'compile-test #'compile-tree-il)))
    (cons (list (core "lambda") vars
		(if boolean
		    ;; (in B, V might have been assigned)
		    (list (core "if")
			  (let ((*boolean-lexicals* (cons v *boolean-lexicals*)))
			    (compile-test (node-field body 1)))
			  (let ((*boolean-lexicals* (cons v *boolean-lexicals*)))
			    (funcall compile (node-field body 2)))
			  (funcall compile (node-field body 3)))
		    (funcall compile body)))
	  vals)))

(defun boolean-node-p (x)
  (flet ((predicate-name-p (name)
	   (and (symbolp name)
		(let ((s (qs:scheme-symbol-name name)))
		  (or (char= (char s (1- (length s))) #\?)
		      (member s '("not" "<" ">" "<=" ">=" "=") :test #'string=))))))
    (case (node-type x)
      (:const (not (eq (node-field x 1) *elisp-nil*)))
      ((:lambda :void) t)
      (:lexical-ref (and (member (node-field x 2) *boolean-lexicals*) t))
      (:primcall (predicate-name-p (node-field x 1)))
      (:call (let ((f (node-field x 1)))
	       (case (node-type f)
		 (:primitive-ref (predicate-name-p (node-field f 1)))
		 ((:toplevel-ref :module-ref)
		  (or (predicate-name-p (node-field f 2))
		      ;; a pair or #f
		      (and (member (node-field f 2) '("memq" "memv")
				   :test (lambda (name s) (and (symbolp name) (string= (qs:scheme-symbol-name name) s))))
			   (resolved-primitive f (node-field x 2))
			   t))))))
      (:conditional (and (boolean-node-p (node-field x 2)) (boolean-node-p (node-field x 3))))
      (t nil))))

(defun inline-body-position (f nargs)
  "Which argument of a call of F with NARGS arguments is a body Guile
compiles inline: call-with-prompt's thunk, with-fluid*'s."
  (let ((name (case (node-type f)
		((:toplevel-ref :module-ref) (qs:scheme-symbol-name (node-field f 2)))
		(:primitive-ref (qs:scheme-symbol-name (node-field f 1))))))
    (cond ((null name) nil)
	  ((and (string= name "call-with-prompt") (= nargs 3)) 1)
	  ((and (member name '("with-fluid*" "with-dynamic-state") :test #'string=) (plusp nargs))
	   (1- nargs)))))

(defparameter +inline-body-name+ "%inline-body"
  "The name an inline thunk's machine is made with (NAME-LAMBDA).")

(defun inline-thunk (thunk)
  "THUNK, compiled, marked as code that is inline in its caller in Guile
(a prompt's or fluid binding's body), whose frames a backtrace leaves out."
  (list (core "%guile-inline")
	(name-lambda (list (cons (ssym "name") (ssym +inline-body-name+))) thunk)))

(defparameter *frame-keeping-procedures*
  '("call-with-prompt" "with-fluid*" "with-fluids*" "with-dynamic-state")
  "Procedures that are instructions in the caller in Guile (a prompt, a
fluid binding), whose frame stays while their body runs: a tail call of
one keeps the caller's frame, for backtraces (src/continuations.lisp).")

(defun keep-frame-operator-p (op)
  (let ((name (cond ((and (consp op) (symbolp (car op))
			  (string-equal (symbol-name (car op)) "%guile-ref")
			  (qsx::quote-form-p (cadr op)) (site-p (cadr (cadr op))))
		     (let ((n (site-name (cadr (cadr op))))) (and (symbolp n) (qs:scheme-symbol-name n))))
		    ((symbolp op) (string-downcase (symbol-name op)))
		    (t (qsx::primitive-name op)))))
    (and name (member name *frame-keeping-procedures* :test #'string=) t)))

(setq qsx::*keep-frame-operator-p* 'keep-frame-operator-p)

(defun name-lambda (meta lambda)
  "LAMBDA, a compiled lambda, with the name META gives it (if any) as the
first expression of its body: a constant, '(:procedure-name . name),
which the transformation for full continuations makes the name of its
machine, for backtraces (src/continuations.lisp), and which otherwise
does nothing."
  (let ((name (loop for entry in (if (listp meta) meta '())
		    when (and (consp entry) (symbolp (car entry))
			      (string= (qs:scheme-symbol-name (car entry)) "name")
			      (symbolp (cdr entry)) (cdr entry))
		      return (cdr entry))))
    ;; a lambda with properties (an arglist): the lambda inside named
    (when (and (consp lambda) (eq (car lambda) (core "%guile-with-meta")))
      (return-from name-lambda
	(list* (car lambda) (name-lambda meta (second lambda)) (cddr lambda))))
    (if (and name (consp lambda) (eq (car lambda) (core "lambda")) (consp (cddr lambda)))
	(let ((body (caddr lambda)) (marker (quoted (cons :procedure-name name))))
	  ;; into a sequence, not around it: long sequences are cut into
	  ;; chunks (src/continuations.lisp), which a nested one wouldn't be
	  (list (core "lambda") (cadr lambda)
		(if (and (consp body) (eq (car body) (core "begin")))
		    (list* (core "begin") marker (cdr body))
		    (list (core "begin") marker body))))
	lambda)))

(defun with-lambda-meta (meta lambda &optional named)
  "LAMBDA, compiled, given the properties in META, the lambda's metadata
alist, that procedure-documentation and procedure-name read: its
documentation, and if NAMED its name."
  (let ((props (loop for entry in (if (listp meta) meta '())
		     when (and (consp entry) (symbolp (car entry))
			       (let ((key (qs:scheme-symbol-name (car entry))))
				 (or (string= key "documentation")
				     (and named (string= key "name")))))
		       collect entry)))
    (cond ((null props) lambda)
	  ;; one with properties already (an arglist): all of them
	  ((and (consp lambda) (eq (car lambda) (core "%guile-with-meta")))
	   (list (core "%guile-with-meta") (second lambda)
		 (quoted (append props (cadr (third lambda))))))
	  (t (list (core "%guile-with-meta") lambda (quoted props))))))

(defun compile-lambda (case)
  (cond ((not (node-type case))
	 ;; no clauses: an error whatever the arguments
	 (list (core "lambda") (core "~args") (list (core "%guile-arity-error"))))
	((and (simple-case-p case) (not (node-type (node-field case 8))))
	 (let* ((req (length (node-field case 1)))
		(gensyms (node-field case 6))
		(vars (mapcar #'bind-lexical gensyms))
		(formals (if (truthy (node-field case 3))
			     (append (subseq vars 0 req) (nth req vars))
			     vars)))
	   (list (core "lambda") formals (compile-tree-il (node-field case 7)))))
	(t (let* ((args (fresh-lexical))
		  (lambda (list (core "lambda") args (compile-clauses case args)))
		  (arglist (if (not (node-type (node-field case 8)))
			       (clause-arglist case)
			       (clauses-arglist case))))
	     ;; one clause with optional or keyword arguments: its shape, for
	     ;; procedure-arguments and procedure-minimum-arity
	     (if arglist
		 (list (core "%guile-with-meta") lambda (quoted (list (cons (ssym "arglist") arglist))))
		 lambda)))))

(defun clause-arglist (case)
  "CASE's arguments as Guile's arglist property gives them: (required
optional keywords allow-other-keys? rest), the counts of required and
optional ones, keywords as (keyword . index)."
  (let* ((req (length (node-field case 1)))
	 (opt (if (truthy (node-field case 2)) (length (node-field case 2)) 0))
	 (rest (node-field case 3))
	 (kw-spec (node-field case 4))
	 (gensyms (node-field case 6)))
    (list req opt
	  (if (truthy kw-spec)
	      (loop for (keyword nil var) in (cdr kw-spec)
		    collect (cons keyword (or (position var gensyms) 0)))
	      '())
	  (if (and (truthy kw-spec) (truthy (car kw-spec))) qs:true qs:false)
	  (if (truthy rest) rest qs:false))))

(defun clauses-arglist (case)
  "The arglist of a case-lambda: the arities of all its clauses, as one
(so that Guile's analyzer's arity check, through procedure-minimum-arity,
takes every clause's calls): the fewest required arguments, optional ones
up to the most any clause takes, a rest argument if any clause has one."
  (let ((min-req nil) (max-args 0) (rest nil))
    (loop for c = case then (node-field c 8)
	  while (node-type c)
	  do (let* ((req (length (node-field c 1)))
		    (opt (if (truthy (node-field c 2)) (length (node-field c 2)) 0)))
	       (setq min-req (if min-req (min min-req req) req)
		     max-args (max max-args (+ req opt)))
	       (when (or (truthy (node-field c 3)) (truthy (node-field c 4)))
		 (setq rest (or rest (if (truthy (node-field c 3)) (node-field c 3) (ssym "rest")))))))
    (list (or min-req 0) (- max-args (or min-req 0)) '() qs:false (or rest qs:false))))

(defun simple-case-p (case)
  (and (not (truthy (node-field case 2))) (not (truthy (node-field case 4)))))

(defun compile-clauses (case args)
  (if (not (node-type case))
      (list (core "%guile-arity-error"))
      (let* ((req (length (node-field case 1)))
	     (opt (if (truthy (node-field case 2)) (length (node-field case 2)) 0))
	     (rest (truthy (node-field case 3)))
	     (kw (truthy (node-field case 4)))
	     (test (cond (rest (list (core "%guile-nargs>=") args req))
			 ;; and, if another clause follows, no more positional
			 ;; arguments than it takes
			 ((and kw (node-type (node-field case 8)))
			  (list (core "%guile-keywords-fit?") args req opt))
			 (kw (list (core "%guile-nargs>=") args req))
			 (t (list (core "%guile-nargs-between") args req (+ req opt))))))
	(list (core "if") test
	      (compile-clause case args)
	      (compile-clauses (node-field case 8) args)))))

(defun compile-clause (case args)
  "Bind CASE's variables from the list ARGS, in order: required,
optional, rest, keywords, each optional's and keyword's initializer
evaluated in the scope of those before it."
  (let* ((req (length (node-field case 1)))
	 (opt (if (truthy (node-field case 2)) (length (node-field case 2)) 0))
	 (rest (truthy (node-field case 3)))
	 (kw-spec (node-field case 4))
	 (kw (and (truthy kw-spec) (cdr kw-spec)))
	 (allow-other-keys (and (truthy kw-spec) (truthy (car kw-spec))))
	 (inits (node-field case 5))
	 (gensyms (node-field case 6))
	 (body (node-field case 7)))
    (labels ((bind (var value tail-var tail-value inner)
	       ;; ((lambda (var tail-var) inner) value tail-value)
	       (list (list (core "lambda") (list var tail-var) inner) value tail-value))
	     (bind-from (i tail)
	       (cond ((< i req)
		      (let ((var (bind-lexical (pop gensyms))) (next (fresh-lexical)))
			(bind var (list (core "car") tail) next (list (core "cdr") tail)
			      (bind-from (1+ i) next))))
		     ((< i (+ req opt))
		      (let* ((init (compile-tree-il (pop inits)))
			     (var (bind-lexical (pop gensyms)))
			     (next (fresh-lexical))
			     (present (if kw
					  (list (core "%guile-positional?") tail)
					  (list (core "pair?") tail))))
			(bind var (list (core "if") present (list (core "car") tail) init)
			      next (list (core "if") present (list (core "cdr") tail) tail)
			      (bind-from (1+ i) next))))
		     (t (keywords tail))))
	     (keywords (tail)
	       (let ((rest-var (and rest (bind-lexical (pop gensyms))))
		     (check (cond (kw (list (core "%guile-check-keywords") tail
					    (quoted (mapcar #'car kw))
					    (quoted (if allow-other-keys qs:true qs:false))
					    (quoted (if rest qs:true qs:false))))
				  ((not rest) (list (core "%guile-check-no-more") tail)))))
		 (let ((inner (bind-keywords tail)))
		   (when rest-var
		     (setq inner (list (list (core "lambda") (list rest-var) inner) tail)))
		   (if check (list (core "begin") check inner) inner))))
	     (bind-keywords (tail)
	       (if (null kw)
		   (compile-tree-il body)
		   (let* ((spec (pop kw))
			  (init (compile-tree-il (pop inits)))
			  (var (bind-lexical (pop gensyms)))
			  (value (fresh-lexical)))
		     ;; ((lambda (value) ((lambda (var) inner) (if (eq? value unbound) init value)))
		     ;;  (%guile-keyword-ref tail 'kw))
		     (list (list (core "lambda") (list value)
				 (list (list (core "lambda") (list var) (bind-keywords tail))
				       (list (core "if")
					     (list (core "eq?") value (quoted +unbound+))
					     init value)))
			   (list (core "%guile-keyword-ref") tail (quoted (car spec))))))))
      (bind-from 0 args))))

;;; Helpers the compiled code calls

;;; Cross-form knowledge for the continuation transformation
;;; (src/continuations.lisp, *SAFE-OPERATOR-HOOK*): a reference to a
;;; top-level variable of a declarative module (Guile's default: its
;;; bindings are defined once, which Guile's own compiler relies on too)
;;; that holds a procedure proved unable to capture is safe to call
;;; without a frame.

(defun site-module-object (site)
  (ecase (site-kind site)
    (:toplevel (site-module site))
    (:module (resolve-module* (site-module site)))))

(defparameter *procedure-parameter-names*
  '("F" "FN" "PROC" "PROCEDURE" "THUNK" "PRED" "PREDICATE" "LESS" "HASH" "ASSOC" "HANDLER"
    "KONS" "CMP" "COMPARE" "TEST" "BEFORE" "AFTER" "BODY" "CONSUMER" "PRODUCER" "READER"
    "WRITER" "GETTER" "SETTER" "INIT-PROC" "PRE-UNWIND-HANDLER" "PROMPT-HANDLER" "K")
  "Parameter names of Guile mode's primitives that are procedures they
may call: a primitive with none of them is taken to call none.")

(defvar *safe-primitive-functions* nil
  "Primitive functions that call no procedure, so can't capture: the
host's that the continuation transformation knows don't, and Guile mode's
own with no parameter named as a procedure.  Made on first use.")

(defun safe-primitive-functions ()
  (or *safe-primitive-functions*
      (let ((table (make-hash-table :test 'eq)))
	;; the root module's values of the host primitives' names (not
	;; QSX:HOST-REF, which would define a name it doesn't find: quote!)
	(maphash (lambda (name kind)
		   (declare (ignore kind))
		   (unless (member name qsx::*calling-primitives* :test #'string=)
		     (let* ((v (module-variable* :root (ssym name)))
			    (f (and v (gvariable-value v))))
		       (when (functionp f) (setf (gethash f table) t)))))
		 (qsx::primitive-names))
	(maphash (lambda (name f)
		   (declare (ignore name))
		   (when (functionp f)
		     (let ((parameters (ignore-errors (sb-kernel:%fun-lambda-list f))))
		       (when (and (listp parameters)
				  (notany (lambda (p)
					    (let ((p (if (consp p) (car p) p)))
					      (and (symbolp p)
						   (member (symbol-name p) *procedure-parameter-names* :test #'string=))))
					  parameters))
			 (setf (gethash f table) t)))))
		 *guile-primitives*)
	(setq *safe-primitive-functions* table))))

(defvar *r7rs-error* nil "(scheme base)'s error, once it's defined.")

(defun raising-procedure-p (value)
  "Whether VALUE is one of the root's procedures that raise a
non-continuable exception (error, throw, scm-error): a handler can't
return to their caller, so a call of one needn't be a capture site, as
--racket's raising natives aren't (src/racket/linklet/compiler.lisp)."
  (and (functionp value)
       (or (eq value *r7rs-error*)
	   (loop for name in '("error" "throw" "scm-error")
		 thereis (eq value (root-value name))))))

(defun known-site-variable (site)
  "SITE's variable, if it exists already."
  ;; only what's resolved already: resolving a module may load it, and
  ;; compile, and come back here
  (or (site-variable site)
      (and (eq (site-kind site) :toplevel)
	   (or (eq (site-module site) :root) (module-p* (site-module site)))
	   (module-variable* (site-module site) (site-name site)))
      (and (eq (site-kind site) :module)
	   (let ((m (existing-module (site-module site) (site-public site))))
	     (and m (module-variable* m (site-name site)))))))

(defun safe-site-p (site)
  "Whether SITE's variable holds a procedure that can't capture, and
will: a primitive (Guile's compiler, too, takes the root module's
primitives as they are), or a procedure the continuation transformation
proved safe, defined in a declarative module."
  (let ((v (known-site-variable site)))
    (and v
	 (let ((value (gvariable-value v)))
	   (and (functionp value)
		(or (gethash value (safe-primitive-functions))
		    (raising-procedure-p value)
		    (settled-site-p site v)
		    (and (gethash value qsx::*safe-functions*)
			 (let ((m (cond ((eq (site-module site) :root) qs:false)
					((eq (site-kind site) :module) (or (existing-module (site-module site) nil) qs:false))
					(t (site-module-object site))))
			       (declarative (root-value "module-declarative?")))
			   (and (module-p* m) declarative (truthy (funcall declarative m)))))))))))

(defvar *guarded-procedures* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "A W of GUARD-DEFINITION (src/continuations.lisp) -> the sites of the
variables whose procedures it calls: it can't capture while each holds
a procedure that can't (%guile-note-guarded).")

(defvar *safety-in-progress* '()
  "The variables GVARIABLE-SAFE-P-SLOWLY is judging: one met again is
taken as safe (procedures that call each other, each guarded).")

(defun guard-site-holds-p (site)
  "Whether a guarded procedure's guard (%guile-note-guarded's) holds: SITE's
variable holds a safe procedure; (site . name), a fast NAME
(FAST-LIST-PROCEDURES); (site :parametric mask nargs), a procedure a call
passing safe procedures in MASK's positions calls frameless
(SITE-PARAMETRIC)."
  (cond ((atom site) (let ((w (resolve-site-for-guard site))) (and w (gvariable-safe-p w))))
	((stringp (cdr site))
	 (let ((w (resolve-site-for-guard (car site))))
	   (when w (setf (gvariable-asked w) t))
	   (and w (not (gvariable-restless-p w))
		(member (gvariable-value w) (fast-list-procedures (cdr site)) :test #'eq))))
	(t (destructuring-bind (s kind mask nargs) site
	     (declare (ignore kind))
	     (site-parametric-p s mask nargs)))))

;;; What holds for good (units.lisp).  A variable that its module's file
;;; defines once and never assigns, in a declarative module, is fixed; a
;;; procedure of one can't capture if it calls nothing but such, and a
;;; call of it by another file's code needs no guard then.  The code kept
;;; for that file rests on it: what was assumed is checked when it's
;;; loaded (%guile-check-settled).

(defvar *settled* nil
  "While a file's forms are compiled: a list, headed by :SETTLED, of the
variables found settled, (module name kind).  NIL: nothing is assumed.")

(defun fixed-site-p (site)
  "Whether what SITE refers to stays so: no definition can come before
an imported one."
  (or (not (eq (site-kind site) :toplevel))
      (eq (site-module site) :root)
      (and *unit-module* (eq (site-module site) *unit-module*))
      (let ((declarative (root-value "module-declarative?")) (m (site-module site)))
	(and (module-p* m) declarative (truthy (funcall declarative m))))))

(defun settled-guard-p (guard)
  "Whether a guarded procedure's GUARD (GUARD-SITE-HOLDS-P) holds for good."
  (let* ((site (if (consp guard) (car guard) guard)) (v (resolve-site-for-guard site)))
    (and v (fixed-site-p site)
	 (cond ((atom guard) (or (gethash (gvariable-value v) (safe-primitive-functions))
				 (raising-procedure-p (gvariable-value v))
				 (settled-variable-p v)))
	       ((stringp (cdr guard)) (and (member (gvariable-value v) (fast-list-procedures (cdr guard)) :test #'eq) t))
	       (t (destructuring-bind (kind mask nargs) (cdr guard)
		    (declare (ignore kind))
		    (or (settled-variable-p v) (settled-parametric-p v mask nargs))))))))

(defvar *parametric-procedures* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "A parametric procedure (its M) -> (F mask nargs guards): F frameless
given safe procedures in MASK's positions (a bit each) and NARGS
arguments, while its GUARDS hold (GUARD-SITE-HOLDS-P).")

(defun settled-variable-p (v)
  "Whether fixed variable V holds a procedure that can't capture, for good."
  (and (gvariable-fixed v)
       (let ((value (gvariable-value v)))
	 (and (functionp value)
	      (or (gethash value qsx::*safe-functions*)
		  (member v *safety-in-progress* :test #'eq)
		  (let ((guards (gethash value *guarded-procedures*))
			(*safety-in-progress* (cons v *safety-in-progress*)))
		    (and guards (every #'settled-guard-p guards))))
	      t))))

(defun settled-parametric-p (v mask nargs)
  "Whether fixed variable V holds a procedure that can't capture, for good,
when it's passed NARGS arguments, safe procedures in MASK's positions."
  (and (gvariable-fixed v)
       (let ((entry (gethash (gvariable-value v) *parametric-procedures*)))
	 (and entry
	      (destructuring-bind (f needs count guards) entry
		(declare (ignore f))
		(and (= count nargs) (zerop (logandc2 needs mask))
		     (or (member v *safety-in-progress* :test #'eq)
			 (let ((*safety-in-progress* (cons v *safety-in-progress*)))
			   (every #'settled-guard-p guards)))
		     t))))))

(defun note-settled (v kind)
  (when (gvariable-fixed v)
    (pushnew (list (car (gvariable-fixed v)) (cdr (gvariable-fixed v)) kind) (cdr *settled*) :test #'equal))
  t)

(defun settled-site-p (site v)
  "Whether SITE's variable V holds a procedure that can't capture for good."
  (and *settled* (fixed-site-p site) (settled-variable-p v) (note-settled v :safe)))

(defun settled-call-p (call)
  "For QSX::*SAFE-CALL-HOOK*: whether CALL is of a fixed variable's
procedure that can't capture passed the safe procedures it is."
  (let* ((site (reference-site (car call)))
	 (v (and *settled* site (ignore-errors (known-site-variable site))))
	 (nargs (length (cdr call))))
    (and v (functionp (gvariable-value v)) (fixed-site-p site)
	 (or (and (= nargs 2) (qsx::safe-procedure-p (second call))
		  (or (member (gvariable-value v) *fast-maps* :test #'eq)
		      (member (gvariable-value v) *fast-for-eachs* :test #'eq))
		  t)
	     (let ((mask (loop for a in (cdr call) for i below 62
			       when (qsx::safe-procedure-p a) sum (ash 1 i))))
	       (and (plusp mask) (settled-parametric-p v mask nargs)
		    (note-settled v (list mask nargs))))))))

(defun settled-list-call (call)
  "For QSX::*DIRECT-CALL-HOOK*: (%guile-map1 f list) for CALL, map's or
for-each's (FAST-LIST-PROCEDURES) of a procedure that can't capture."
  (let* ((site (and *settled* (= (length call) 3) (reference-site (car call))))
	 (v (and site (fixed-site-p site) (ignore-errors (known-site-variable site))))
	 (name (and v (cond ((member (gvariable-value v) *fast-maps* :test #'eq) "%guile-map1")
			    ((member (gvariable-value v) *fast-for-eachs* :test #'eq) "%guile-for-each1")))))
    (and name (qsx::safe-procedure-p (second call)) (cons (core name) (cdr call)))))

(defun gvariable-safe-p-slowly (v x)
  ;; noted before the value is read: a change after this is counted
  (unless (gvariable-asked v)
    (setf (gvariable-asked v) t)
    (setq x (gvariable-value v)))
  (let ((epoch *procedure-epoch*))
    (cond
      ((gvariable-restless-p v) nil)
      ((and (eq x (gvariable-safe-for v)) (gvariable-safe-alone v))
       (setf (gvariable-safe-epoch v) epoch)
       (gvariable-safe v))
      ((member v *safety-in-progress* :test #'eq) t)
      (t
       (let* ((alone (or (not (functionp x))
			 (gethash x (safe-primitive-functions))
			 (gethash x qsx::*safe-functions*)
			 (raising-procedure-p x)))
	      (safe (and (functionp x)
			 (or alone
			     (let ((sites (gethash x *guarded-procedures*)))
			       (and sites
				    (let ((*safety-in-progress* (cons v *safety-in-progress*)))
				      (every #'guard-site-holds-p sites)))))
			 t)))
	 ;; what to call, for the call this check precedes, always; what was
	 ;; found of another value goes with it
	 (setf (gvariable-safe-alone v) nil)
	 (let ((entry (and safe (gethash x qsx::*frameless-entries*))))
	   (setf (gvariable-safe-f v) (if entry (car entry) x)
		 (gvariable-safe-nargs v) (if entry (cdr entry) -1)))
	 ;; kept only if nothing changed meanwhile, and not while judging a
	 ;; cycle (what it found assumed something)
	 (when (and (= epoch *procedure-epoch*) (or alone (null *safety-in-progress*)))
	   (setf (gvariable-safe v) safe (gvariable-safe-for v) x (gvariable-safe-epoch v) epoch
		 (gvariable-safe-alone v) (and alone t)))
	 safe)))))

(declaim (inline gvariable-safe-p))
(defun gvariable-safe-p (v)
  "Whether variable V holds a procedure that can't capture (a primitive,
one the continuation transformation proved safe, or a guarded one whose
callees' variables do): known for its value as last asked unless a
procedure-valued variable has changed since, else found again."
  (let ((x (gvariable-value v)))
    (if (and (eq x (gvariable-safe-for v)) (= (gvariable-safe-epoch v) *procedure-epoch*))
	(gvariable-safe v)
	(gvariable-safe-p-slowly v x))))

;;; Parametric procedures (src/continuations.lisp, GUARD-DEFINITION): a
;;; top-level procedure that calls procedures passed to it is recorded
;;; with an F that is frameless while they're safe; a call passing safe
;;; procedures in its positions calls F, found and kept on the variable.

(defun parametric-of (v)
  "What variable V's procedure is to a call passing safe procedures: (values
F mask nargs), F the procedure itself (mask 0, nargs -1) if it's safe,
its parametric F if its guards hold, else NIL (mask -1).  Kept on V
(GVARIABLE-PARAMETRIC-FOR) as GVARIABLE-SAFE-P keeps its answer; F
always, for the call the check precedes."
  (setf (gvariable-asked v) t)
  (let ((x (gvariable-value v))
	(epoch *procedure-epoch*))
    (multiple-value-bind (f mask nargs)
	(cond ((gvariable-restless-p v) (values nil -1 -1))
	      ((member v *safety-in-progress* :test #'eq) (values nil 0 -1)) ; a cycle, as there
	      ((gvariable-safe-p v) (values (gvariable-safe-f v) 0 (gvariable-safe-nargs v)))
	      (t (let ((entry (and (functionp x) (gethash x *parametric-procedures*))))
		   (if (and entry
			    (let ((*safety-in-progress* (cons v *safety-in-progress*)))
			      (every #'guard-site-holds-p (fourth entry))))
		       (values (first entry) (second entry) (third entry))
		       (values nil -1 -1)))))
      (setf (gvariable-parametric-f v) f (gvariable-parametric-mask v) mask
	    (gvariable-parametric-nargs v) nargs)
      (when (and (null *safety-in-progress*) (= epoch *procedure-epoch*))
	(setf (gvariable-parametric-for v) x (gvariable-parametric-epoch v) epoch))
      (values f mask nargs))))

(defun site-parametric-p (site needs nargs)
  "Whether a call of SITE's variable passing safe procedures in NEEDS's
positions (a bit each) and NARGS arguments can call its PARAMETRIC-OF."
  (let ((v (resolve-site-for-guard site)))
    (and v
	 (multiple-value-bind (f mask n) (parametric-of v)
	   (declare (ignore f))
	   (and (/= mask -1) (zerop (logandc2 mask needs)) (or (= n -1) (= n nargs)))))))

(defun position-bits (positions) (reduce #'logior positions :key (lambda (i) (ash 1 i)) :initial-value 0))

(defun parametric-check-form (operator positions nargs)
  "For QSX::*PARAMETRIC-CHECK-HOOK*: ((%guile-parametric-p 'site 'bits
'nargs) . (%guile-parametric-f 'site)) if OPERATOR is (%guile-ref 'site),
a variable not holding a primitive."
  (and (reference-site operator) (not (safe-operator-form-p operator))
       (< (reduce #'max positions) 62)
       (cons (list (core "%guile-parametric-p") (cadr operator) (quoted (position-bits positions)) (quoted nargs))
	     (list (core "%guile-parametric-f") (cadr operator)))))

(defun parametric-mask-of (operator)
  "For QSX::*PARAMETRIC-MASK-HOOK*: the positions the parametric procedure
OPERATOR's variable holds now needs safe procedures in."
  (let* ((site (reference-site operator))
	 (v (and site (ignore-errors (known-site-variable site))))
	 (entry (and v (gethash (gvariable-value v) *parametric-procedures*))))
    (and entry (loop for i below 62 when (logbitp i (second entry)) collect i))))

(defun guard-site-entry (check)
  "The GUARD-SITE-HOLDS-P entry of a guarded procedure's CHECK."
  (cond ((eq (car check) (core "%guile-parametric-p"))
	 (list (cadr (cadr check)) :parametric (cadr (caddr check)) (cadr (cadddr check))))
	((guarded-calling-check-name check) (cons (cadr (cadr check)) (guarded-calling-check-name check)))
	(t (cadr (cadr check)))))

(defun parametric-note-form (w f positions nargs checks)
  "For QSX::*PARAMETRIC-NOTE-HOOK*."
  (list (core "%guile-note-parametric") w f (quoted (position-bits positions)) (quoted nargs)
	(quoted (mapcar #'guard-site-entry checks))))

;;; Downward parameters across top-level definitions (src/continuations.lisp,
;;; *DOWNWARD-FUNCTIONS*): what a call/cc's escape-only continuation
;;; assumed of a variable's procedure, checked as the call/cc is made.

(defun reference-site (operator)
  "SITE, if OPERATOR is (%guile-ref 'site), else NIL."
  (and (consp operator) (eq (car operator) (core "%guile-ref"))
       (consp (cdr operator)) (qsx::quote-form-p (cadr operator))
       (site-p (cadr (cadr operator)))
       (cadr (cadr operator))))

(defun downward-operator-flags (operator)
  "For QSX::*DOWNWARD-OPERATOR-HOOK*: the downward flags of the procedure
OPERATOR's variable holds now, if it's already resolved."
  (let* ((site (reference-site operator))
	 (v (and site (ignore-errors (known-site-variable site))))
	 (x (and v (gvariable-value v))))
    (and (functionp x) (car (gethash x qsx::*downward-functions*)))))

(defun downward-guard-form (operator i)
  (let ((site (reference-site operator)))
    (and site (list (core "%guile-downward-p") (list (core "quote") site) i))))

(defvar *downward-in-progress* '()
  "(procedure . position) pairs SITE-DOWNWARD-P is judging: one met again
is taken as downward (procedures that pass it to each other).")

(defun site-downward-p (site i)
  "Whether SITE's variable holds a procedure whose parameter I is
downward, as are the parameters it passes it to."
  (let* ((v (resolve-site-for-guard site))
	 (x (and v (progn (setf (gvariable-asked v) t) (gvariable-value v)))))
    (and (functionp x) (not (gvariable-restless-p v))
	 (let ((entry (gethash x qsx::*downward-functions*)))
	   (and entry (nth i (car entry))
		(cond ((and (eq (gvariable-downward-for v) x)
			    (= (gvariable-downward-epoch v) *procedure-epoch*)
			    (logbitp i (gvariable-downward v)))
		       t)
		      ((member (cons x i) *downward-in-progress* :test #'equal) t)
		      (t (let* ((epoch *procedure-epoch*)
				(ok (let ((*downward-in-progress* (cons (cons x i) *downward-in-progress*)))
				      (loop for (s . j) in (nth i (cdr entry))
					    always (site-downward-p s j)))))
			   ;; kept only if nothing changed meanwhile, and not
			   ;; while judging a cycle (what it found assumed something)
			   (when (and ok (null *downward-in-progress*) (= epoch *procedure-epoch*)
				      (< i (integer-length most-positive-fixnum)))
			     (unless (and (eq (gvariable-downward-for v) x) (= (gvariable-downward-epoch v) epoch))
			       (setf (gvariable-downward-for v) x (gvariable-downward-epoch v) epoch
				     (gvariable-downward v) 0))
			     (setf (gvariable-downward v) (logior (gvariable-downward v) (ash 1 i))))
			   ok))))))))

(defun guarded-note-form (value checks)
  "For QSX::*GUARDED-NOTE-HOOK*: VALUE, a guarded W, recorded with the
sites of CHECKS, its guards: GUARD-REFERENCE-FORM's, a site whose
variable must hold a safe procedure, and GUARDED-CALLING-FORM's, (site .
name), one that must hold the root's procedure NAME."
  (list (core "%guile-note-guarded") value
	(list (core "quote") (mapcar #'guard-site-entry checks))))

(defun resolve-site-for-guard (site)
  "SITE's variable, found now if it's a top-level one not yet referenced
(a guard asks before the call that would find it), else NIL."
  (or (site-variable site)
      (and (eq (site-kind site) :toplevel)
	   (let ((v (ignore-errors (site-lookup site))))
	     (when v (setf (site-variable site) v))
	     v))))

(defun guard-reference-form (operator)
  "For QSX::*GUARD-REFERENCE-HOOK*: (%guile-safe-ref-p 'site) if OPERATOR
is (%guile-ref 'site), a top-level variable's reference."
  (and (consp operator) (eq (car operator) (core "%guile-ref"))
       (consp (cdr operator)) (qsx::quote-form-p (cadr operator))
       (site-p (cadr (cadr operator)))
       ;; one known safe for good (a primitive) needs no guard
       (not (safe-operator-form-p operator))
       (list (core "%guile-safe-ref-p") (cadr operator))))

(defun self-test-form (operator w)
  "For QSX::*SELF-TEST-HOOK*: (%guile-holds-p 'site W) if OPERATOR is
(%guile-ref 'site)."
  (and (consp operator) (eq (car operator) (core "%guile-ref"))
       (consp (cdr operator)) (qsx::quote-form-p (cadr operator))
       (site-p (cadr (cadr operator)))
       (list (core "%guile-holds-p") (cadr operator) w)))

(defparameter *guarded-calling-procedures*
  '(("map" "%guile-map1" "%guile-holds-map-p") ("for-each" "%guile-for-each1" "%guile-holds-for-each-p"))
  "Procedures (FAST-LIST-PROCEDURES') a guarded procedure's call of
which, with a safe procedure and one list, is a host primitive's
(QSX::*GUARD-CALLING-HOOK*): the name, the primitive's, and its guard's.")

(defun guarded-calling-form (operator nargs)
  "For QSX::*GUARD-CALLING-HOOK*: ((%guile-holds-map-p 'site) .
\"%guile-map1\") if OPERATOR is (%guile-ref 'site), SITE's variable holds
one of FAST-LIST-PROCEDURES' maps, and NARGS is 2; for-each's likewise."
  (let* ((site (reference-site operator))
	 (v (and site (= nargs 2) (ignore-errors (known-site-variable site)))))
    (when v
      (loop for (name primitive guard) in *guarded-calling-procedures*
	    when (member (gvariable-value v) (fast-list-procedures name) :test #'eq)
	      return (cons (list (core guard) (cadr operator)) primitive)))))

(defun guarded-calling-check-name (check)
  "The procedure's name of a GUARDED-CALLING-FORM's CHECK, or NIL."
  (car (find (car check) *guarded-calling-procedures* :key (lambda (p) (core (third p))))))

(defun safe-entry-form (operator nargs)
  "For QSX::*SAFE-ENTRY-HOOK*: (%guile-safe-f 'site 'nargs)."
  (and (reference-site operator) (list (core "%guile-safe-f") (cadr operator) (quoted nargs))))

(defun safe-operator-form-p (form)
  "(%guile-ref 'site), SITE being a SAFE-SITE-P."
  (and (consp form) (eq (car form) (core "%guile-ref"))
       (consp (cdr form)) (qsx::quote-form-p (cadr form))
       (site-p (cadr (cadr form)))
       (ignore-errors (safe-site-p (cadr (cadr form))))))

(defun self-reference-form-p (form definition)
  ":READS if FORM is (%guile-ref 'site), SITE being the top-level variable
DEFINITION, (%guile-define! 'module 'name value), defines; :ASSIGNS if it
is (%guile-set! 'site value) or defines the same variable
(src/continuations.lisp, GUARD-SELF-CALLS)."
  (flet ((same-site-p (x)
	   (and (qsx::quote-form-p x) (site-p (cadr x))
		(let ((site (cadr x)))
		  (and (eq (site-kind site) :toplevel)
		       (qsx::quote-form-p (second definition)) (qsx::quote-form-p (third definition))
		       (eq (site-module site) (cadr (second definition)))
		       (eq (site-name site) (cadr (third definition))))))))
    (and (consp form) (consp (cdr form))
	 (cond ((eq (car form) (core "%guile-ref")) (and (same-site-p (cadr form)) :reads))
	       ((eq (car form) (core "%guile-set!")) (and (same-site-p (cadr form)) :assigns))
	       ((eq (car form) (core "%guile-define!"))
		(and (consp (cddr form)) (equal (cadr form) (second definition))
		     (equal (caddr form) (third definition)) :assigns))))))

(defun install-compiler-primitives ()
  (install-letrec-check)
  (setq qsx::*definition-operators* '("%guile-define!")
	qsx::*safe-operator-hook* 'safe-operator-form-p
	qsx::*self-reference-hook* 'self-reference-form-p
	qsx::*guard-reference-hook* 'guard-reference-form
	qsx::*self-test-hook* 'self-test-form
	qsx::*guard-calling-hook* 'guarded-calling-form
	qsx::*safe-call-hook* 'settled-call-p
	qsx::*direct-call-hook* 'settled-list-call
	qsx::*parametric-check-hook* 'parametric-check-form
	qsx::*safe-entry-hook* 'safe-entry-form
	qsx::*parametric-mask-hook* 'parametric-mask-of
	qsx::*parametric-note-hook* 'parametric-note-form
	qsx::*guarded-note-hook* 'guarded-note-form
	qsx::*downward-operator-hook* 'downward-operator-flags
	qsx::*downward-datum-hook* 'reference-site
	qsx::*downward-guard-hook* 'downward-guard-form)
  (qsx::register-inert-primitives
   '("%guile-<" "%guile->" "%guile-<=" "%guile->=" "%guile-=" "%guile-sub2"
     "%guile-/" "%guile-inexact" "%guile-sqrt" "%guile-abs" "%guile-positive?" "%guile-negative?"
     "%guile-sin" "%guile-cos" "%guile-tan" "%guile-atan" "%guile-make-rectangular"
     "%guile-null?" "%guile-not" "%guile-true" "%guile-symbol?"))
  ;; what they do is the standard ones', but for a wrong type's error
  (loop for (name standard) in '(("%guile-<" "<") ("%guile->" ">") ("%guile-<=" "<=") ("%guile->=" ">=")
				 ("%guile-=" "=") ("%guile-sub2" "-") ("%guile-quotient" "quotient")
				 ("%guile-remainder" "remainder") ("%guile-modulo" "modulo")
				 ("%guile-/" "/") ("%guile-inexact" "exact->inexact") ("%guile-sqrt" "sqrt")
				 ("%guile-sin" "sin") ("%guile-cos" "cos") ("%guile-tan" "tan") ("%guile-atan" "atan")
				 ("%guile-make-rectangular" "make-rectangular")
				 ("%guile-abs" "abs") ("%guile-positive?" "positive?") ("%guile-negative?" "negative?")
				 ("%guile-bv-length" "bytevector-length") ("%guile-bv-u8-ref" "bytevector-u8-ref")
				 ("%guile-bv-u8-set!" "bytevector-u8-set!"))
	do (qsx::type-primitive-as name standard))
  (qsx:defhost "%guile-downward-p" (site i) (bool (site-downward-p site i)))
  (qsx:defhost "%guile-note-guarded" (f sites)
    (setf (gethash f *guarded-procedures*) sites)
    f)
  (dolist (name '("%guile-map1" "%guile-for-each1"))
    (pushnew name qsx::*calling-primitives* :test #'string=)
    (pushnew (list name 0) qsx::*procedure-arguments* :test #'equal))
  ;; map and for-each on a proper list (else the root's, for its error),
  ;; calling F directly: no frame (F can't capture)
  ;; the guards find a variable not yet referenced, as %guile-safe-ref-p does:
  ;; only they read it
  (qsx:defhost "%guile-holds-map-p" (site)
    (let ((v (resolve-site-for-guard site)))
      (bool (and v (member (gvariable-value v) *fast-maps* :test #'eq)))))
  (qsx:defhost "%guile-holds-for-each-p" (site)
    (let ((v (resolve-site-for-guard site)))
      (bool (and v (member (gvariable-value v) *fast-for-eachs* :test #'eq)))))
  (qsx:defhost "%guile-map1" (f list)
    (if (and (functionp f) (proper-list-p list))
	(mapcar f list)
	(funcall (root-value "map") f list)))
  (qsx:defhost "%guile-for-each1" (f list)
    (if (and (functionp f) (proper-list-p list))
	(progn (dolist (x list) (funcall f x)) *unspecified*)
	(funcall (root-value "for-each") f list)))
  ;; the variable's procedure's F for NARGS arguments, else the procedure
  ;; the root's struct-ref, struct-set! and struct-vtable, under the names
  ;; the compiler calls them by (their inline cases: a record's field)
  (loop for (host . name) in '(("%guile-struct-ref" . "struct-ref") ("%guile-struct-set!" . "struct-set!")
				("%guile-struct-vtable" . "struct-vtable"))
	do (qsx:host-set! host (gethash name *guile-primitives*)))
  (qsx:defhost "%guile-make-struct/simple" (vtable &rest inits)
    (declare (dynamic-extent inits))
    (make-record-struct vtable inits "make-struct/simple"))
  (qsx:defhost "%guile-make-struct/no-tail" (vtable &rest inits)
    (declare (dynamic-extent inits))
    (make-record-struct vtable inits "make-struct/no-tail"))
  (qsx:defhost "%guile-safe-f" (site nargs)
    (let ((v (site-variable site)))
      (if (= (gvariable-safe-nargs v) nargs) (gvariable-safe-f v) (gvariable-value v))))
  (qsx:defhost "%guile-parametric-p" (site needs nargs) (bool (site-parametric-p site needs nargs)))
  (qsx:defhost "%guile-parametric-f" (site) (gvariable-parametric-f (site-variable site)))
  (qsx:defhost "%guile-note-parametric" (w f mask nargs guards)
    (setf (gethash w *parametric-procedures*) (list f mask nargs guards))
    w)
  (qsx:defhost "%guile-holds-p" (site f)
    (let ((v (resolve-site-for-guard site)))
      (bool (and v (eq (gvariable-value v) f)))))
  (qsx:defhost "%guile-safe-ref-p" (site)
    (let ((v (resolve-site-for-guard site)))
      (bool (and v (gvariable-safe-p v)))))
  (qsx:defhost "%guile-ref" (site) (site-ref site))
  (loop for (name) in *inline-root-ops*
	do (qsx:host-set! (concatenate 'string "%guile-root:" name)
			  (lambda (site x &optional (y nil y-p))
			    (if y-p (funcall (site-ref site) x y) (funcall (site-ref site) x)))))
  (qsx:defhost "%guile-bv-length" (site bv) (funcall (site-ref site) bv))
  (qsx:defhost "%guile-bv-u8-ref" (site bv k) (funcall (site-ref site) bv k))
  (qsx:defhost "%guile-bv-u8-set!" (site bv k b) (funcall (site-ref site) bv k b))
  ;; past the fixnums inlined (*GUILE-INLINE-PRIMITIVES*), flonums: the
  ;; host's arithmetic is the root procedure's for them, without its
  ;; lookup by name and its list of arguments.  Not 0 - 0.0, which is
  ;; -0.0 in Guile (see "-" in runtime.lisp).
  (qsx:defhost "%guile-sub2" (x y)
    (cond ((and (typep x 'fixnum) (typep y 'fixnum)) (- x y))
	  ((and (typep x 'double-float) (typep y '(or double-float fixnum))) (- x y))
	  ((and (typep x 'fixnum) (typep y 'double-float) (not (eql x 0))) (- x y))
	  (t (funcall (root-value "-") x y))))
  (macrolet ((comparisons (&rest pairs)
	       `(progn
		  ,@(loop for (name test) in pairs
			  collect `(qsx:defhost ,(format nil "%guile-~A" name) (x y)
				     (if (and (typep x '(or fixnum double-float)) (typep y '(or fixnum double-float)))
					 (bool (,test x y))
					 (funcall (root-value ,name) x y)))))))
    (comparisons ("<" <) (">" >) ("<=" <=) (">=" >=) ("=" =)))
  (qsx:defhost "%guile-/" (x y) (funcall (root-value "/") x y))
  (qsx:defhost "%guile-inexact" (x) (funcall (root-value "exact->inexact") x))
  (qsx:defhost "%guile-sqrt" (x) (funcall (root-value "sqrt") x))
  (qsx:defhost "%guile-abs" (x) (funcall (root-value "abs") x))
  (qsx:defhost "%guile-sin" (x) (funcall (root-value "sin") x))
  (qsx:defhost "%guile-cos" (x) (funcall (root-value "cos") x))
  (qsx:defhost "%guile-tan" (x) (funcall (root-value "tan") x))
  (qsx:defhost "%guile-atan" (x) (funcall (root-value "atan") x))
  (qsx:defhost "%guile-make-rectangular" (x y) (funcall (root-value "make-rectangular") x y))
  (qsx:defhost "%guile-positive?" (x) (funcall (root-value "positive?") x))
  (qsx:defhost "%guile-negative?" (x) (funcall (root-value "negative?") x))
  (qsx:defhost "%guile-quotient" (n d) (funcall (root-value "quotient") n d))
  (qsx:defhost "%guile-remainder" (n d) (funcall (root-value "remainder") n d))
  (qsx:defhost "%guile-modulo" (n d) (funcall (root-value "modulo") n d))
  ;; null? and not, for which Emacs Lisp's nil, #nil, counts as the empty
  ;; list and as false
  (qsx:defhost "%guile-null?" (x) (bool (or (null x) (eq x *elisp-nil*))))
  ;; symbol?: not a keyword, which is a Lisp symbol too
  (qsx:defhost "%guile-symbol?" (x) (bool (and (qs:scheme-symbol-p x) (not (keywordp x)))))
  (qsx:defhost "%guile-not" (x) (bool (or (eq x qs:false) (eq x *elisp-nil*))))
  (qsx:defhost "%guile-true" (x) (if (eq x *elisp-nil*) qs:false x))
  (qsx:defhost "%guile-append2" (x y)
    ;; lists that don't end in #nil: the host's append; else the root's,
    ;; which takes #nil as a list's end and reports the wrong type
    (if (and (proper-list-p* x) (not (nil-terminated-p y)))
	(append x y)
	(funcall (root-value "append") x y)))
  (qsx:defhost "%guile-set!" (site value) (site-set site value))
  (qsx:defhost "%guile-define!" (module name value) (define-in-module module name value))
  (qsx:defhost "%guile-fix!" (module names)
    (let ((ensure (root-value "module-ensure-local-variable!")) (home (module-slot module +module-name+)))
      (dolist (name names *unspecified*)
	(let ((v (funcall ensure module name)))
	  (setf (gvariable-fixed v) (cons home name))))))
  (qsx:defhost "%guile-check-settled" (assumed)
    (loop for (home name kind) in assumed
	  for v = (let ((m (ignore-errors (resolve-module* home)))) (and m (module-variable* m name)))
	  unless (and v (if (consp kind) (settled-parametric-p v (first kind) (second kind)) (settled-variable-p v)))
	    do (throw 'stale-code nil)))
  (qsx:defhost "%guile-unsupported" (name)
    (lambda (&rest args)
      (declare (ignore args))
      (error "Guile primitive ~A isn't supported here" (qs:scheme-symbol-name name))))
  (qsx:defhost "%guile-with-meta" (f props)
    (setf (gethash f *procedure-properties*) (append props (properties-of f)))
    (let ((name (assoc (ssym "name") props)))
      (when name (register-code-name f (cdr name))))
    f)
  (qsx:defhost "%guile-inline" (f)
    (register-code-name f :inline)
    f)
  (qsx:defhost "%guile-arity-error" ()
    (guile-error (ssym "wrong-number-of-args") qs:false "Wrong number of arguments" '()))
  (qsx:defhost "%guile-abort*" (tag args) (apply #'qsx::abort-to-prompt tag args))
  (qsx:defhost "%guile-assigned" (value name)
    (if (eq value qs:unassigned)
	(guile-error (ssym "misc-error") qs:false "Unbound variable: ~S" (list name))
	value))
  (qsx:defhost "%guile-nargs>=" (args n) (bool (nthcdr-p args n)))
  (qsx:defhost "%guile-nargs-between" (args min max)
    (let ((n (list-length args))) (bool (<= min n max))))
  (qsx:defhost "%guile-positional?" (tail) (bool (and (consp tail) (not (keywordp (car tail))))))
  (qsx:defhost "%guile-keywords-fit?" (args req opt)
    (bool (and (nthcdr-p args req)
	       (let ((tail (nthcdr req args)))
		 (loop repeat opt
		       while (and (consp tail) (not (keywordp (car tail))))
		       do (setq tail (cdr tail)))
		 (or (atom tail) (keywordp (car tail)))))))
  (qsx:defhost "%guile-check-no-more" (tail)
    (when tail (funcall (qsx:host-ref "%guile-arity-error")))
    *unspecified*)
  (qsx:defhost "%guile-check-keywords" (tail keywords allow-other rest)
    (check-keywords tail keywords (truthy allow-other) (truthy rest)))
  (qsx:defhost "%guile-keyword-ref" (tail keyword)
    ;; the last value given, as Guile's; a non-keyword (with a rest
    ;; argument) is passed over
    (let ((value +unbound+))
      (loop while (consp tail)
	    do (if (and (keywordp (car tail)) (consp (cdr tail)))
		   (progn (when (eq (car tail) keyword) (setq value (cadr tail)))
			  (setq tail (cddr tail)))
		   (setq tail (cdr tail))))
      value))
  (install-guile-inline-primitives)
  (qsx::register-primitive-names
   (loop for (name) in *inline-root-ops* collect (concatenate 'string "%guile-root:" name)))
  (qsx::register-primitive-names
   '("%guile-append2" "%guile-nil:memq" "%guile-nil:memv" "%guile-nil:assq" "%guile-nil:assv"
     "%guile-nil:length" "%guile-nil:list?" "%guile-nil:reverse" "%guile-nil:last-pair"
     "%guile-nil:append"
     "%guile-ref" "%guile-struct-ref" "%guile-struct-set!" "%guile-struct-vtable" "%guile-make-struct/simple" "%guile-make-struct/no-tail" "%guile-safe-f" "%guile-parametric-p" "%guile-parametric-f" "%guile-note-parametric" "%guile-holds-p" "%guile-holds-map-p" "%guile-holds-for-each-p" "%guile-map1" "%guile-for-each1" "%guile-safe-ref-p" "%guile-downward-p" "%guile-note-guarded" "%guile-sub2" "%guile-<" "%guile->" "%guile-<=" "%guile->=" "%guile-=" "%guile-/" "%guile-inexact" "%guile-sqrt" "%guile-abs" "%guile-sin" "%guile-cos" "%guile-tan" "%guile-atan" "%guile-make-rectangular" "%guile-positive?" "%guile-negative?" "%guile-null?" "%guile-symbol?" "%guile-not" "%guile-true" "%guile-set!" "%guile-define!" "%guile-unsupported" "%guile-arity-error"
     "%guile-bv-length" "%guile-bv-u8-ref" "%guile-bv-u8-set!"
     "%guile-quotient" "%guile-remainder" "%guile-modulo"
     "%guile-with-meta" "%guile-inline"
     "%guile-nargs>=" "%guile-nargs-between" "%guile-keywords-fit?" "%guile-positional?" "%guile-check-no-more"
     "%guile-check-keywords" "%guile-keyword-ref")))

;;; Inline code for the hottest of those helpers.  The host calls a
;;; primitive out of line; as src/psyntax.lisp's *INLINE-PRIMITIVES* do, a
;;; compiler macro on the host global's function puts the common case in
;;; the caller (a fixnum comparison, a top-level variable already found
;;; and bound) and calls the function otherwise, for its error or its
;;; lookup.  Without them a call of fib costs several full calls.

(defun note-lambda (f props cell)
  "The first closure made of a lambda in compiled code: its properties
and name are those of its code.  CELL says that they've been noted."
  (let* ((code (procedure-code f)) (name (assoc (ssym "name") props)))
    (setf (gethash code *code-properties*) props)
    (when name (register-code-name f (cdr name))))
  (setf (car cell) t)
  f)

(defun note-inline-lambda (f cell)
  (register-code-name f :inline)
  (setf (car cell) t)
  f)

(defparameter *guile-inline-primitives*
  `(("%guile-with-meta" (f props)
     (let ((cell (load-time-value (list nil))))
       (if (car cell) f (note-lambda f props cell))))
    ("%guile-inline" (f)
     (let ((cell (load-time-value (list nil))))
       (if (car cell) f (note-inline-lambda f cell))))
    ;; how many arguments a lambda* or a case-lambda's clause was given
    ("%guile-nargs-between" (args min max)
     (cond ((null args) (if (<= min 0) (load-time-value qs:true t) (load-time-value qs:false t)))
	   ((null (cdr args)) (if (<= min 1 max) (load-time-value qs:true t) (load-time-value qs:false t)))
	   (t :call)))
    ("%guile-check-no-more" (tail) (if tail :call (load-time-value *unspecified* t)))
    ("%guile-nargs>=" (args n)
     (if (or (eql n 0) (and (eql n 1) (consp args))) (load-time-value qs:true t) :call))
    ("%guile-ref" (s)
     (let ((v (site-variable (sb-ext:truly-the site s))))
       (if v
	   (let ((value (gvariable-value (sb-ext:truly-the gvariable v))))
	     (if (eq value **unbound**) :call value))
	   :call)))
    ("%guile-parametric-p" (s needs nargs)
     (let ((v (site-variable (sb-ext:truly-the site s))))
       (if (and v (eq (gvariable-value (sb-ext:truly-the gvariable v)) (gvariable-parametric-for v))
		(= (gvariable-parametric-epoch v) *procedure-epoch*))
	   (if (and (zerop (logandc2 (gvariable-parametric-mask v) needs))
		    (let ((n (gvariable-parametric-nargs v))) (or (= n -1) (= n nargs))))
	       (load-time-value qs:true t)
	       (load-time-value qs:false t))
	   :call)))
    ;; a record's field in range, and its vtable: as the root's do first
    ("%guile-struct-ref" (s i)
     (cond ((and (grecord-p s) (typep i 'fixnum) (< -1 i (grecord-field-count s))) (grecord-ref s i))
	   ;; a GOOPS instance's slot
	   ((and (gstruct-p s) (typep i 'fixnum) (< -1 i (length (gstruct-slots s)))) (svref (gstruct-slots s) i))
	   (t :call)))
    ("%guile-struct-set!" (s i v)
     (if (and (grecord-p s) (typep i 'fixnum) (< -1 i (grecord-field-count s))) (setf (grecord-ref s i) v) :call))
    ("%guile-struct-vtable" (s) (if (grecord-p s) (grecord-vtable s) :call))
    ("%guile-safe-f" (s nargs)
     (let ((v (sb-ext:truly-the gvariable (site-variable (sb-ext:truly-the site s)))))
       (if (= (gvariable-safe-nargs v) nargs) (gvariable-safe-f v) (gvariable-value v))))
    ("%guile-parametric-f" (s)
     (gvariable-parametric-f (sb-ext:truly-the gvariable (site-variable (sb-ext:truly-the site s)))))
    ("%guile-holds-p" (s f)
     (let ((v (site-variable (sb-ext:truly-the site s))))
       (if v
	   (if (eq (gvariable-value (sb-ext:truly-the gvariable v)) f)
	       (load-time-value qs:true t)
	       (load-time-value qs:false t))
	   :call)))
    ,@(loop for (guard list) in '(("%guile-holds-map-p" *fast-maps*) ("%guile-holds-for-each-p" *fast-for-eachs*))
	    collect `(,guard (s)
		      (let ((v (site-variable (sb-ext:truly-the site s))))
			(if v
			    (if (member (gvariable-value (sb-ext:truly-the gvariable v)) ,list :test #'eq)
				(load-time-value qs:true t)
				(load-time-value qs:false t))
			    :call))))
    ("%guile-safe-ref-p" (s)
     (let ((v (or (site-variable (sb-ext:truly-the site s)) (resolve-site-for-guard s))))
       (bool (and v (gvariable-safe-p (sb-ext:truly-the gvariable v))))))
    ("%guile-downward-p" (s i)
     (let ((v (site-variable (sb-ext:truly-the site s))))
       (if (and v
		(eq (gvariable-value (sb-ext:truly-the gvariable v)) (gvariable-downward-for v))
		(= (gvariable-downward-epoch v) *procedure-epoch*)
		(logbitp i (gvariable-downward v)))
	   (load-time-value qs:true t)
	   :call)))
    ("%guile-make-rectangular" (x y)
     (if (and (typep x 'double-float) (typep y 'double-float)) (complex x y) :call))
    ("%guile-sub2" (x y)
     (cond ((and (typep x 'fixnum) (typep y 'fixnum)) (- x y))
	   ((and (typep x 'double-float) (typep y 'double-float)) (- x y))
	   (t :call)))
    ,@(loop for (name test) in '(("<" <) (">" >) ("<=" <=) (">=" >=) ("=" =))
	    collect `(,(format nil "%guile-~A" name) (x y)
		      (cond ((and (typep x 'fixnum) (typep y 'fixnum)) (bool (,test x y)))
			    ((and (typep x 'double-float) (typep y 'double-float)) (bool (,test x y)))
			    (t :call))))
    ("%guile-/" (x y) (if (and (typep x 'double-float) (typep y 'double-float)) (/ x y) :call))
    ("%guile-inexact" (x)
     (cond ((typep x 'double-float) x) ((typep x 'fixnum) (coerce x 'double-float)) (t :call)))
    ;; not of a subnormal, whose root the host gets wrong (primitives.lisp)
    ("%guile-sqrt" (x)
     (if (and (typep x 'double-float) (>= x least-positive-normalized-double-float)) (sqrt x) :call))
    ,@(loop for (name op) in '(("sin" sin) ("cos" cos) ("tan" tan) ("atan" atan))
	    collect `(,(format nil "%guile-~A" name) (x) (if (typep x 'double-float) (,op x) :call)))
    ("%guile-abs" (x)
     (cond ((typep x 'double-float) (abs x)) ((typep x 'fixnum) (abs x)) (t :call)))
    ,@(loop for (name test) in '(("positive?" plusp) ("negative?" minusp))
	    collect `(,(format nil "%guile-~A" name) (x)
		      (cond ((typep x 'fixnum) (bool (,test x)))
			    ((typep x 'double-float) (bool (,test x)))
			    (t :call))))
    ;; a mutable bytevector's byte: else the site's procedure (its
    ;; errors, and its refusal of a read-only bytevector)
    ("%guile-bv-length" (s bv)
     (if (typep bv '(simple-array (unsigned-byte 8) (*))) (length bv) :call))
    ("%guile-bv-u8-ref" (s bv k)
     (if (and (typep bv '(simple-array (unsigned-byte 8) (*))) (typep k 'fixnum) (< -1 k (length bv)))
	 (aref bv k)
	 :call))
    ("%guile-bv-u8-set!" (s bv k b)
     (if (and (typep bv '(simple-array (unsigned-byte 8) (*))) (not (marked-read-only-p bv))
	      (typep k 'fixnum) (< -1 k (length bv)) (typep b '(unsigned-byte 8)))
	 (progn (setf (aref bv k) b) *unspecified*)
	 :call))
    ,@(loop for (name op) in '(("quotient" truncate) ("remainder" rem) ("modulo" mod))
	    collect `(,(format nil "%guile-~A" name) (n d)
		      (if (and (typep n 'fixnum) (typep d 'fixnum) (/= d 0))
			  (values (,op n d))
			  :call)))
    ;; *INLINE-ROOT-OPS*
    ,@(loop for (name op) in '(("+" +) ("*" *) ("-" -))
	    collect `(,(format nil "%guile-root:~A" name) (s x y)
		      (cond ((and (typep x 'fixnum) (typep y 'fixnum)) (,op x y))
			    ((and (typep x 'double-float) (typep y 'double-float)) (,op x y))
			    (t :call))))
    ,@(loop for (name test) in '(("<" <) (">" >) ("<=" <=) (">=" >=) ("=" =))
	    collect `(,(format nil "%guile-root:~A" name) (s x y)
		      (cond ((and (typep x 'fixnum) (typep y 'fixnum)) (bool (,test x y)))
			    ((and (typep x 'double-float) (typep y 'double-float)) (bool (,test x y)))
			    (t :call))))
    ,@(loop for (name op) in '(("quotient" truncate) ("remainder" rem) ("modulo" mod))
	    collect `(,(format nil "%guile-root:~A" name) (s n d)
		      (if (and (typep n 'fixnum) (typep d 'fixnum) (/= d 0)) (values (,op n d)) :call)))
    ,@(loop for (name form) in '(("1+" (+ x 1)) ("1-" (- x 1))
				 ("zero?" (bool (= x 0))) ("positive?" (bool (> x 0)))
				 ("negative?" (bool (< x 0))) ("odd?" (bool (oddp x)))
				 ("even?" (bool (evenp x))))
	    collect `(,(format nil "%guile-root:~A" name) (s x) (if (typep x 'fixnum) ,form :call)))
    ("%guile-root:/" (s x y) (if (and (typep x 'double-float) (typep y 'double-float)) (/ x y) :call))
    ("%guile-root:sqrt" (s x)
     (if (and (typep x 'double-float) (>= x least-positive-normalized-double-float)) (sqrt x) :call))
    ("%guile-root:abs" (s x)
     (cond ((typep x 'double-float) (abs x)) ((typep x 'fixnum) (abs x)) (t :call)))
    ,@(loop for (name op) in '(("sin" sin) ("cos" cos) ("tan" tan) ("atan" atan) ("exp" exp))
	    collect `(,(format nil "%guile-root:~A" name) (s x) (if (typep x 'double-float) (,op x) :call)))
    ("%guile-root:exact->inexact" (s x)
     (cond ((typep x 'double-float) x) ((typep x 'fixnum) (coerce x 'double-float)) (t :call)))
    ("%guile-root:equal?" (s x y)
     (if (eq x y) (load-time-value qs:true t) :call))
    ("%guile-map1" (f list) (if (and (functionp f) (proper-list-p list)) (mapcar f list) :call))
    ("%guile-for-each1" (f list)
     (if (and (functionp f) (proper-list-p list)) (progn (dolist (x list) (funcall f x)) *unspecified*) :call))
    ;; #nil is made once, at load, and never replaced
    ;; a pair, as most are, first: the car or cdr taken next is of one
    ("%guile-null?" (x) (bool (if (consp x) nil (or (null x) (eq x (load-time-value *elisp-nil* t))))))
    ("%guile-symbol?" (x) (bool (and (qs:scheme-symbol-p x) (not (keywordp x)))))
    ("%guile-not" (x) (bool (or (eq x (load-time-value qs:false t)) (eq x (load-time-value *elisp-nil* t)))))
    ("%guile-true" (x) (if (eq x (load-time-value *elisp-nil* t)) (load-time-value qs:false t) x)))
  "(name lambda-list body), as in QSX::*INLINE-PRIMITIVES*.")

(defun make-struct-form (global vtable inits)
  "A record's constructor, (make-struct/simple vtable init ...): the record
made in line, of a size known here (MAKE-RECORD-STRUCT's, which allocates
one it finds), if VTABLE's is a plain vtable of as many fields; else
GLOBAL's call."
  (let* ((n (length inits))
	 (vt (gensym "VTABLE"))
	 (vars (loop repeat n collect (gensym "INIT")))
	 (x (gensym "RECORD")))
    `(let ((,vt ,vtable) ,@(mapcar #'list vars inits))
       (if (and (vtable-p ,vt) (plain-vtable-p ,vt) (= (vtable-nfields ,vt) ,n)
		(not (logtest (vtable-flags ,vt) (logior +vtable-flag-vtable+ +vtable-flag-applicable+ 512))))
	   (let ((,x (sb-kernel:%new-instance (load-time-value (sb-kernel:find-layout 'grecord) t)
					      ,(+ +grecord-fields-start+ n))))
	     (setf (sb-kernel:%instance-ref ,x sb-vm:instance-data-start) ,vt)
	     ,@(loop for v in vars for i from 0 collect `(setf (grecord-ref ,x ,i) ,v))
	     ,x)
	   (funcall #',global ,vt ,@vars)))))

(defun install-guile-inline-primitives ()
  (dolist (name '("%guile-make-struct/simple" "%guile-make-struct/no-tail"))
    (let ((global (qsx:location (ssym name))))
      (setf (compiler-macro-function global)
	    (lambda (form env)
	      (declare (ignore env))
	      (if (and (not (eq (car form) 'funcall)) (<= 2 (length form) 33))
		  (make-struct-form global (cadr form) (cddr form))
		  form)))))
  (loop for (name params body) in *guile-inline-primitives*
	for global = (qsx:location (ssym name))
	do (setf (get global 'qsx::inline-primitive) t)
	   (let ((global global) (params params) (body body))
	     (setf (compiler-macro-function global)
		   (lambda (form env)
		     (declare (ignore env))
		     (let ((args (if (eq (car form) 'funcall) (cddr form) (cdr form))))
		       (if (or (eq (car form) 'funcall) (/= (length args) (length params)))
			   form		; the call in the slow path, or another arity
			   (let ((vars (mapcar (lambda (p) (gensym (symbol-name p))) params)))
			     `(let ,(mapcar #'list vars args)
				,(sublis (acons :call `(funcall #',global ,@vars)
						(mapcar #'cons params vars))
					 body))))))))))

(defun proper-list-p* (x)
  "Whether X is a list ending in (), not circular."
  (let ((slow x))
    (loop
      (cond ((null x) (return t)) ((atom x) (return nil)))
      (setq x (cdr x))
      (cond ((null x) (return t)) ((atom x) (return nil)))
      (setq x (cdr x) slow (cdr slow))
      (when (eq x slow) (return nil)))))

(defun nthcdr-p (list n)
  "Whether LIST has at least N elements."
  (loop repeat n
	do (if (consp list) (setq list (cdr list)) (return-from nthcdr-p nil)))
  t)

(defun check-keywords (tail keywords allow-other rest)
  ;; Guile skips non-keyword arguments only when there's a rest argument
  (loop while tail
	do (let ((k (car tail)))
	     (cond ((keywordp k)
		    (unless (consp (cdr tail))
		      (guile-error (ssym "keyword-argument-error") qs:false
				   "Keyword argument has no value" '() (list k)))
		    (unless (or allow-other (member k keywords))
		      (guile-error (ssym "keyword-argument-error") qs:false
				   "Unrecognized keyword" '() (list k)))
		    (setq tail (cddr tail)))
		   (rest (setq tail (cdr tail)))
		   (t (guile-error (ssym "keyword-argument-error") qs:false
				   "Invalid keyword" '() (list k))))))
  *unspecified*)

;;; ------------------------------------------------------------------
;;; The pre-expander: libguile's expand.c, for what comes before psyntax

(defvar *pre-env* '() "symbol -> gensym, the lexical variables in scope")

(defun keyword-is (x name)
  (and (symbolp x) x (not (keywordp x)) (string= (qs:scheme-symbol-name x) name)
       (not (assoc x *pre-env*))))

(defun pre-gensym (name)
  (ssym (format nil "~A-~D" (qs:scheme-symbol-name name) (incf *guile-gensym-counter*))))

(defun pre-expand (x &rest ignore)
  (declare (ignore ignore))
  (let ((*pre-env* '()))
    (pre-x x)))

(defun pre-seq (forms)
  (cond ((null forms) (make-node "void" qs:false))
	((null (cdr forms)) (pre-x (car forms)))
	(t (make-node "seq" qs:false (pre-x (car forms)) (pre-seq (cdr forms))))))

(defun pre-x (x)
  (cond ((and (symbolp x) x (not (keywordp x)) (qs:scheme-symbol-p x))
	 (let ((b (assoc x *pre-env*)))
	   (if b
	       (make-node "lexical-ref" qs:false x (cdr b))
	       (make-node "toplevel-ref" qs:false qs:false x))))
	((not (consp x)) (make-node "const" qs:false x))
	(t (let ((head (car x)))
	     (flet ((is (name) (keyword-is head name)))
	       (cond ((is "quote") (make-node "const" qs:false (cadr x)))
		     ((is "quasiquote") (pre-x (quasi (cadr x) 1)))
		     ((is "if") (make-node "conditional" qs:false (pre-x (cadr x)) (pre-x (caddr x))
					   (if (cdddr x) (pre-x (cadddr x)) (make-node "void" qs:false))))
		     ((is "define")
		      (if (consp (cadr x))
			  (pre-x (list (ssym "define") (caadr x)
				       (list* (ssym "lambda") (cdadr x) (cddr x))))
			  (make-node "toplevel-define" qs:false qs:false (cadr x)
				     (named (cadr x) (pre-x (caddr x))))))
		     ((is "set!")
		      (let ((b (assoc (cadr x) *pre-env*)))
			(if b
			    (make-node "lexical-set" qs:false (cadr x) (cdr b) (pre-x (caddr x)))
			    (make-node "toplevel-set" qs:false qs:false (cadr x) (pre-x (caddr x))))))
		     ((is "begin") (pre-seq (cdr x)))
		     ((or (is "lambda") (is "lambda*"))
		      (make-node "lambda" qs:false '() (pre-clause (cadr x) (cddr x) qs:false)))
		     ((or (is "case-lambda") (is "case-lambda*"))
		      (make-node "lambda" qs:false '()
				 (reduce (lambda (clause alt) (pre-clause (car clause) (cdr clause) alt))
					 (cdr x) :from-end t :initial-value qs:false)))
		     ((is "let")
		      (if (and (cadr x) (symbolp (cadr x)))
			  ;; named let
			  (let ((name (cadr x)) (bindings (caddr x)))
			    (pre-x `(,(ssym "letrec") ((,name (,(ssym "lambda") ,(mapcar #'car bindings) ,@(cdddr x))))
				     (,name ,@(mapcar #'cadr bindings)))))
			  (pre-let (cadr x) (cddr x))))
		     ((is "let*")
		      (if (null (cadr x))
			  (pre-let '() (cddr x))
			  (pre-let (list (car (cadr x)))
				   (list (list* (ssym "let*") (cdr (cadr x)) (cddr x))))))
		     ((or (is "letrec") (is "letrec*")) (pre-letrec (cadr x) (cddr x) (is "letrec*")))
		     ((is "and") (cond ((null (cdr x)) (make-node "const" qs:false qs:true))
				       ((null (cddr x)) (pre-x (cadr x)))
				       (t (make-node "conditional" qs:false (pre-x (cadr x))
						     (pre-x (cons head (cddr x)))
						     (make-node "const" qs:false qs:false)))))
		     ((is "or") (cond ((null (cdr x)) (make-node "const" qs:false qs:false))
				      ((null (cddr x)) (pre-x (cadr x)))
				      (t (let ((tmp (gensym-symbol "t")))
					   (pre-x `(,(ssym "let") ((,tmp ,(cadr x)))
						    (,(ssym "if") ,tmp ,tmp (,head ,@(cddr x)))))))))
		     ((is "when") (pre-x `(,(ssym "if") ,(cadr x) (,(ssym "begin") ,@(cddr x)))))
		     ((is "unless") (pre-x `(,(ssym "if") ,(cadr x) (,(ssym "if") #.qs:false #.qs:false) (,(ssym "begin") ,@(cddr x)))))
		     ((is "cond") (pre-x (expand-cond (cdr x))))
		     ((is "case") (pre-x (expand-case (cadr x) (cddr x))))
		     ((is "do") (pre-x (expand-do x)))
		     ((or (is "@") (is "@@"))
		      (if (and (keyword-is (cadr x) "primitive") (is "@@"))
			  (make-node "primitive-ref" qs:false (caddr x))
			  (make-node "module-ref" qs:false (cadr x) (caddr x) (bool (is "@")))))
		     ((is "eval-when")
		      (if (some (lambda (s) (member (qs:scheme-symbol-name s) '("eval" "load" "expand")
						    :test #'string=))
				(cadr x))
			  (pre-seq (cddr x))
			  (make-node "void" qs:false)))
		     ((and (consp head) (keyword-is (car head) "@@") (keyword-is (cadr head) "primitive"))
		      (make-node "primcall" qs:false (caddr head) (mapcar #'pre-x (cdr x))))
		     (t (make-node "call" qs:false (pre-x head) (mapcar #'pre-x (cdr x))))))))))

(defun gensym-symbol (stem) (ssym (format nil " ~A~D" stem (incf *guile-gensym-counter*))))

(defun named (name node)
  (if (eq (node-type node) :lambda)
      (make-node "lambda" qs:false (acons (ssym "name") name (node-field node 1)) (node-field node 2))
      node))

(defun quasi (x depth)
  (cond ((not (consp x))
	 (if (simple-vector-p x)
	     (list (ssym "list->vector") (quasi (coerce x 'list) depth))
	     (list (ssym "quote") x)))
	((keyword-is (car x) "unquote")
	 (if (= depth 1) (cadr x) (list (ssym "list") (list (ssym "quote") (ssym "unquote")) (quasi (cadr x) (1- depth)))))
	((keyword-is (car x) "quasiquote")
	 (list (ssym "list") (list (ssym "quote") (ssym "quasiquote")) (quasi (cadr x) (1+ depth))))
	((and (consp (car x)) (keyword-is (caar x) "unquote-splicing") (= depth 1))
	 (list (ssym "append") (cadar x) (quasi (cdr x) depth)))
	(t (list (ssym "cons") (quasi (car x) depth) (quasi (cdr x) depth)))))

(defun scan-body (body)
  "BODY with its leading internal definitions made a letrec*."
  (let ((defs '()))
    (loop while (and (consp (car body)) (keyword-is (caar body) "define"))
	  do (let ((d (pop body)))
	       (push (if (consp (cadr d))
			 (list (caadr d) (list* (ssym "lambda") (cdadr d) (cddr d)))
			 (list (cadr d) (caddr d)))
		     defs)))
    (if defs
	(list (list* (ssym "letrec*") (nreverse defs) body))
	body)))

(defun pre-body (body) (pre-seq (scan-body body)))

(defun pre-let (bindings body)
  (let* ((names (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
	 (vals (mapcar (lambda (b) (pre-x (if (and (consp b) (cdr b)) (cadr b) qs:false))) bindings))
	 (gensyms (mapcar #'pre-gensym names)))
    (let ((*pre-env* (append (mapcar #'cons names gensyms) *pre-env*)))
      (make-node "let" qs:false names gensyms vals (pre-body body)))))

(defun pre-letrec (bindings body &optional (in-order t))
  (let* ((names (mapcar #'car bindings))
	 (gensyms (mapcar #'pre-gensym names)))
    (let ((*pre-env* (append (mapcar #'cons names gensyms) *pre-env*)))
      (make-node "letrec" qs:false (if in-order qs:true qs:false) names gensyms
		 (mapcar (lambda (b) (named (car b) (pre-x (cadr b)))) bindings)
		 (pre-body body)))))

(defun pre-clause (formals body alternate)
  "A lambda-case node for FORMALS, which may have lambda*'s #:optional,
#:key, #:allow-other-keys and #:rest."
  (let ((req '()) (opt '()) (rest nil) (kw '()) (allow-other nil) (mode :req))
    (loop
      (cond ((null formals) (return))
	    ((symbolp formals) (if (keywordp formals) (return) (progn (setq rest formals) (return))))
	    (t (let ((f (pop formals)))
		 (cond ((eq f :optional) (setq mode :opt))
		       ((eq f :key) (setq mode :key))
		       ((eq f :allow-other-keys) (setq allow-other t))
		       ((eq f :rest) (setq rest (pop formals)))
		       ((eq mode :req) (push f req))
		       ((eq mode :opt) (push (if (consp f) f (list f qs:false)) opt))
		       (t (push (if (consp f) f (list f qs:false)) kw)))))))
    (setq req (nreverse req) opt (nreverse opt) kw (nreverse kw))
    ;; documentation string
    (when (and (stringp (car body)) (cdr body)) (pop body))
    (let ((*pre-env* *pre-env*) (gensyms '()) (inits '()))
      (dolist (r req)
	(let ((g (pre-gensym r))) (push (cons r g) *pre-env*) (push g gensyms)))
      (dolist (o opt)
	(push (pre-x (cadr o)) inits)
	(let ((g (pre-gensym (car o)))) (push (cons (car o) g) *pre-env*) (push g gensyms)))
      (when rest
	(let ((g (pre-gensym rest))) (push (cons rest g) *pre-env*) (push g gensyms)))
      (let ((kw-spec '()))
	(dolist (k kw)
	  (push (pre-x (cadr k)) inits)
	  (let ((g (pre-gensym (car k))))
	    (push (cons (car k) g) *pre-env*) (push g gensyms)
	    (push (list (intern (symbol-name (car k)) "KEYWORD") (car k) g) kw-spec)))
	(make-node "lambda-case" qs:false req
		   (if opt (mapcar #'car opt) qs:false)
		   (or rest qs:false)
		   (if (or kw allow-other) (cons (bool allow-other) (nreverse kw-spec)) qs:false)
		   (nreverse inits) (nreverse gensyms) (pre-body body) alternate)))))

(defun expand-cond (clauses)
  (if (null clauses)
      (list (ssym "if") qs:false qs:false)
      (let ((c (car clauses)))
	(cond ((keyword-is (car c) "else") (cons (ssym "begin") (cdr c)))
	      ((and (cdr c) (keyword-is (cadr c) "=>"))
	       (let ((tmp (gensym-symbol "c")))
		 `(,(ssym "let") ((,tmp ,(car c)))
		   (,(ssym "if") ,tmp (,(caddr c) ,tmp) ,(expand-cond (cdr clauses))))))
	      ((null (cdr c)) `(,(ssym "or") ,(car c) ,(expand-cond (cdr clauses))))
	      (t `(,(ssym "if") ,(car c) (,(ssym "begin") ,@(cdr c)) ,(expand-cond (cdr clauses))))))))

(defun expand-case (key clauses)
  (let ((tmp (gensym-symbol "k")))
    `(,(ssym "let") ((,tmp ,key))
      ,(expand-cond
	(mapcar (lambda (c)
		  (if (keyword-is (car c) "else")
		      c
		      (cons `(,(ssym "memv") ,tmp (,(ssym "quote") ,(car c))) (cdr c))))
		clauses)))))

(defun expand-do (x)
  (destructuring-bind (specs (test . result) &rest body) (cdr x)
    (let ((loop (gensym-symbol "do")))
      `(,(ssym "let") ,loop ,(mapcar (lambda (s) (list (car s) (cadr s))) specs)
	(,(ssym "if") ,test (,(ssym "begin") ,@result)
	 (,(ssym "begin") ,@body
	  (,loop ,@(mapcar (lambda (s) (if (cddr s) (caddr s) (car s))) specs))))))))
