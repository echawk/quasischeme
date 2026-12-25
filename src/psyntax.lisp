; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; psyntax: the R6RS expander as Quasischeme's front end
;;;;
;;;; vendor/psyntax/ is Ghuloum & Dybvig's portable R6RS library and
;;;; syntax-case system (2007, MIT license; see its README.txt and
;;;; README-quasischeme.md).  It is written as R6RS libraries and
;;;; distributed pre-expanded into plain R5RS core forms (a ".pp" file);
;;;; a host provides a handful of primitives and an EVAL for core forms.
;;;;
;;;; Here the host is a Quasischeme program environment, *HOST*:
;;;;
;;;;   source --psyntax--> core Scheme --translator--> Common Lisp
;;;;
;;;; psyntax does all macro expansion (syntax-case, syntax-rules,
;;;; identifier macros, libraries, phases); the translator only ever sees
;;;; lambda/if/set!/define/quote/begin/letrec and calls.  Every R6RS
;;;; library binding that isn't a macro is a "primitive": a global
;;;; variable of *HOST* with the standard name, which is what
;;;; src/r6rs/*.lisp define.

(defpackage "QUASISCHEME-PSYNTAX"
  (:nicknames "QSX")
  (:use "COMMON-LISP")
  (:export "*HOST*" "EVAL-PROGRAM" "EVAL-LIBRARY" "EVAL-TOP-LEVEL"
	   "EVAL-FORMS" "LOAD-FILE" "EXPAND" "REBUILD" "*LIBRARY-PATH*" "*SYSTEM-LIBRARY-PATH*"
	   "DEFHOST" "HOST-REF" "HOST-SET!" "MISSING-PRIMITIVES"
	   "TABLE-EXPORTS" "*LIBRARY-FORM-HOOK*" "*LIBRARY-EXTENSIONS*" "CANDIDATE-FILES" "*IMPLEMENTATION-VARIANTS*" "LOCATION" "HOST-EVAL"))

(in-package "QUASISCHEME-PSYNTAX")

(defun sym (string) (qsl:scheme-symbol string))

(defvar *optimize-off* nil
  "True to skip OPTIMIZE-CORE (src/cp0.lisp): compiling psyntax's own image.")

(defvar *host* nil
  "The program environment psyntax and the code it expands run in.")

(defvar *shared-primitives* '()
  "Host primitives that are R5RS's own (integrated) bindings; see MAKE-HOST.")

(defun set-compiler-macro (name function)
  "Make FUNCTION, of a form and an environment, NAME's compiler macro."
  #-egcl (setf (compiler-macro-function name) function)
  ;; Evergreen 0.1 has the reader but not the writer
  #+egcl (progn
	   (eval `(define-compiler-macro ,name (&whole form &environment env &rest arguments)
		    (declare (ignore arguments))
		    (funcall ,function form env)))
	   function))

(defun location (name)
  "The CL symbol holding the host global NAME (a Scheme symbol)."
  (qsl:tr "PROGRAM-VARIABLE-LOCATION" (qsl:tr "PROGRAM-ENV-ENSURE-DEFINED" *host* name)))

(defun make-lexical (name)
  "A lexical variable for core code, named NAME: uninterned, so that it
is garbage once the code is compiled.  Interned, the names compilers make
for their lexicals (Guile mode's ~N.tag, --racket's) pile up in SCHEME for
as long as the process runs, as no package lets go of a symbol."
  (let ((symbol (make-symbol name)))
    (setf (get symbol 'scheme-lexical) t)
    symbol))

(defun host-ref (name)
  (symbol-value (location (if (stringp name) (sym name) name))))

(defun host-set! (name value)
  (let* ((name (if (stringp name) (sym name) name))
	 (loc (progn
		;; A primitive shared with R5RS (see MAKE-HOST) gets its own
		;; variable before being changed, so R5RS's isn't.
		(when (member name *shared-primitives*)
		  (setq *shared-primitives* (remove name *shared-primitives*))
		  (define-builtin-alias *host* name (qsl:tr "PROGRAM-ENV-LOOKUP" *host* name))
		  (qsl:install-variable! *host* name value))
		(location name))))
    (setf (symbol-value loc) value)
    (if (functionp value)
	(qs:set-function-from-value loc)
	(unless (get loc 'qs::defined) (setf (get loc 'qs::defined) t)))
    value))

(defmacro defhost (name lambda-list &body body)
  "Define host primitive NAME (a string) as a Lisp function."
  `(host-set! ,name (lambda ,lambda-list ,@body)))

;;; ------------------------------------------------------------------
;;; The adapter: what psyntax's (psyntax system $bootstrap) and compat
;;; expect of a host (compare vendor/psyntax/scheme48.r6rs.ss).

(defun session-gensym-prefix ()
  ;; Expanded code names library globals with gensyms, and expanded
  ;; code is saved (the .pp itself, compiled libraries), so names must
  ;; not repeat across sessions: prefix with the time and a random part,
  ;; for sessions that start in the same second.
  (format nil "g$~(~36R~36R~)$" (get-universal-time)
	  (random (expt 36 4) (make-random-state t))))

(defvar *gensym-prefix* (session-gensym-prefix))
(defvar *gensym-count* 0)

;; A saved image (the command line's) is a new session each time it starts.
(uiop:register-image-restore-hook
 (lambda () (setq *gensym-prefix* (session-gensym-prefix))) nil)

(defun strip-annotations (x)
  "X with each annotation in it replaced by its stripped datum."
  (if (not qs::*annotations-made*)
      x
      (let ((seen (make-hash-table :test 'eq)))
	(labels ((walk (x)
		   (cond ((qs::annotation-p x) (qs::annotation-stripped x))
			 ((gethash x seen) x)
			 ((consp x)
			  (setf (gethash x seen) t)
			  (let ((a (walk (car x))) (d (walk (cdr x))))
			    (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))
			 ((simple-vector-p x)
			  (setf (gethash x seen) t)
			  (let ((new (map 'simple-vector #'walk x)))
			    (if (every #'eq new x) x new)))
			 (t x))))
	  (walk x)))))

(defvar *top-level-locations* (make-hash-table :test 'equal)
  "How many locations a name has been given at a top level: \"library
name\" -> count.")

(defun top-level-location-name (name library)
  "A symbol for NAME's location at the top level of LIBRARY, a library's
name, whose variables have the same ones in every process."
  (let* ((key (format nil "~{~A~^ ~} ~A" (mapcar #'princ-to-string library) (qs:scheme-symbol-name name)))
	 (n (incf (gethash key *top-level-locations* 0))))
    (intern (format nil "top$~A$~A~@[$~D~]" (qs:scheme-symbol-name name)
		    (if (equalp (mapcar #'princ-to-string library) '("quasischeme" "chez" "interaction"))
			""
			(format nil "~{~A~^-~}" (mapcar #'princ-to-string library)))
		    (and (> n 1) n))
	    "SCHEME")))

(defun install-adapter ()
  (defhost "gensym" (&rest args)
    ;; the source name, if one is given, is kept for messages about an
    ;; unbound variable (src/r6rs/conditions.lisp)
    (let ((symbol (if (cdr args)
		      (top-level-location-name (first args) (second args))
		      (intern (format nil "~A~D" *gensym-prefix* (incf *gensym-count*)) "SCHEME"))))
      (when (and args (symbolp (first args)))
	(setf (get symbol :source-name) (qs:scheme-symbol-name (first args))))
      symbol))
  (defhost "void" () qs:unspecific)
  (defhost "%letrec-check" (flag value name)
    (if (eq flag qs:false)
	(qs-r6rs::r6rs-assertion-violation
	 qs:false (format nil "attempt to reference undefined variable ~A"
			  (or (get name :source-name) (qs:scheme-symbol-name name))))
	value))
  (defhost "symbol-value" (s) (symbol-value (location s)))
  (defhost "set-symbol-value!" (s v) (host-set! s v) qs:unspecific)
  ;; the expanded code runs without the expander lock (CALL-WITH-EXPANDER-LOCK)
  (defhost "eval-core" (x) (call-without-expander-lock (lambda () (host-eval x))))
  (defhost "lisp-keyword?" (x) (qs:true? (keywordp x)))
  ;; SRFI 4's #s16(...), SRFI 88's foo:, and records (SRFI 163's array
  ;; literals)
  ;; Chez's source annotations, which psyntax looks through
  (defhost "annotation?" (x) (qs:true? (qs::annotation-p x)))
  (defhost "annotation-expression" (x) (qs::annotation-expression x))
  (defhost "annotation-stripped" (x) (qs::annotation-stripped x))
  (defhost "strip-annotations" (x) (strip-annotations x))
  (defhost "host-literal?" (x)
    ;; Chez's #!eof too: the end-of-file object is self-evaluating there
    (qs:true? (or (and (qs:numeric-vector-tag x) t) (qs:keyword-object-p x)
		  (typep x 'qs-r6rs::record) (eq x qs:eof-object))))
  (defhost "pretty-print" (x &optional (port *standard-output*))
    (let ((qs::*abbreviate-quotes* t)) (funcall qs:*scheme-write* x port))
    (terpri port) qs:unspecific))

(defparameter *closed-primitives* '("assv" "for-each")
  "Primitives whose host binding is one of the translator's integrated
built-ins but whose value the R6RS/R7RS layers replaced: OPEN-PRIMITIVES
must leave them as (primitive x), or the translator would open-code the
old built-in.")

(defparameter *chez-closed-primitives* '("map")
  "Primitives closed in the Chez mode only: map, whose arguments Chez
checks (QS-R6RS::CHECK-MAP-ARGUMENTS).")

(defvar *chez-renamed-primitives* (make-hash-table :test 'equal)
  "In the Chez mode, primitive name -> the host global that stands for it
there (src/chez/chez.lisp): Chez's checking mutators and comparisons,
and constructors that give the single empty object.  A reference to the
primitive is one to that global, so calls are direct, and inlined where
*INLINE-PRIMITIVES* says.  An entry (name . :nullary) renames only
calls with no arguments.")

(defun proper-length (l)
  "L's length if it's a proper list, else NIL."
  (loop for n from 0 for x = l then (cdr x)
	do (cond ((null x) (return n)) ((atom x) (return nil)))))

(defun chez-renamed-primitive (name nargs)
  "The host global standing for primitive NAME called with NARGS
arguments (NIL: not called) in the Chez mode, or NIL."
  (when qs:*chez-reader*
    (let ((r (gethash name *chez-renamed-primitives*)))
      (cond ((null r) nil)
	    ((consp r) (and (eql nargs 0) (car r)))
	    (t r)))))

(defun closed-primitive-p (name)
  "Whether primitive NAME (a string) is closed (*CLOSED-PRIMITIVES*,
and in the Chez mode *CHEZ-CLOSED-PRIMITIVES*)."
  (or (member name *closed-primitives* :test #'string=)
      (and qs:*chez-reader* (member name *chez-closed-primitives* :test #'string=))))

(defparameter *extended-primitives* '()
  "(name min max): closed primitives (see *CLOSED-PRIMITIVES*) whose new
value is an extension of the built-in that agrees with it when called
with MIN to MAX (NIL: any number of) arguments, as Chez's variadic fx+
does.  OPEN-PRIMITIVES still opens such calls, so they stay open-coded.")

(defun builtin-alias-name (name)
  (sym (concatenate 'string "%builtin:" (if (stringp name) name (qs:scheme-symbol-name name)))))

(defun define-builtin-alias (env name den)
  "Define %builtin:NAME in ENV as DEN, R5RS's built-in NAME, which the
translator open-codes: the host's NAME is another procedure now (an
extension of it), whose calls with the arguments the built-in takes
(*EXTENDED-PRIMITIVES*) go to the built-in still."
  (qsl:tr "PROGRAM-ENV-DEFINE!" env (builtin-alias-name name) den))

(defun builtin-alias (name)
  "%builtin:NAME if the host has it, else NAME."
  (let ((alias (builtin-alias-name name)))
    (if (qsl:binding-defined-p *host* alias) alias name)))

(defun extended-primitive-name (f)
  "The host global F, (primitive x) or psyntax's plain x, names."
  (cond ((and (consp f) (symbolp (car f)) (string= (symbol-name (car f)) "PRIMITIVE")
	      (consp (cdr f)) (symbolp (cadr f)) (null (cddr f)))
	 (cadr f))
	((and f (symbolp f)) f)))

(defun open-call-of-extended-primitive-p (form)
  (let ((f (extended-primitive-name (car form))))
    (and f
	 (let ((entry (assoc (qs:scheme-symbol-name f) *extended-primitives* :test #'string=))
	       (n (proper-length (cdr form))))
	   (and entry n (<= (second entry) n) (or (null (third entry)) (<= n (third entry))))))))

(defvar *canonical-empty* nil
  "In the Chez mode, a function of an empty vector, string or bytevector:
the single one of its kind (src/chez/host.lisp).")

(defun open-primitives (form)
  "FORM with each (primitive x) replaced by a reference to x (see
OPEN-PRIMITIVES-1), and its internal definitions made letrecs (see
DEFINITIONS-AS-LETREC)."
  (optimize-core (definitions-as-letrec (open-primitives-1 form))))

(defun open-primitives-1 (form)
  "FORM with each (primitive x) -- psyntax's reference to host global
x -- replaced by the plain variable reference x, so the translator
integrates x as it does in R5RS code ((primitive +) becomes CL's +
rather than a call through a function named PRIMITIVE).  Safe because
psyntax renames every user variable: nothing in its output can shadow a
host global."
  (cond ((atom form)
	 ;; a host global by name, as at Chez's top level
	 (let ((r (and qs:*chez-reader* (symbolp form) form (chez-renamed-primitive (qs:scheme-symbol-name form) nil))))
	   (if r (sym r) form)))
	((and qs:*chez-reader* (symbolp (car form)) (car form) (proper-length (cdr form))
	      (chez-renamed-primitive (qs:scheme-symbol-name (car form)) (proper-length (cdr form))))
	 (cons (sym (chez-renamed-primitive (qs:scheme-symbol-name (car form)) (proper-length (cdr form))))
	       (mapcar #'open-primitives-1 (cdr form))))
	((and (symbolp (car form)) (string= (symbol-name (car form)) "QUOTE"))
	 ;; '#() and "" are Chez's single empty vector and string
	 (if (and qs:*chez-reader* *canonical-empty* (consp (cdr form))
		  (typep (cadr form) '(simple-array * (0))))
	     (list (car form) (funcall *canonical-empty* (cadr form)))
	     form))
	((and (consp (car form)) (symbolp (caar form)) (string= (symbol-name (caar form)) "PRIMITIVE")
	      (consp (cdar form)) (symbolp (cadar form)) qs:*chez-reader* (proper-length (cdr form))
	      (chez-renamed-primitive (qs:scheme-symbol-name (cadar form)) (proper-length (cdr form))))
	 (cons (sym (chez-renamed-primitive (qs:scheme-symbol-name (cadar form)) (proper-length (cdr form))))
	       (mapcar #'open-primitives-1 (cdr form))))
	((open-call-of-extended-primitive-p form)
	 (cons (builtin-alias (extended-primitive-name (car form))) (mapcar #'open-primitives-1 (cdr form))))
	((and (symbolp (car form)) (string= (symbol-name (car form)) "PRIMITIVE")
	      (consp (cdr form)) (symbolp (cadr form)) (null (cddr form))
	      (chez-renamed-primitive (qs:scheme-symbol-name (cadr form)) nil))
	 (sym (chez-renamed-primitive (qs:scheme-symbol-name (cadr form)) nil)))
	((and (symbolp (car form)) (string= (symbol-name (car form)) "PRIMITIVE")
	      (consp (cdr form)) (symbolp (cadr form)) (null (cddr form))
	      (not (closed-primitive-p (qs:scheme-symbol-name (cadr form)))))
	 (cadr form))
	;; ((primitive void)), psyntax's unspecified value: the value itself
	((and (consp (car form)) (null (cdr form))
	      (symbolp (caar form)) (string= (symbol-name (caar form)) "PRIMITIVE")
	      (consp (cdar form)) (symbolp (cadar form))
	      (string= (qs:scheme-symbol-name (cadar form)) "void"))
	 (list (sym "quote") qs:unspecific))
	((eq-membership-p form)
	 ;; (memv x '(datum ...)), as case expands: memq when eqv? is eq?
	 ;; on every datum, which the translator open-codes
	 (list (sym (if (string= (qs:scheme-symbol-name (cadr (car form))) "memv") "memq" "assq"))
	       (open-primitives-1 (cadr form))
	       (caddr form)))
	(t (let ((a (open-primitives-1 (car form))) (d (open-primitives-list (cdr form))))
	     (if (and (eq a (car form)) (eq d (cdr form))) form (cons a d))))))

(defun open-primitives-list (l)
  "OPEN-PRIMITIVES-1 of each element of L (a form's arguments, say)."
  (if (consp l)
      (let ((a (open-primitives-1 (car l))) (d (open-primitives-list (cdr l))))
	(if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
      (open-primitives-1 l)))

(defun eq-membership-p (form)
  "Whether FORM is ((primitive memv) x '(datum ...)) or ((primitive assv)
x '((key . value) ...)) where no datum or key is a number but a fixnum,
so that eqv? on them is eq?."
  (and (consp form) (consp (car form))
       (symbolp (caar form)) (string= (symbol-name (caar form)) "PRIMITIVE")
       (consp (cdar form)) (symbolp (cadar form))
       (member (qs:scheme-symbol-name (cadar form)) '("memv" "assv") :test #'string=)
       (= (length form) 3)
       (let ((list (caddr form)))
	 (and (consp list) (symbolp (car list)) (string= (symbol-name (car list)) "QUOTE")
	      ;; (assv 3 (quote ((a . b) . c))) makes its own error
	      (proper-length (cadr list))
	      (let ((assv (string= (qs:scheme-symbol-name (cadar form)) "assv")))
		(every (lambda (d)
			 (let ((key (if assv (if (consp d) (car d) 0) d)))
			   (not (and (numberp key) (not (typep key 'fixnum))))))
		       (cadr list)))))))

;;; psyntax expands a body's definitions (a lambda's, a library's, a
;;; program's) as letrec*:
;;;
;;;    ((lambda (f x g) (begin (set! f (lambda ...)) (set! x ...) (set! g (lambda ...)) body ...))
;;;     '#f '#f '#f)
;;;
;;; The translator makes each such variable a Lisp variable that is
;;; assigned and closed over, so SBCL boxes it, and a call to f is a
;;; FUNCALL through the box.  A variable assigned only there, to a
;;; lambda, can be bound by a letrec instead, which the translator makes
;;; a LABELS function, called directly:
;;;
;;;    ((lambda (x) (letrec ((f (lambda ...)) (g (lambda ...))) (begin (set! x ...) body ...)))
;;;     '#f)
;;;
;;; A variable assigned only once, to one of these procedures or to a
;;; primitive, (define graph-nodes internal-graph-nodes), is replaced by
;;; it, so its calls are direct too, or open-coded.
;;;
;;; This makes f and g procedures from the start rather than when their
;;; definitions are reached, which only a body that uses a variable
;;; before its definition, an error, can tell.
;;;
;;; Procedures calling each other directly are compiled together, as one
;;; Lisp code object, where through variables each is compiled on its
;;; own; past a megabyte or so of code SBCL can't compile the object
;;; (arm64's conditional branches reach 1 MB).  So the definitions of a
;;; body bigger than *LETREC-DEFINITIONS-LIMIT* conses are left as they
;;; are: a big program's top level, but not the bodies inside it.

(defparameter *letrec-definitions-limit* 20000
  "The largest body of definitions, in conses, made a letrec.")

(defun tree-size (x)
  "The conses of code X, a quoted datum counting as one (it may be
circular, R7RS 2.4)."
  (let ((n 0))
    (loop while (consp x)
	  do (if (and (symbolp (car x)) (string= (symbol-name (car x)) "QUOTE"))
		 (return (incf n 2))
		 (incf n (1+ (tree-size (car x)))))
	     (setq x (cdr x)))
    n))

(defvar *primitive-symbols* nil)

(defvar *primitive-symbols-of* '()
  "The last cell of QS-R6RS:*PRIMITIVES* when *PRIMITIVE-SYMBOLS* was made:
a mode's DEFPRIMs add to the end of that list.")

(defvar *void-names* '("void")
  "The primitives that return the unspecified value, whatever they're given:
psyntax's own, and Racket's.")

(defvar *mode-primitive-names* '()
  "Names of primitives a mode adds that the optimizer knows something of
(TYPE-PRIMITIVE-AS, src/cptypes.lisp).")

(defun primitive-symbol-p (x)
  "Whether X names a host primitive (not a variable psyntax made)."
  (unless (and *primitive-symbols* (null (cdr *primitive-symbols-of*)))
    (setq *primitive-symbols* (make-hash-table :test 'eq))
    (dolist (name (all-primitive-names)) (setf (gethash name *primitive-symbols*) t))
    (dolist (name *void-names*) (setf (gethash (sym name) *primitive-symbols*) t))
    ;; R6RS's and the rest (fl*, fx+, f64vector-ref), which every mode has
    (setq *primitive-symbols-of* (last qs-r6rs:*primitives*))
    (dolist (p qs-r6rs:*primitives*) (setf (gethash (sym (car p)) *primitive-symbols*) t))
    (dolist (name *mode-primitive-names*) (setf (gethash (sym name) *primitive-symbols*) t))
    ;; and the optimizer's own, which it emits and then analyzes again
    ;; (src/cptypes.lisp)
    (dolist (name '("%cp-flonum?" "%cp-fixnum?" "%cp-fixnum-step?" "%cp-assume-flonum" "%cp-flonum-result" "%cp-assume-index" "%cp-assume-fixnum"
		    ;; src/cpunpack.lisp
		    "%cp-unpacking" "%cp-unpacking-count!" "%cp-unpacking-stop!" "%cp-unpack?" "%cp-unpack!" "%cp-unpacked" "%cp-unpacked-run"
		    "%cp-unpacked-length" "%cp-unpacked-ref" "%cp-unpacked-set!"
		    ;; EXPOSE-RECORDS (src/cplibrary.lisp)
		    "r7rs:record-ref" "r7rs:record-set!" "r7rs:record?" "r7rs:make-record"
		    "make-record-type-descriptor" "make-record-constructor-descriptor"
		    "record-constructor" "record-predicate" "record-accessor" "record-mutator")) (setf (gethash (sym name) *primitive-symbols*) t)))
  (gethash x *primitive-symbols*))

;;; R6RS's restriction on letrec and letrec* (11.4.6): it must be
;;; possible to evaluate each init without referring to or assigning a
;;; variable whose init hasn't been evaluated -- for letrec, any of its
;;; variables -- and an implementation must detect a violation.  The
;;; translator checks a letrec variable an init refers to directly
;;; (src/generate.scm); LETREC-CHECKS, before DEFINITIONS-AS-LETREC, the
;;; rest:
;;;
;;;  - A letrec*, psyntax's body of definitions ((lambda (v ...) (begin
;;;    (set! v init) ... body ...)) '#f ...): the body's own procedures
;;;    can run before V is defined only from a statement before V's
;;;    definition (or V's init) that refers to one of the body's
;;;    variables and isn't a lambda definition.  Such a statement may
;;;    call the procedures it mentions, the ones they mention, and so on;
;;;    a reference or assignment in it or in one of those to a variable
;;;    not yet defined when it runs checks a flag set just after that
;;;    variable's definition.  Only there: a check makes a call through
;;;    the variable, not a direct one, unless the check is beside the
;;;    call ((begin check (v arg ...))), which is how a call is checked.
;;;    A body of procedure definitions and then expressions, the usual
;;;    kind, gets no checks.  A statement that is only a reference calls
;;;    nothing; one whose value is a call of a procedure doesn't call the
;;;    lambdas that procedure returns, which are the value, but a later
;;;    statement calling the variable does: it reaches them, as the
;;;    procedure's body (so (define red-edges (make-edge-getter ...))
;;;    doesn't put checks in every edge getter).
;;;
;;;  - A letrec with an init that runs code (not a lambda, constant or
;;;    variable) or is one of its variables: a reference to one of its
;;;    variables in an init, in a procedure there included, checks a flag
;;;    set once all of them have been evaluated.

;;;
;;; psyntax gives the variables of a body of definitions a placeholder of
;;; their own, LETREC*-PLACEHOLDER-P.  LETREC-CHECKS leaves them '#f, and
;;; the passes after it take ((lambda (v ...) (begin (set! v init) ...))
;;; '#f ...) for definitions, none of which is read before it is made.
;;; A program's (let ((v #f) ...) (set! v init) ...) is as good as one
;;; when the same analysis finds no such read (R5RS's letrec macro makes
;;; these, and Guile's compiler).  When it finds one, the value read is
;;; #f and no error: the variables read are bound to (begin '#f), which
;;; those passes leave alone (QSM-0.17).

(defun letrec*-placeholder-p (x)
  "Whether X is what psyntax binds a body's variables to before their
definitions (build-letrec*, vendor/psyntax/psyntax/builders.ss)."
  (and (consp x) (consp (cdr x)) (symbolp (car x)) (string= (symbol-name (car x)) "QUOTE")
       (symbolp (cadr x)) (string= (symbol-name (cadr x)) "%LETREC*-UNDEFINED")))

(defun false-form-p (x)
  (and (consp x) (consp (cdr x)) (symbolp (car x)) (string= (symbol-name (car x)) "QUOTE")
       (eq (cadr x) qs:false)))

(defun letrec-checks (form)
  (labels ((keyword-p (x name) (and (symbolp x) (string= (symbol-name x) name)))
	   (quote-p (x) (and (consp x) (keyword-p (car x) "QUOTE")))
	   (lambda-p (x) (and (consp x) (keyword-p (car x) "LAMBDA")))
	   (set-p (s vars) (and (consp s) (keyword-p (car s) "SET!") (consp (cdr s)) (consp (cddr s))
				(member (cadr s) vars)))
	   (flag-for (v) (sym (format nil "~A%defined" (qs:scheme-symbol-name v))))
	   (check (flag v) `(,(sym "%letrec-check") ,flag ,v (,(sym "quote") ,v)))
	   ;; a check before a call or assignment of V, which needs no value
	   ;; of V: one that mentioned V would let V escape, so that the
	   ;; continuation transformation couldn't know V's calls
	   (check-only (flag v) `(,(sym "%letrec-check") ,flag (,(sym "quote") ,qs:false) (,(sym "quote") ,v)))
	   (mentioned (e table)
	     ;; the variables of TABLE (a hash set) E mentions
	     (let ((found '()))
	       (labels ((scan (e)
			  (cond ((symbolp e) (when (gethash e table) (pushnew e found)))
				((atom e))
				((quote-p e))
				(t (loop for x on e
					 do (scan (car x))
					 while (consp (cdr x)))))))
		 (scan e))
	       found))
	   (mentioned-but-returned-lambdas (lam table)
	     ;; the variables of TABLE that lambda LAM's body mentions,
	     ;; except in the lambdas it returns (in tail position)
	     (labels ((tail (e)
			(cond ((lambda-p e) '())
			      ((and (consp e) (keyword-p (car e) "IF") (consp (cdr e)) (consp (cddr e)))
			       (union (mentioned (cadr e) table)
				      (union (tail (caddr e)) (if (cdddr e) (tail (cadddr e)) '()))))
			      ((and (consp e) (keyword-p (car e) "BEGIN") (cdr e))
			       (union (mentioned (butlast (cdr e)) table) (tail (car (last e)))))
			      (t (mentioned e table)))))
	       (tail (caddr lam))))
	   (guard-references (e flags)
	     ;; E with each reference to and assignment of a variable of
	     ;; FLAGS, ((v . flag) ...), checking its flag; a call of one
	     ;; checks before the call, so that it stays a call of the
	     ;; variable (a direct call, if it's a known procedure)
	     (cond ((symbolp e) (let ((f (cdr (assoc e flags)))) (if f (check f e) e)))
		   ((atom e) e)
		   ((quote-p e) e)
		   ((and (symbolp (car e)) (assoc (car e) flags))
		    `(,(sym "begin") ,(check-only (cdr (assoc (car e) flags)) (car e))
		      (,(car e) ,@(guard-list (cdr e) flags))))
		   ((and (keyword-p (car e) "SET!") (consp (cdr e)) (assoc (cadr e) flags))
		    `(,(sym "begin") ,(check-only (cdr (assoc (cadr e) flags)) (cadr e))
		      (,(car e) ,(cadr e) ,@(guard-list (cddr e) flags))))
		   ((and (keyword-p (car e) "LAMBDA") (consp (cdr e)))
		    `(,(car e) ,(cadr e) ,@(guard-list (cddr e) flags)))
		   (t (guard-list e flags))))
	   (guard-list (l flags)
	     (if (consp l)
		 (let ((a (guard-references (car l) flags)) (d (guard-list (cdr l) flags)))
		   (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
		 l))
	   (walk (e)
	     (cond ((atom e) e)
		   ((quote-p e) e)
		   (t (let ((e (walk-list e)))
			(or (letrec*-checked e) (letrec-checked e) e)))))
	   (walk-list (l)
	     (if (consp l)
		 (let ((a (walk (car l))) (d (walk-list (cdr l))))
		   (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
		 l))
	   (letrec*-checked (e)
	     (when (and (lambda-p (car e)) (consp (cdr (car e))) (consp (cddr (car e)))
			(null (cdddr (car e))))
	       (let* ((vars (cadr (car e))) (body (caddr (car e))) (args (cdr e))
		      (definitions-p (every #'letrec*-placeholder-p args))
		      (false (list (sym "quote") qs:false))
		      (statements (if (and (consp body) (keyword-p (car body) "BEGIN"))
				      (cdr body)
				      (list body))))
		 (when (and (listp vars) vars (null (cdr (last vars)))
			    (= (length vars) (length args))
			    (or definitions-p (every #'false-form-p args)))
		   (let ((table (make-hash-table :test 'eq))
			 (index (make-hash-table :test 'eq))	; v -> where it's defined
			 (lambdas (make-hash-table :test 'eq))	; v -> its lambda, if it's defined by one
			 (made-by (make-hash-table :test 'eq))	; v -> p, if v is defined as (p arg ...), p a lambda's
			 (danger (make-hash-table :test 'eql)))	; procedure v or statement j -> vars to check there
		     (dolist (v vars) (setf (gethash v table) t))
		     (loop for s in statements for j from 0
			   do (when (and (set-p s vars) (not (gethash (cadr s) index)))
				(setf (gethash (cadr s) index) j)
				(when (lambda-p (caddr s)) (setf (gethash (cadr s) lambdas) (caddr s)))))
		     ;; a variable whose value a procedure made: the lambdas it
		     ;; returned are that value, and run when the variable is called
		     (loop for s in statements for j from 0
			   do (when (and (set-p s vars) (eql (gethash (cadr s) index) j)
					 (consp (caddr s)) (symbolp (car (caddr s)))
					 (gethash (car (caddr s)) lambdas))
				(setf (gethash (cadr s) made-by) (car (caddr s)))))
		     (flet ((undefined-at (v j)
			      ;; is V not yet defined while statement J (not a
			      ;; lambda definition) runs?
			      (let ((i (gethash v index)))
				(and i (>= i j)))))
		       ;; A statement that isn't a lambda definition runs its
		       ;; code, and may call the body's procedures it mentions,
		       ;; and those they mention, and so on: a reference in any
		       ;; of them to a variable not yet defined then is checked.
		       (loop for s in statements for j from 0
			     do (let* ((definition (and (set-p s vars) (eql (gethash (cadr s) index) j) (cadr s)))
				       (code (if definition (caddr s) s))
				       (refs (mentioned code table)))
				  (unless (or (and definition (lambda-p code)) (null refs))
				    (let ((here (remove-if-not (lambda (v) (undefined-at v j))
							       (if (and (set-p s vars) (not definition))
								   (cons (cadr s) refs)
								   refs))))
				      (when here (setf (gethash j danger) here)))
				    ;; the procedures it can reach: none if it's only a
				    ;; reference ((define x y) calls nothing).  If its
				    ;; value is a call of a procedure, the lambdas that
				    ;; procedure returns are the value, not called
				    ;; (make-edge-getter in conform's
				    ;; (define red-edges (make-edge-getter ...))).
				    (let* ((value-call (and definition (consp code) (symbolp (car code))
							    (gethash (car code) lambdas)
							    ;; and nowhere else in the statement
							    (not (member (car code) (mentioned (cdr code) table)))
							    (car code)))
					   (seen '())
					   (stack (if (symbolp code) '() (copy-list refs))))
				      (loop while stack
					    do (let* ((p (pop stack))
						      ;; calling a variable a procedure made calls
						      ;; the lambdas that procedure returned: in
						      ;; its body, which is checked if need be
						      (maker (and (not (gethash p lambdas)) (gethash p made-by))))
						 (unless (or (member p seen) (not (or (gethash p lambdas) maker)))
						   (push p seen)
						   (let* ((proc (or maker p))
							  (body-refs (if (eq p value-call)
									 (mentioned-but-returned-lambdas (gethash p lambdas) table)
									 (mentioned (caddr (gethash proc lambdas)) table))))
						     (dolist (v body-refs)
						       (when (undefined-at v j)
							 (pushnew v (gethash proc danger))))
						     (setq stack (append body-refs stack)))))))))))
		     (let ((checked '()))
		       (maphash (lambda (k vs)
				  (declare (ignore k))
				  (dolist (v vs) (unless (assoc v checked) (push (cons v (flag-for v)) checked))))
				danger)
		       (cond
			((and checked (not definitions-p))
			 ;; a program's own (let ((x #f) ...) ...), whose x may
			 ;; be read, as #f, before it is set
			 (let ((read (remove-if-not (lambda (v) (assoc v checked)) vars))
			       (rest (remove-if (lambda (v) (assoc v checked)) vars)))
			   `((,(caar e) ,read
			      ,(if rest
				   `((,(caar e) ,rest ,body) ,@(mapcar (constantly false) rest))
				   body))
			     ,@(mapcar (constantly (list (sym "begin") false)) read))))
			(checked
			 (let ((new '()))
			   (flet ((flags-of (key) (remove-if-not (lambda (c) (member (car c) (gethash key danger))) checked)))
			     (loop for s in statements for j from 0
				   do (let* ((defines (and (set-p s vars) (eql (gethash (cadr s) index) j) (cadr s)))
					     (s (cond ((and defines (gethash defines lambdas) (gethash defines danger))
						       `(,(car s) ,defines ,(guard-references (caddr s) (flags-of defines))))
						      ((gethash j danger)
						       (if defines
							   `(,(car s) ,defines ,(guard-references (caddr s) (flags-of j)))
							   (guard-references s (flags-of j))))
						      (t s))))
					(push s new)
					(let ((c (and defines (assoc defines checked))))
					  (when c (push `(,(sym "set!") ,(cdr c) (,(sym "quote") ,qs:true)) new))))))
			   ;; the flags bound outside the body's own lambda: among
			   ;; its variables, cpletrec would take a flag's set! for
			   ;; its definition and bind it there, after its checks
			   `((,(caar e) ,(mapcar #'cdr checked)
			      ((,(caar e) ,vars (,(sym "begin") ,@(nreverse new)))
			       ,@(mapcar (constantly false) args)))
			     ,@(mapcar (constantly false) checked))))
			(definitions-p
			 `(,(car e) ,@(mapcar (constantly false) args))))))))))
	   (letrec-checked (e)
	     (when (and (keyword-p (car e) "LETREC") (consp (cdr e)) (listp (cadr e)) (cadr e)
			(every (lambda (b) (and (consp b) (consp (cdr b)))) (cadr e))
			;; an init can reach a variable before all are defined
			;; only if it runs code (a call, say) or is one of them;
			;; lambdas, constants and other variables run nothing
			(some (lambda (b)
				(let ((init (cadr b)))
				  (not (or (lambda-p init) (quote-p init)
					   (and (atom init) (not (and (symbolp init) (assoc init (cadr e)))))))))
			      (cadr e)))
	       (let* ((vars (mapcar #'car (cadr e)))
		      (table (let ((h (make-hash-table :test 'eq))) (dolist (v vars h) (setf (gethash v h) t))))
		      (flag (flag-for (car vars)))
		      (flags (mapcar (lambda (v) (cons v flag)) vars)))
		 (when (some (lambda (b) (mentioned (cadr b) table)) (cadr e))
		   `((,(sym "lambda") (,flag)
		      (,(car e) ,(mapcar (lambda (b) (list (car b) (guard-references (cadr b) flags))) (cadr e))
		       (,(sym "begin") (,(sym "set!") ,flag (,(sym "quote") ,qs:true)) ,@(cddr e))))
		     (,(sym "quote") ,qs:false)))))))
    (walk form)))

(defun definitions-as-letrec (form)
  (let ((form (letrec-checks form))
	(assignments (make-hash-table :test 'eq)))
    (labels ((keyword-p (x name) (and (symbolp x) (string= (symbol-name x) name)))
	     (quote-p (x) (and (consp x) (keyword-p (car x) "QUOTE")))
	     (lambda-p (x) (and (consp x) (keyword-p (car x) "LAMBDA")))
	     (count-assignments (e)
	       (cond ((atom e))
		     ((quote-p e))
		     (t (when (and (keyword-p (car e) "SET!") (consp (cdr e)))
			  (incf (gethash (cadr e) assignments 0)))
			(loop for x on e
			      do (count-assignments (car x))
			      while (consp (cdr x))))))
	     (definition-p (s vars)
	       ;; (set! v (lambda ...)), V one of VARS assigned only here
	       (and (consp s) (keyword-p (car s) "SET!")
		    (member (cadr s) vars) (lambda-p (caddr s))
		    (= (gethash (cadr s) assignments 0) 1)))
	     (convert (e)
	       (cond ((atom e) e)
		     ((quote-p e) e)
		     (t (let ((e (map-tree e)))
			  (or (convert-body e) e)))))
	     (map-tree (e)
	       (let ((a (convert (car e)))
		     (d (if (consp (cdr e)) (map-tree (cdr e)) (cdr e))))
		 (if (and (eq a (car e)) (eq d (cdr e))) e (cons a d))))
	     (convert-body (e)
	       ;; E, the letrec* form above, converted; or NIL
	       (when (and (lambda-p (car e)) (consp (cdr (car e))) (consp (cddr (car e)))
			  (null (cdddr (car e))))
		 (let* ((vars (cadr (car e))) (body (caddr (car e))) (args (cdr e))
			(statements (if (and (consp body) (keyword-p (car body) "BEGIN"))
					(cdr body)
					(list body))))
		   (when (and (listp vars) (null (cdr (last vars)))
			      (= (length vars) (length args))
			      (every #'false-form-p args))
		     (let* ((definitions (remove-if-not (lambda (s) (definition-p s vars)) statements))
			    (definitions (and (<= (tree-size definitions) *letrec-definitions-limit*)
					      definitions))
			    (defined (mapcar #'cadr definitions))
			    (aliases (find-aliases statements vars defined)))
		       (when (or definitions aliases)
			 (let* ((statements (substitute-aliases
					     (remove-if (lambda (s) (and (consp s) (assoc (cadr s) aliases)
									 (keyword-p (car s) "SET!")
									 (symbolp (caddr s))))
							statements)
					     aliases))
				(definitions (remove-if-not (lambda (s) (and (consp s) (keyword-p (car s) "SET!")
									     (member (cadr s) defined)
									     (lambda-p (caddr s))))
							    statements))
				(rest (remove-if (lambda (s) (member s definitions)) statements))
				(others (remove-if (lambda (v) (or (member v defined) (assoc v aliases))) vars))
				(inner (let ((body (cond ((null rest) `(,(sym "quote") ,qs:unspecific))
							 ((null (cdr rest)) (car rest))
							 (t `(,(sym "begin") ,@rest)))))
					 (if definitions
					     `(,(sym "letrec")
					       ,(mapcar (lambda (s) (list (cadr s) (caddr s))) definitions)
					       ,body)
					     body))))
			   (if others
			       `((,(caar e) ,others ,inner) ,@(mapcar (lambda (v) (declare (ignore v)) `(,(sym "quote") ,qs:false)) others))
			       inner))))))))
	     (find-aliases (statements vars defined)
	       ;; ((v . w) ...) for each (set! v w), V one of VARS assigned
	       ;; only there and W one of DEFINED, a primitive, or another
	       ;; such V (resolved)
	       (let ((aliases '()))
		 (dolist (s statements)
		   (when (and (consp s) (keyword-p (car s) "SET!") (member (cadr s) vars)
			      (symbolp (caddr s)) (not (eq (cadr s) (caddr s)))
			      (= (gethash (cadr s) assignments 0) 1))
		     (let ((w (or (cdr (assoc (caddr s) aliases)) (caddr s))))
		       (when (or (member w defined) (primitive-symbol-p w))
			 (push (cons (cadr s) w) aliases)))))
		 aliases))
	     (substitute-aliases (x aliases)
	       (cond ((symbolp x) (let ((a (assoc x aliases))) (if a (cdr a) x)))
		     ((atom x) x)
		     ((quote-p x) x)
		     (t (let ((a (substitute-aliases (car x) aliases))
			      (d (substitute-aliases (cdr x) aliases)))
			  (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
      (count-assignments form)
      (convert form))))

;;; A big top-level form's own definitions go further: they become
;;; top-level definitions, of the (unique) names psyntax gave them,
;;;
;;;    (begin (define x '#f) (define f (lambda ...)) (set! x ...) (define g (lambda ...)) body ...)
;;;
;;; so that SBCL compiles each procedure on its own, where as closures
;;; over one another's variables they'd be one code object, too big to
;;; compile (see above), or to compile in reasonable time and space with
;;; full continuations.  A call to one is a call through its global
;;; function cell.

(defvar *hoisted-procedures* '()
  "The variables HOIST-DEFINITIONS last made global procedures, each
defined once and never assigned (for src/continuations.lisp).")

(defun hoist-definitions (form)
  "FORM, a top-level core form, with the definitions of its outermost
body made top-level definitions, and those of any big body run once in
that body, as (let () ...) is; or FORM if it has no such body."
  (setq *hoisted-procedures* '())
  (labels ((keyword-p (x name) (and (symbolp x) (string= (symbol-name x) name)))
	   (lambda-p (x) (and (consp x) (keyword-p (car x) "LAMBDA")))
	   (body-form-p (e)
	     ;; ((lambda (v ...) body) '#f ...)
	     (and (consp e) (lambda-p (car e)) (consp (cdr (car e))) (consp (cddr (car e)))
		  (null (cdddr (car e)))
		  (listp (cadr (car e))) (null (cdr (last (cadr (car e)))))
		  (= (length (cadr (car e))) (length (cdr e)))
		  (or (every #'letrec*-placeholder-p (cdr e)) (every #'false-form-p (cdr e)))))
	   (count-assignments (e table)
	     (cond ((atom e))
		   ((keyword-p (car e) "QUOTE"))
		   (t (when (and (keyword-p (car e) "SET!") (consp (cdr e)))
			(incf (gethash (cadr e) table 0)))
		      (loop for x on e do (count-assignments (car x) table) while (consp (cdr x))))))
	   (unwrap (e)
	     ;; ((lambda () body)), as (let () body ...) is, is body at top level
	     (loop while (and (consp e) (null (cdr e)) (lambda-p (car e))
			      (consp (cdr (car e))) (null (cadr (car e)))
			      (consp (cddr (car e))) (null (cdddr (car e))))
		   do (setq e (caddr (car e))))
	     (if (and (consp e) (keyword-p (car e) "BEGIN") (consp (cdr e)))
		 (let ((last (unwrap (car (last e)))))
		   (if (eq last (car (last e))) e `(,@(butlast e) ,last)))
		 e))
	   (hoist (e)
	     (let* ((vars (cadr (car e))) (body (caddr (car e)))
		    (statements (if (and (consp body) (keyword-p (car body) "BEGIN")) (cdr body) (list body)))
		    (counts (make-hash-table :test 'eq)))
	       (count-assignments e counts)
	       (let ((defined (loop with definitions-p = (every #'letrec*-placeholder-p (cdr e))
				    for s in statements
				    for definition-p = (and (consp s) (keyword-p (car s) "SET!") (member (cadr s) vars)
							    (lambda-p (caddr s)))
				    ;; a program's own let: only while nothing has run
				    ;; that could read one of its variables, still #f
				    while (or definitions-p definition-p)
				    when (and definition-p (= (gethash (cadr s) counts 0) 1))
				      collect (cadr s))))
		 (setq *hoisted-procedures* (append defined *hoisted-procedures*))
		 `(,@(loop for v in vars unless (member v defined)
			   collect `(,(sym "define") ,v (,(sym "quote") ,qs:false)))
		   ,@(loop for s in statements
			   append (cond ((and (consp s) (keyword-p (car s) "SET!") (member (cadr s) defined))
					 (list `(,(sym "define") ,(cadr s) ,(caddr s))))
					;; a big (let () body ...) in the body, run
					;; once where it is, is hoisted in its turn
					((> (tree-size s) *letrec-definitions-limit*)
					 (let ((h (hoist-form s)))
					   (if (eq h s) (list s) (cdr h))))
					(t (list s))))))))
	   (hoist-form (form)
	     ;; (begin form ...) of FORM's definitions and body, or FORM
	     (let ((u (unwrap form)))
	       (cond ((body-form-p u) `(,(sym "begin") ,@(hoist u)))
		     ((and (consp u) (keyword-p (car u) "BEGIN") (body-form-p (car (last u))))
		      `(,@(butlast u) ,@(hoist (unwrap (car (last u))))))
		     (t form)))))
    (hoist-form form)))

(defun open-top-level (form)
  "OPEN-PRIMITIVES for a form evaluated at top level, whose definitions
are hoisted if it's big."
  (let ((form (open-primitives-1 form)))
    (optimize-core
     (definitions-as-letrec
      (if (> (tree-size form) *letrec-definitions-limit*)
	  (hoist-definitions form)
	  (progn (setq *hoisted-procedures* '()) form))))))

(defvar *full-continuations*)		; src/continuations.lisp

;;; Shared compiled lambdas.  psyntax evaluates every macro transformer
;;; it meets -- a syntax-rules is (lambda (x) ...) -- and a macro that
;;; expands into local macros (let-syntax, define-syntax in a body), as
;;; CPS-style syntax-rules macros do, has a new transformer to evaluate
;;; at every step of every use: SRFI 257's tests evaluate 10,000, of
;;; only 149 shapes.  Compiling each with SBCL costs a millisecond or so.
;;; So a lambda form is compiled once per shape: with its bound
;;; variables renamed canonically and its quoted constants (syntax
;;; objects, mostly) taken out as parameters, it is the key to a
;;; compiled function of those constants, which each evaluation calls.

(defvar *shared-lambdas* (make-hash-table :test 'equal)
  "Canonical lambda form -> compiled function of its constants.")

(defparameter *shared-lambda-size-limit* 5000
  "The largest lambda form, in conses, compiled for sharing.")

(defparameter *shared-lambda-count-limit* 5000
  "How many compiled lambdas to keep; past this, the table is cleared.")

(defun canonical-variable (prefix n)
  (sym (format nil "%%shared-~A~D" prefix n)))

(defun canonical-lambda (form)
  "If core FORM is a lambda expression whose free variables are all
host primitives or psyntax's renamed globals, (key . constants): KEY the
form with its bound variables renamed canonically and each constant
that isn't a number, character or symbol replaced by a parameter, and
CONSTANTS those constants in order.  Otherwise NIL: anything not
understood is just not shared."
  (let ((renames (make-hash-table :test 'eq))
	(constants '())
	(count 0))
    (labels ((named (x name) (and (symbolp x) (string= (symbol-name x) name)))
	     (fail () (return-from canonical-lambda nil))
	     (bind (v)
	       (unless (and (symbolp v) v (not (gethash v renames))) (fail))
	       (setf (gethash v renames) (canonical-variable "v" (hash-table-count renames))))
	     (formals (f)
	       (cond ((null f) nil)
		     ((symbolp f) (bind f))
		     ((consp f) (let ((a (bind (car f)))) (cons a (formals (cdr f)))))
		     (t (fail))))
	     (body (forms)
	       (unless (listp forms) (fail))
	       (mapcar #'walk forms))
	     (constant (datum)
	       (if (or (numberp datum) (characterp datum) (symbolp datum))
		   (list (sym "quote") datum)
		   (progn (push datum constants)
			  (canonical-variable "c" (1- (incf count))))))
	     (walk (x)
	       (cond ((symbolp x)
		      (or (gethash x renames)
			  ;; a free variable: a host primitive, or one of
			  ;; psyntax's renamed globals (which are unique); or
			  ;; else not shared
			  (if (and x (or (find #\$ (symbol-name x)) (primitive-symbol-p x))) x (fail))))
		     ((atom x) (if (or (numberp x) (characterp x)) x (fail)))
		     ((not (symbolp (car x))) (body x)) ; an application
		     ((named (car x) "QUOTE")
		      (unless (and (consp (cdr x)) (null (cddr x))) (fail))
		      (constant (cadr x)))
		     ((named (car x) "PRIMITIVE") x)
		     ((named (car x) "LAMBDA")
		      (unless (consp (cdr x)) (fail))
		      (let ((f (formals (cadr x))))
			(list* (car x) f (body (cddr x)))))
		     ((named (car x) "CASE-LAMBDA")
		      (cons (car x)
			    (mapcar (lambda (clause)
				      (unless (consp clause) (fail))
				      (let ((f (formals (car clause))))
					(cons f (body (cdr clause)))))
				    (cdr x))))
		     ((or (named (car x) "LETREC") (named (car x) "LETREC*"))
		      (unless (and (consp (cdr x)) (listp (cadr x))) (fail))
		      (let ((names (mapcar (lambda (b) (if (consp b) (bind (car b)) (fail))) (cadr x))))
			(list* (car x)
			       (mapcar (lambda (name b) (list name (walk (cadr b)))) names (cadr x))
			       (body (cddr x)))))
		     ((or (named (car x) "IF") (named (car x) "BEGIN") (named (car x) "SET!"))
		      (cons (car x) (body (cdr x))))
		     ;; any other operator: a variable, if it's one of ours
		     (t (body x)))))
      (unless (and (consp form) (named (car form) "LAMBDA")
		   (<= (tree-size form) *shared-lambda-size-limit*))
	(fail))
      ;; compiled code differs by host and continuations mode
      (let ((key (list* *host* (and (boundp '*full-continuations*) *full-continuations*)
			(walk form))))
	(cons key (nreverse constants))))))

(defvar *definition-name* nil
  "While EVAL-TOP-LEVEL evaluates (define (name ...) ...) or (define name
(lambda ...)): NAME, a Scheme symbol, which HOST-EVAL gives the
procedure, so that it prints and shows in backtraces by its name.")

(defun named-core-lambda (form name)
  "Core lambda FORM with '(:scheme-name . NAME) first in its body, which
TRANSLATE-CORE makes the compiled function's name."
  (list (car form) (cadr form)
	(list* (sym "begin") (list (sym "quote") (cons :scheme-name name)) (cddr form))))

(defvar *check-core* nil
  "True to check that the forms the front ends make are core Scheme
(CHECK-CORE, src/check-core.lisp): QUASISCHEME_CHECK_CORE=1, read once
per process.")

(defun read-check-core ()
  (setq *check-core* (equal (uiop:getenv "QUASISCHEME_CHECK_CORE") "1")))

(read-check-core)
#+sbcl (pushnew 'read-check-core sb-ext:*init-hooks*)
#-sbcl (uiop:register-image-restore-hook 'read-check-core nil)

(declaim (inline checked-core))
(defun checked-core (form)
  "FORM, a front end's core form about to enter the back end, checked if
QUASISCHEME_CHECK_CORE=1."
  (when *check-core* (check-core form))
  form)

(defun host-eval (form)
  "Translate and evaluate core FORM in *HOST*; a lambda expression by a
compiled function shared with the others of its shape (see
CANONICAL-LAMBDA), but a definition's, which is compiled with its name."
  (checked-core form)
  (let ((name *definition-name*))
    (when (and name (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "LAMBDA")
	       (consp (cdr form)) (consp (cddr form)))
      (setq *definition-name* nil)
      (return-from host-eval (host-eval-lambda (named-core-lambda form name)))))
  (let ((shared (canonical-lambda form)))
    (if (null shared)
	(if (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "LAMBDA"))
	    (host-eval-lambda form)
	    (host-eval-1 form))
	(destructuring-bind (key . constants) shared
	  (let ((maker (gethash key *shared-lambdas*)))
	    (cond (maker (apply maker constants))
		  #+(or sbcl ccl abcl)
		  ((lazy-procedures-p)
		   (let ((host *host*) (full *full-continuations*))
		     (qs::make-pending-procedure
		      (lambda (procedure)
			(declare (ignore procedure))
			(let ((*host* host) (*full-continuations* full))
			  (apply (shared-lambda-maker key (length constants)) constants))))))
		  (t (apply (shared-lambda-maker key (length constants)) constants))))))))

(defun shared-lambda-maker (key constant-count)
  "The procedure of its CONSTANT-COUNT constants that makes the lambdas of
shape KEY (CANONICAL-LAMBDA)."
  (or (gethash key *shared-lambdas*)
      (progn
	(when (>= (hash-table-count *shared-lambdas*) *shared-lambda-count-limit*)
	  (clrhash *shared-lambdas*))
	(setf (gethash key *shared-lambdas*)
	      (host-eval-1
	       (list (sym "lambda")
		     (loop for i below constant-count collect (canonical-variable "c" i))
		     (cddr key)))))))

(defvar *top-level-self-calls*)		; src/continuations.lisp
(defvar *code-file*)			; src/code-cache.lisp
(defvar *library-code*)			; src/library-cache.lisp

;;; A top-level procedure is compiled when it's first called: most of what
;;; a big program loads never is (docs/continuations.md).

(defvar *lazy-procedures* :unknown
  "Whether a procedure a top-level form defines is compiled when it's
first called, rather than when it's defined: QUASISCHEME_LAZY_PROCEDURES=0
says not.  Read once per process.")

#+sbcl (pushnew (lambda () (setq *lazy-procedures* :unknown)) sb-ext:*init-hooks*)

(defun lazy-procedures-p ()
  #-(or sbcl ccl abcl) nil		; PENDING-PROCEDURE, src/core.lisp
  #+(or sbcl ccl abcl)
  (progn
    (when (eq *lazy-procedures* :unknown)
      (setq *lazy-procedures* (not (equal (uiop:getenv "QUASISCHEME_LAZY_PROCEDURES") "0"))))
    (and *lazy-procedures* (not *compile-file-truename*) (not (eq (evaluator) :interpret)))))

(defun lazy-procedure (transformed &optional form (file *code-file*) key)
  "The procedure of the core form that TRANSFORMED, called when it's first
needed, returns, whose free variables are top-level ones: an object that's
compiled then.  FORM is what it was transformed from, if its compiled code
may be kept (in FILE, a CODE-FILE, src/code-cache.lisp), by KEY if given."
  #-(or sbcl ccl abcl) (error "Not here: ~S" transformed)
  #+(or sbcl ccl abcl)
  (let ((host *host*) (full *full-continuations*) (code-file (and (or form key) file)))
    (qs::make-pending-procedure
     (lambda (procedure)
       (let ((*host* host) (*full-continuations* full))
	 (flet ((evaluate ()
		  (if code-file
		      (call-with-kept-code form code-file procedure
					   (lambda () (translate-core (funcall transformed) t))
					   key)
		      (eval-compiled-or-interpreted
		       (with-identity (translate-core (funcall transformed) t) `',procedure)))))
	   (handler-bind ((warning #'muffle-warning))
	     (if full (call-with-full-policy #'evaluate) (evaluate)))))))))

(defun host-eval-lambda (form)
  "The procedure of core lambda expression FORM, whose free variables are
top-level ones: transformed, translated and compiled when it's first
called (LAZY-PROCEDURES-P)."
  (if (lazy-procedures-p)
      (let ((self-calls *top-level-self-calls*))
	(lazy-procedure (lambda ()
			  (let ((*top-level-self-calls* self-calls))
			    (if *full-continuations* (transform-top-level form) (open-top-level form))))
			form))
      (host-eval-1 form)))

(defun with-identity (lisp procedure)
  "LISP, a top-level lambda's translation, with the procedure's own
identity, which a guarded definition compares its variable's value with
(GUARD-DEFINITION, #'W), taken from PROCEDURE."
  (let ((note (location (sym "%note-frameless"))) (w nil))
    (labels ((find-note (x)
	       (when (and (consp x) (not (eq (car x) 'quote)))
		 (if (and (eq (car x) note) (function-name-form-p (second x)))
		     (setq w (second (second x)))
		     (loop for y on x until w do (find-note (car y)) while (consp (cdr y))))))
	     (walk (x)
	       (cond ((or (atom x) (eq (car x) 'quote)) x)
		     ((and (eq (car x) note) (equal (second x) `(function ,w))) (second x))
		     ((equal x `(function ,w)) `(the function ,procedure))
		     (t (let ((a (walk (car x))) (d (walk (cdr x))))
			  (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
      (find-note lisp)
      (if w (walk lisp) lisp))))

(defparameter *interpret-limit* 2000000
  "The largest Lisp form, in conses, that SBCL compiles at all: past this,
its register allocation needs more than a 16 GB heap (a body of
thousands of definitions that can't be hoisted, say), so a form is
evaluated by SBCL's interpreter.")

(defvar *evaluator* nil
  "How top-level forms are evaluated, from QUASISCHEME_EVALUATOR, read
once per process: :COMPILE (the default) compiles every form with SBCL;
:AUTO interprets a form that makes no closure, which runs once, so that
compiling it costs more than it saves; :INTERPRET interprets every form.
SBCL's interpreter is sb-eval, or, in an SBCL built with
--with-sb-fasteval, sb-fasteval, which is several times faster.")

#+sbcl (pushnew (lambda () (setq *evaluator* nil)) sb-ext:*init-hooks*)

(defun evaluator ()
  (or *evaluator*
      (setq *evaluator*
	    (let ((v (uiop:getenv "QUASISCHEME_EVALUATOR")))
	      (cond ((equal v "interpret") :interpret)
		    ((equal v "auto") :auto)
		    (t :compile))))))

(defun run-once-form-p (form)
  "Whether Lisp FORM makes no closure, so that whatever it does runs once:
it has no LAMBDA, FUNCTION, FLET, LABELS or the like."
  (labels ((walk (x)
	     (cond ((symbolp x)
		    (not (member x '(lambda function flet labels macrolet #+sbcl sb-int:named-lambda))))
		   ((atom x) t)
		   ((eq (car x) 'quote) t)
		   (t (loop for y on x
			    always (and (walk (car y)) (or (listp (cdr y)) (walk (cdr y)))))))))
    (walk form)))

(defparameter *constraint-propagation-limit* 50000
  "The largest Lisp form, in conses, SBCL compiles with constraint
propagation: its sets of constraints, a bit vector per block, grow with
the square of a function's size, and one of Typed Racket's linklets took
more than 3 GB of them (CALL-WITH-SIZE-POLICY).")

(defparameter *eval-constraint-propagation-limit* 200000
  "*CONSTRAINT-PROPAGATION-LIMIT* for a form EVAL-COMPILED-OR-INTERPRETED
compiles: a program's body, which cpletrec makes one form.  Without
constraint propagation SBCL leaves out much of what it inlines (a frame's
VECTOR became a full call, consing on the heap, and the scheme benchmark
took twice as long); its body of 53,000 conses took 80 MB more to compile
with it, and 7% more time.")

(defvar *force-constraint-propagation* nil
  "True to compile with constraint propagation whatever the size: a
compile that fails without it is tried again so.")

;;; SBCL's own switch, *CONSTRAINT-PROPAGATE*, has a fault: a transform
;;; that waits for constraint propagation (DELAY-IR1-TRANSFORM), as those
;;; of TYPEP on a structure and DATA-VECTOR-REF do, is tried again only
;;; after it.  With the switch off they stay full calls, or stop the
;;; compiler ("full call to SB-C::%INSTANCE-TYPEP").  So the switch stays
;;; on, and the pass itself does nothing.
#+sbcl
(progn
  (defvar *skip-constraints* nil "True while SBCL is to leave out constraint propagation.")
  (sb-int:encapsulate 'sb-c::constraint-propagate 'skip-constraints
		      (lambda (propagate component)
			(unless *skip-constraints* (funcall propagate component))))
  ;; A transform that branches on an array's type (SCHAR of a string that
  ;; may hold base characters) leaves it to the pass to tell each branch's
  ;; reference which type it has.  Without the pass that reference is a
  ;; call of one of these, which SBCL takes for a fault of its own; let
  ;; it be a call.
  (sb-ext:without-package-locks
    (loop for (name . definition) in
	  `(("DATA-VECTOR-REF" . ,(lambda (v i) (row-major-aref v i)))
	    ("DATA-VECTOR-SET" . ,(lambda (v i x) (setf (row-major-aref v i) x)))
	    ("DATA-VECTOR-REF-WITH-OFFSET" . ,(lambda (v i offset) (row-major-aref v (+ i offset))))
	    ("DATA-VECTOR-SET-WITH-OFFSET" . ,(lambda (v i offset x) (setf (row-major-aref v (+ i offset)) x))))
	  for symbol = (find-symbol name "SB-KERNEL")
	  for info = (and symbol (sb-int:info :function :info symbol))
	  when info
	    do (setf (sb-c::fun-info-attributes info)
		     (logandc2 (sb-c::fun-info-attributes info) (sb-c::ir1-attributes sb-c::always-translatable)))
	       (unless (fboundp symbol) (setf (fdefinition symbol) definition)))))

;;; SBCL promotes what's live at a collection, and collects older
;;; generations seldom: a session that compiles a lot (412 libraries, one
;;; after another) had 900 MB in use with 200 live, and ran out of a 1 GB
;;; heap in the middle of the next compilation.
#+sbcl
(progn
  (sb-ext:defglobal *live-after-full-collection* 0)
  (declaim (type unsigned-byte *live-after-full-collection*))
  (defun make-room-to-compile ()
    "Collect everything if two fifths of the heap is in use, much of it
likely garbage: half as much again as was live the last time."
    (let ((usage (sb-kernel:dynamic-usage)))
      (when (and (> (* 5 usage) (* 2 (sb-ext:dynamic-space-size)))
		 (> (* 2 usage) (* 3 *live-after-full-collection*)))
	(sb-ext:gc :full t)
	(setf *live-after-full-collection* (sb-kernel:dynamic-usage))))))

(defun call-with-size-policy (size thunk &optional (limit *constraint-propagation-limit*))
  "Call THUNK, which compiles code whose biggest form is SIZE conses:
without SBCL's constraint propagation if that's past LIMIT (and not
*FORCE-CONSTRAINT-PROPAGATION*).  The code is as correct, its types less
well known."
  #+sbcl (make-room-to-compile)
  #+sbcl (if (and (> size limit) (not *force-constraint-propagation*))
	     (let ((*skip-constraints* t)) (funcall thunk))
	     (funcall thunk))
  #-sbcl (progn size limit (funcall thunk)))

(defun call-without-jump-tables (thunk)
  "Call THUNK, which compiles code, with SBCL's jump tables off: a CASE
of more than 2047 keys (e's errno table) fails in its assembler."
  #+sbcl (let ((sb-c::*policy* (sb-c::process-optimize-decl '(optimize (sb-c:jump-table 0)) sb-c::*policy*)))
	   (funcall thunk))
  #-sbcl (funcall thunk))

(defvar *compile-error* nil
  "The error that stopped the last compile EVAL-COMPILED-OR-INTERPRETED
or COMPILE-FORMS-CHUNK tried, or NIL.")

(defun branch-reach-error-p (c)
  "Whether C, an error compiling, is the assembler's: code past a
branch's reach (arm64's conditional branches reach 1 MB), which no
other policy makes small enough (constraint propagation, tried again
with, took more than 8 GB on Typed Racket's base-env)."
  (and (typep c 'type-error) (integerp (type-error-datum c))
       (search "-ASM::" (princ-to-string c))
       t))

(defun eval-compiled-or-interpreted (form)
  "EVAL FORM, or, if SBCL's compiler fails on it (a procedure too big for
one code object, past arm64's branch and constant reach), evaluate it
with SBCL's interpreter: nothing of it has run when compiling fails.  A
form bigger than *INTERPRET-LIMIT* is interpreted, and so is one
*EVALUATOR* says to interpret."
  #+sbcl
  (when (or (> (tree-size form) *interpret-limit*)
	    (case (evaluator)
	      (:interpret t)
	      (:auto (run-once-form-p form))))
    (return-from eval-compiled-or-interpreted
      (let ((sb-ext:*evaluator-mode* :interpret))
	(eval form))))
  #+sbcl
  (let ((form form))
    (multiple-value-bind (values failure)
	(catch 'compile-failed
	  (handler-bind ((error (lambda (c)
				  (when (and (boundp 'sb-c::*compilation*) sb-c::*compilation*
					     (not (typep c 'sb-int:simple-program-error)))
				    (setq *compile-error* c)
				    (throw 'compile-failed (values nil t))))))
	    (setq *compile-error* nil)
	    ;; the form may be evaluated by one that is interpreted (a script's
	    ;; (load ...), with QUASISCHEME_EVALUATOR=auto)
	    (values (multiple-value-list (let ((sb-ext:*evaluator-mode* :compile))
					   (call-with-size-policy (tree-size form) (lambda () (eval form))
								  *eval-constraint-propagation-limit*)))
		    nil)))
      (cond ((not failure) (values-list values))
	    ;; compiled again with constraint propagation, whatever its size:
	    ;; without it, SBCL 2.6.9 can fail ("full call to DATA-VECTOR-REF",
	    ;; a bug) on code it compiles with it (e's libraries had their
	    ;; bodies interpreted so); then without jump tables too
	    ;; (not after code past a branch's reach: BRANCH-REACH-ERROR-P)
	    ((and (not (branch-reach-error-p *compile-error*))
		  (let ((f (or (compiled-or-nil form)
			       (call-without-jump-tables (lambda () (compiled-or-nil form))))))
		    (and f (return-from eval-compiled-or-interpreted (funcall f))))))
	    (t (when (uiop:getenv "QUASISCHEME_WARN_INTERPRETED")
		 ;; the build sets it (contrib/cli/build.lisp): boot code
		 ;; interpreted runs many times slower, and silently
		 (format *error-output* "~&;; interpreted, SBCL failing to compile it (~D conses): ~A~%"
			 (tree-size form) *compile-error*))
	       (let ((sb-ext:*evaluator-mode* :interpret))
		 (eval form))))))
  #+ecl (evaluate-in-ecl form)
  #-(or sbcl ecl) (eval form))

#+ecl
(defun evaluate-in-ecl (form)
  "FORM's values: as bytecode, or through C if it's past what a bytecode
jump reaches (32 K words: one procedure of Chez mode's libraries)."
  (let ((form (call-literal-functions form)))
    (flet ((past-reach-p (c)
	     ;; its arguments are the form, the message and the message's own
	     (member (second (simple-condition-format-arguments c))
		     '("Too large jump" "Argument to bytecode is too large") :test #'equal)))
      (block nil
	(tagbody
	   (handler-bind ((program-error (lambda (c)
					   (when (and (typep c 'simple-condition) (past-reach-p c))
					     (go compile)))))
	     (return (eval form)))
	 compile
	   (return
	     (funcall (call-with-host-compiler-options
		       (lambda ()
			 (let ((*error-output* (make-broadcast-stream)))
			   (handler-bind ((warning #'muffle-warning))
			     (compile nil `(lambda () ,form)))))))))))))

#+ecl
(defun call-literal-functions (form)
  "FORM with (funcall '#<function> ...) made one ECL's evaluator takes: it
reads a quoted constant in operator position as a function's name (ECL
26.5.5).  Lisp macros called from Scheme are such calls."
  (cond ((or (atom form) (eq (car form) 'quote)) form)
	((and (eq (car form) 'funcall) (consp (cdr form)) (consp (cadr form))
	      (eq (car (cadr form)) 'quote) (functionp (cadr (cadr form))))
	 (list* 'funcall (list 'the 'function (cadr form)) (call-literal-functions (cddr form))))
	(t (let ((a (call-literal-functions (car form))) (d (call-literal-functions (cdr form))))
	     (if (and (eq a (car form)) (eq d (cdr form))) form (cons a d))))))

#+sbcl
(defun compiled-or-nil (form)
  "FORM compiled as (lambda () FORM), with constraint propagation, or NIL
if SBCL's compiler fails on it."
  (catch 'compile-failed
    (handler-bind ((error (lambda (c)
			    (when (and (boundp 'sb-c::*compilation*) sb-c::*compilation*
				       (not (typep c 'sb-int:simple-program-error)))
			      (throw 'compile-failed nil)))))
      (multiple-value-bind (f warnings failure)
	  (let ((*error-output* (make-broadcast-stream)))
	    (compile nil `(lambda () ,form)))
	(declare (ignore warnings failure))
	f))))

(defun host-eval-1 (form)
  "Translate and evaluate core FORM in *HOST*.  The CL compiler's
style warnings about the generated code (an unknown arity, say) are
about psyntax's output, not the user's program, so they're muffled."
  (handler-bind ((warning #'muffle-warning))
    (when (and *code-file*
	       ;; a library's body, of many forms, has a cache of its own
	       (not (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "BEGIN"))))
      (return-from host-eval-1 (host-eval-kept form)))
    (if *full-continuations*
	(let ((form (transform-top-level form)))
	  (call-with-full-policy
	   (lambda ()
	     (call-with-continuation-base (lambda () (eval-opened form))))))
	(eval-opened (open-top-level form)))))

(defun begin-form-p (form)
  "Whether FORM is (begin form ...), one FORM or more."
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "BEGIN") (cdr form) t))

(defun eval-opened (form)
  "Evaluate top-level FORM, transformed (or, without full continuations,
OPEN-TOP-LEVEL's)."
  (cond ((not (begin-form-p form)) (eval-transformed form))
	;; a big form is many (open-top-level): evaluated one by one,
	;; so that a continuation captured in one goes on to the rest
	(*full-continuations* (eval-top-level-forms (cdr form)))
	((notany #'direct-definition-p (cdr form)) (eval-transformed form))
	(t
	 ;; in order, those that need compiling between two that don't together
	 (let ((forms (cdr form)) (values '()))
	   (loop while forms
		 do (let ((run (loop while (and forms (not (direct-definition-p (car forms)))) collect (pop forms))))
		      (setq values
			    (multiple-value-list
			     (if run
				 (eval-compiled-or-interpreted
				  (translate-core (if (cdr run) (cons (car form) run) (car run)) t))
				 (eval-transformed (pop forms)))))))
	   (values-list values)))))

(defun host-eval-kept (form &optional (file *code-file*))
  "HOST-EVAL-1 of FORM, a form of FILE, a CODE-FILE, whose compiled code is
looked up there and kept there."
  (flet ((evaluate ()
	   (call-with-kept-code
	    form file nil
	    (lambda ()
	      (let ((new (if *full-continuations* (transform-top-level form) (open-top-level form))))
		(if (or (direct-definition-p new) (begin-form-p new))
		    ;; several forms, or none to compile
		    (values nil (multiple-value-list (let ((*code-file* nil)) (eval-opened new))))
		    (translate-core new t)))))))
    (if *full-continuations*
	(call-with-full-policy (lambda () (call-with-continuation-base #'evaluate)))
	(evaluate))))

(defun direct-definition-p (form)
  "Whether top-level core FORM, ready to be translated, defines or assigns
a variable a constant, or a procedure compiled when first called, which
needs no code of its own (EVAL-TRANSFORMED)."
  (and (consp form) (symbolp (car form)) (member (symbol-name (car form)) '("DEFINE" "SET!") :test #'string=)
       (consp (cdr form)) (symbolp (second form)) (consp (cddr form)) (null (cdddr form))
       (let ((value (third form)))
	 (and (consp value) (symbolp (car value))
	      (or (string= (symbol-name (car value)) "QUOTE")
		  (and (procedure-expression-p value) (lazy-procedures-p)))))))

(defun procedure-expression-p (e)
  "Whether evaluating core E, whose free variables are top-level ones, only
makes a procedure: a lambda, in the scope of others perhaps."
  (and (consp e) (symbolp (car e))
       (or (string= (symbol-name (car e)) "LAMBDA")
	   (and (string= (symbol-name (car e)) "LETREC")
		(every (lambda (b)
			 (and (consp (second b)) (symbolp (car (second b)))
			      (string= (symbol-name (car (second b))) "LAMBDA")))
		       (second e))
		(null (cdddr e))
		(procedure-expression-p (third e))))))

(defun define-directly (operator name value)
  "Do what (OPERATOR NAME VALUE) says, a definition or an assignment."
  (let ((location (location name)))
    (cond ((string= (symbol-name operator) "SET!") (qs:set!-aux name value location))
	  (t (setf (symbol-value location) value)
	     (qs:set-function-from-value location name)))))

(defstruct piece
  "One of the forms of a big program whose compiled code is kept
(EVAL-BIG-PROGRAM, src/code-cache.lisp)."
  operator name				; of a direct definition, or NIL
  constant				; its value, if KEY is NIL
  key					; the code's
  form					; a function that returns the form, transformed
  file)					; the CODE-FILE

(defun eval-piece (piece)
  (cond ((null (piece-key piece))
	 (define-directly (piece-operator piece) (piece-name piece) (piece-constant piece)))
	((piece-operator piece)
	 (define-directly (piece-operator piece) (piece-name piece)
			  (lazy-procedure (piece-form piece) nil (piece-file piece) (piece-key piece))))
	(t (call-with-kept-code nil (piece-file piece) nil
				(lambda () (translate-core (funcall (piece-form piece)) t))
				(piece-key piece)))))

(defun eval-transformed (form)
  "Evaluate top-level core FORM, transformed (or, without full
continuations, OPEN-TOP-LEVEL's): a definition of a constant, of which a
library makes several for each thing it exports, without compiling it, and
one of a procedure without compiling that yet (LAZY-PROCEDURES-P)."
  (when (piece-p form) (return-from eval-transformed (eval-piece form)))
  (if (direct-definition-p form)
      (destructuring-bind (operator name value) form
	(define-directly operator name
			 (if (string= (symbol-name (car value)) "QUOTE")
			     (second value)
			     (lazy-procedure (lambda () value)))))
      (eval-compiled-or-interpreted (translate-core form t))))

(defparameter *inline-arithmetic-limit* 50000
  "The largest core form, in conses, compiled with +, - and * inline, and
the flonum, fixnum and bitwise operations (ARITHMETIC-GLOBALS).")

(defun translate-core (form &optional top-level)
  "Core FORM translated to Lisp.  SBCL compiles a top-level form and the
closures in it as one code object, which it can't compile past a
megabyte or so (arm64's conditional branches reach 1 MB); inline
arithmetic (SCHEME+ and so on, src/numbers.lisp) makes code bigger, so
a form bigger than *INLINE-ARITHMETIC-LIMIT* is compiled without it.  A
TOP-LEVEL begin's forms are compiled one by one: its biggest counts."
  (let ((lisp (qsl:tr "TRANSLATE" form *host*))
	(size (if (and top-level (consp form) (symbolp (car form))
		       (string= (symbol-name (car form)) "BEGIN"))
		  (reduce #'max (cdr form) :key #'tree-size :initial-value 0)
		  (tree-size form))))
    (let ((lisp (declare-loop-types (stack-allocate-marked (name-marked-lambdas lisp)))))
      ;; a big form keeps cpdx's and cptypes' work (without it, its
      ;; frames were heap vectors made by full calls of VECTOR: the
      ;; scheme benchmark, whose program cpletrec makes one form of 53,000
      ;; conses, took twice as long), not the code that grows it
      (if (> size *inline-arithmetic-limit*)
	  (note-declarations
	   `(locally (declare (notinline qs:scheme+ qs:scheme- qs:scheme* ,@(arithmetic-globals))) ,lisp))
	  (note-declarations (inline-small-labels lisp))))))

(defun note-declarations (lisp &optional outer)
  "LISP, a top-level form's translation, with the declarations around it
(OUTER, and its LOCALLYs') where the machines in it that are compiled
later (%LAZILY) find them."
  (cond ((atom lisp) lisp)
	((eq (car lisp) 'progn) (cons 'progn (mapcar (lambda (x) (note-declarations x outer)) (cdr lisp))))
	((eq (car lisp) 'locally)
	 (let ((declarations (loop for x in (cdr lisp)
				   while (and (consp x) (eq (car x) 'declare))
				   append (cdr x)))
	       (body (member-if-not (lambda (x) (and (consp x) (eq (car x) 'declare))) (cdr lisp))))
	   `(locally (declare ,@declarations)
	      ,@(mapcar (lambda (x) (note-declarations x (append outer declarations))) body))))
	((and outer *full-continuations*)
	 `(symbol-macrolet ((%lazy-declarations ',outer)) ,lisp))
	(t lisp)))

(defun name-marked-lambdas (lisp)
  "LISP with each #'(lambda args '(:racket-name . id) ...) made
#'(sb-int:named-lambda (:racket id) args ...): --racket's let-bound
procedures keep their names (object-name) when the continuation
transformation makes them state machines.  '(:scheme-name . id), a REPL
definition's (HOST-EVAL), makes #'(sb-int:named-lambda id args ...)."
  (labels ((marker-p (x) (and (consp x) (eq (car x) 'quote) (consp (cadr x))
			      (member (car (cadr x)) '(:racket-name :scheme-name))))
	   (lisp-name (m)
	     (if (eq (car (cadr m)) :racket-name) (list :racket (cdr (cadr m))) (cdr (cadr m))))
	   (walk (x)
	     (cond ((atom x) x)
		   ((eq (car x) 'quote) x)
		   ((and (eq (car x) 'function) (consp (cadr x)) (eq (car (cadr x)) 'lambda)
			 (consp (cdr (cadr x))))
		    (let* ((l (cadr x)) (body (cddr l))
			   (m (or (and (marker-p (car body)) (car body))
				  (and (consp (car body)) (eq (car (car body)) 'progn) (marker-p (cadr (car body)))
				       (cadr (car body))))))
		      (if m
			  (let ((body (if (marker-p (car body))
					  (cdr body)
					  (cons (cons 'progn (cddr (car body))) (cdr body)))))
			    #+sbcl `(function (sb-int:named-lambda ,(lisp-name m) ,(cadr l) ,@(mapcar #'walk body)))
			    #-sbcl `(function (lambda ,(cadr l) ,@(mapcar #'walk body))))
			  (cons (car x) (walk (cdr x))))))
		   (t (let ((a (walk (car x))) (d (walk (cdr x))))
			(if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
    (walk lisp)))

;;; Small known procedures inline (docs/optimizations.md, idea 6).  SBCL
;;; inlines a LABELS function only if it's called once; declared INLINE,
;;; a small one is inlined wherever it's called, which saves a call in
;;; helpers like (define (square x) (* x x)).  Not one that can reach
;;; itself through the others it calls: that would expand without end.

(defparameter *inline-labels-size* 40
  "The biggest LABELS function, in conses, declared inline.")

(defun inline-small-labels (form)
  "FORM, Lisp code, with the small non-recursive functions of each LABELS
in it declared inline."
  (labels ((walk (x)
	     (cond ((atom x) x)
		   ((eq (car x) 'quote) x)
		   ((and (eq (car x) 'labels) (consp (cdr x)) (listp (cadr x)))
		    (let* ((bindings (mapcar (lambda (b)
					       (if (and (consp b) (consp (cdr b)))
						   (list* (car b) (cadr b) (mapcar #'walk (cddr b)))
						   b))
					     (cadr x)))
			   (inline (inline-candidates bindings))
			   (body (mapcar #'walk (cddr x))))
		      (if inline
			  `(labels ,bindings (declare (inline ,@inline)) ,@body)
			  `(labels ,bindings ,@body))))
		   (t (let ((a (walk (car x))) (d (walk (cdr x))))
			(if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
    (walk form)))

(defun inline-candidates (bindings)
  "The names of BINDINGS' functions small enough to inline that can't
reach themselves through the others."
  (let* ((names (loop for b in bindings when (and (consp b) (symbolp (car b))) collect (car b)))
	 (small (loop for b in bindings
		      when (and (consp b) (symbolp (car b)) (consp (cdr b))
				(<= (tree-size (cddr b)) *inline-labels-size*))
			collect (car b)))
	 (calls (make-hash-table :test 'eq)))
    (labels ((mentions (tree name)
	       (cond ((eq tree name) t)
		     ((atom tree) nil)
		     (t (or (mentions (car tree) name) (mentions (cdr tree) name))))))
      (dolist (b bindings)
	(when (and (consp b) (symbolp (car b)))
	  (setf (gethash (car b) calls)
		(remove-if-not (lambda (n) (mentions (cddr b) n)) names))))
      (flet ((reaches-itself-p (f)
	       (let ((seen '()) (stack (copy-list (gethash f calls))))
		 (loop while stack
		       do (let ((g (pop stack)))
			    (when (eq g f) (return t))
			    (unless (member g seen)
			      (push g seen)
			      (setq stack (append (gethash g calls) stack))))))))
	(remove-if #'reaches-itself-p small)))))

;;; ------------------------------------------------------------------
;;; Building the host environment

(defun all-primitive-names ()
  (remove-duplicates
   (append (mapcar #'sym (loop for (nil export-string) in qs-r7rs:*standard-libraries*
			       append (qs-r7rs:split-names export-string)))
	   (qsl:tr "INTERFACE-NAMES"
		   (qsl:tr "STRUCTURE-INTERFACE" (qsl:base-structure))))))

(defun overridden-primitive-names ()
  "Names the host's INSTALL-PRIMITIVES (re)defines."
  (mapcar (lambda (p) (sym (car p))) qs-r6rs:*primitives*))

(defun make-host (&optional (package-name *host-package-name*))
  "The host environment: a copy of the R7RS implementation env's
bindings -- except that where a binding is still R5RS's own built-in
(same value, and not redefined by the R6RS layer), the host shares the
R5RS binding itself, so the translator open-codes it ((+ a b) becomes
CL's +, (vector-ref v i) SVREF) as it does in R5RS code.  A copy would
be a fresh variable, called out of line."
  (let ((env (fresh-host-env package-name))
	(base (qsl:base-structure))
	(overridden (overridden-primitive-names))
	(shared '()))
    (dolist (name (all-primitive-names))
      (when (qsl:binding-defined-p qs-r7rs:*implementation-env* name)
	(let ((den (qsl:tr "PROGRAM-ENV-LOOKUP" qs-r7rs:*implementation-env* name))
	      (base-den (and (member name (qsl:tr "INTERFACE-NAMES" (qsl:tr "STRUCTURE-INTERFACE" base)))
			     (qsl:tr "STRUCTURE-REF" base name))))
	  (if (and base-den
		   (qsl:variable-node-p den) (qsl:variable-node-p base-den)
		   (boundp (qsl:tr "PROGRAM-VARIABLE-LOCATION" den))
		   (boundp (qsl:tr "PROGRAM-VARIABLE-LOCATION" base-den))
		   (eq (symbol-value (qsl:tr "PROGRAM-VARIABLE-LOCATION" den))
		       (symbol-value (qsl:tr "PROGRAM-VARIABLE-LOCATION" base-den)))
		   (not (member name overridden)))
	      (if (closed-primitive-p (qs:scheme-symbol-name name))
		  (progn (define-builtin-alias env name base-den)
			 (qsl:copy-bindings! env qs-r7rs:*implementation-env* (list name)))
		  (progn (qsl:tr "PROGRAM-ENV-DEFINE!" env name base-den) (push name shared)))
	      (qsl:copy-bindings! env qs-r7rs:*implementation-env* (list name))))))
    (setq *shared-primitives* shared)
    env))

(defparameter *host-package-name* "LIBRARY psyntax host"
  "The CL package of the host environment's globals.  Its name is fixed,
not numbered like other library environments', because compiled code
refers to it: the fasl of psyntax's image (see COMPILE-IMAGE).")

(defun fresh-host-env (package-name)
  "An empty program environment for a new host, in a package of its own
named PACKAGE-NAME: a previous host's package is deleted, so nothing of
it (bindings, say, from a REBUILD's seed) carries over."
  (let ((old (find-package package-name)))
    (when old (delete-package old)))
  (qsl:tr "MAKE-PROGRAM-ENV" (intern package-name "SCHEME") '()))

(defun install-primitives (alist)
  "ALIST of (name-string . function), e.g. from DEFPRIM registries."
  (loop for (name . fn) in alist do (host-set! name fn)))

;;; ------------------------------------------------------------------
;;; Loading the expander

(defun vendor-file (name)
  (qs::installed-file (concatenate 'string "vendor/psyntax/" name)))

(defun read-scheme-text (string)
  (with-input-from-string (in string)
    (loop for form = (funcall qs:*scheme-read* in)
	  until (eq form qs:eof-object)
	  collect form)))

(defun read-file-forms (path)
  (with-open-file (in path)
    (qs:skip-script-header in)
    (loop for form = (funcall qs:*scheme-read* in)
	  until (eq form qs:eof-object)
	  collect form)))

(defun load-image (path &key (drop-last nil))
  "Evaluate the core forms of a psyntax .pp file in *HOST*.  (The
original pre-built images end with a form that runs a script named on
the command line and exits; DROP-LAST skips it.)"
  (let ((forms (read-file-forms path)))
    (dolist (form (if drop-last (butlast forms) forms))
      (host-eval form))))

;;; psyntax's image is compiled once, by ASDF (the PSYNTAX-IMAGE
;;; component in quasischeme.asd): translated to Lisp, which
;;; COMPILE-FILE compiles.  Translating the image takes a moment; it's
;;; the Lisp compiler that's slow, and BOOT would otherwise run it on
;;; every start.  The fasl is valid only for a host built the same way,
;;; with the same shared primitives (see MAKE-HOST), which it checks.

(defvar *image-fasl* nil
  "The compiled psyntax-quasischeme.pp, if ASDF has built it.")

(defun prepare-host (&optional (package-name *host-package-name*))
  "Create *HOST*, with everything psyntax's image expects of it."
  (setq *host* (make-host package-name))
  (setf qs-r6rs::*globals-hook* #'host-ref)
  (qs-r6rs::install-exception-hooks)
  (install-primitives qs-r6rs:*primitives*)
  (install-adapter)
  (install-continuation-primitives)
  (install-inline-primitives)
  (install-cptypes-primitives)
  (install-cpdx-primitives)
  (install-cpmodcons-primitives)
  (install-cpunpack-primitives)
  *host*)

;;; Inline primitives.  A host primitive that isn't one of the
;;; translator's own built-ins is called out of line, through its
;;; checks.  For a few that programs call in their inner loops, a
;;; compiler macro on the host global's function inlines the case where
;;; the arguments are right, and calls the primitive (for its error)
;;; otherwise.

(defparameter *inline-primitives*
  `(;; not of a bytevector, or past its end, the procedure is an error, so
    ;; what follows needn't test BV again
    ("bytevector-u8-ref" (bv k)
     (progn
       (unless (typep bv '(simple-array (unsigned-byte 8) (*))) :call (qs::not-reached))
       (if (and (typep k 'fixnum) (< -1 k (length bv)))
	   (aref bv k)
	   (progn :call (qs::not-reached)))))
    ("bytevector-u8-set!" (bv k byte)
     (progn
       (unless (typep bv '(simple-array (unsigned-byte 8) (*))) :call (qs::not-reached))
       (if (and (typep k 'fixnum) (< -1 k (length bv)) (typep byte '(unsigned-byte 8)))
	   (progn (setf (aref bv k) byte) qs:unspecific)
	   (progn :call (qs::not-reached)))))
    ("bytevector-length" (bv)
     (progn
       (unless (typep bv '(simple-array (unsigned-byte 8) (*))) :call (qs::not-reached))
       (length bv)))
    ;; R6RS's fixnum operations (and --racket's fx and unsafe-fx ones, their
    ;; aliases) on two fixnums; anything else, or a result past the
    ;; fixnums, the procedure's own way (its condition)
    ("fx+" (a b) (if (and (typep a 'fixnum) (typep b 'fixnum))
		     (let ((r (+ a b))) (if (typep r 'fixnum) r :call))
		     :call))
    ("fx-" (a b) (if (and (typep a 'fixnum) (typep b 'fixnum))
		     (let ((r (- a b))) (if (typep r 'fixnum) r :call))
		     :call))
    ,@(loop for (name op) in '(("fx=?" =) ("fx<?" <) ("fx>?" >) ("fx<=?" <=) ("fx>=?" >=))
	    collect `(,name (a b) (if (and (typep a 'fixnum) (typep b 'fixnum))
				      (if (,op a b) t qs:false)
				      :call)))
    ("fx*" (a b) (if (and (typep a 'fixnum) (typep b 'fixnum))
		     (let ((r (* a b))) (if (typep r 'fixnum) r :call))
		     :call))
    ,@(loop for (name op) in '(("fxand" logand) ("fxior" logior) ("fxxor" logxor))
	    collect `(,name (a b) (if (and (typep a 'fixnum) (typep b 'fixnum)) (,op a b) :call)))
    ("fxnot" (a) (if (typep a 'fixnum) (lognot a) :call))
    ("fxarithmetic-shift-right" (a k)
     (if (and (typep a 'fixnum) (typep k '(integer 0 31))) (ash a (- k)) :call))
    ("fxarithmetic-shift-left" (a k)
     ;; bits of A that K can't shift out of a fixnum, so that nothing here
     ;; needs a bignum
     (if (and (typep a '(signed-byte 31)) (typep k '(integer 0 30))) (ash a k) :call))
    ;; the exact-integer ones (Racket's bitwise-and and arithmetic-shift) on
    ;; fixnums: these can't leave the fixnums, but for a left shift
    ,@(loop for (name op) in '(("bitwise-and" logand) ("bitwise-ior" logior) ("bitwise-xor" logxor))
	    collect `(,name (a b) (if (and (typep a 'fixnum) (typep b 'fixnum)) (,op a b) :call)))
    ("bitwise-not" (a) (if (typep a 'fixnum) (lognot a) :call))
    ("bitwise-arithmetic-shift" (a k)
     (cond ((and (typep a 'fixnum) (typep k '(integer -31 0))) (ash a k))
	   ((and (typep a '(signed-byte 31)) (typep k '(integer 0 30))) (ash a k))
	   (t :call)))
    ("bitwise-bit-set?" (a k)
     (if (and (typep a 'fixnum) (typep k '(integer 0 60))) (if (logbitp k a) t qs:false) :call))
    ;; flonum operations on flonums, as (+ a b) of two is (src/numbers.lisp):
    ;; CL's own, so SBCL keeps an intermediate result in a register, where the
    ;; procedure would box it and take its arguments as a list.  THE says what
    ;; the call returns when it returns: an argument that isn't a flonum is an
    ;; error, but its result would make the whole expression's type T.
    ,@(loop for (name op) in '(("fl+" +) ("fl-" -) ("fl*" *) ("fl/" /))
	    collect `(,name (a b) (if (and (typep a 'double-float) (typep b 'double-float))
				      (,op a b)
				      (the double-float :call)))
	    collect `(,name (a b c)
		      (if (and (typep a 'double-float) (typep b 'double-float) (typep c 'double-float))
			  (,op (,op a b) c)
			  (the double-float :call))))
    ("fl-" (a) (if (typep a 'double-float) (- a) (the double-float :call)))
    ("flabs" (a) (if (typep a 'double-float) (abs a) (the double-float :call)))
    ;; (a negative's is NaN, the procedure's way; -0.0 isn't less than 0.0)
    ("flsqrt" (a) (if (and (typep a 'double-float) (>= a 0d0)) (sqrt a) (the double-float :call)))
    ("fixnum->flonum" (a) (if (typep a 'fixnum) (coerce a 'double-float) (the double-float :call)))
    ,@(loop for (name op) in '(("fl=?" =) ("fl<?" <) ("fl>?" >) ("fl<=?" <=) ("fl>=?" >=))
	    collect `(,name (a b) (if (and (typep a 'double-float) (typep b 'double-float))
				      (if (qs::flonum-compare ,op a b) t qs:false)
				      :call)))
    ;; (the second of equal ones, as Chez and Racket have it, and a NaN if
    ;; either is one: SBCL takes (>= A B) to follow from (NOT (< A B)))
    ,@(loop for (name op) in '(("flmin" <) ("flmax" >))
	    collect `(,name (a b) (if (and (typep a 'double-float) (typep b 'double-float))
				      (if (or (qs::flonum-compare ,op a b) (qs::flonum-compare /= a a)) a b)
				      (the double-float :call))))
    ("exact-integer?" (a) (if (integerp a) t qs:false))
    ("flonum?" (a) (if (typep a 'double-float) t qs:false))
    ;; vectors of flonums: SRFI 4's f64vectors, which are Chez's and Racket's
    ;; flvectors
    ("chez:flvector?" (v) (if (typep v '(simple-array double-float (*))) t qs:false))
    ;; the other vectors of numbers, where the host has a type of vector for
    ;; them; a single float reads as a double, and storing one is the
    ;; procedure's, as is anything else that isn't an element yet
    ,@(loop for (tag . type) in (append qs:numeric-vector-types '(("chez:fl" . double-float)))
	    for vector = `(simple-array ,type (*))
	    when (and (subtypep type 'real) (equal (upgraded-array-element-type type) type))
	      collect `(,(format nil "~Avector-ref" tag) (v k)
			(progn
			  (unless (typep v ',vector) :call (qs::not-reached))
			  (if (and (typep k 'fixnum) (< -1 k (length v)))
			      ,(if (eq type 'single-float) '(coerce (aref v k) 'double-float) '(aref v k))
			      (progn :call (qs::not-reached)))))
	      and unless (eq type 'single-float)
		    collect `(,(format nil "~Avector-set!" tag) (v k x)
			      (progn
				(unless (typep v ',vector) :call (qs::not-reached))
				(if (and (typep k 'fixnum) (< -1 k (length v)) (typep x ',type))
				    (progn (setf (aref v k) x) qs:unspecific)
				    :call)))
	      end
	      and collect `(,(format nil "~Avector-length" tag) (v)
			    (progn
			      (unless (typep v ',vector) :call (qs::not-reached))
			      (length v))))
    ;; map and for-each of one list with a procedure (not in Chez mode, which
    ;; checks the arguments first): a loop here, without the call, the rest
    ;; list and MAPCAR's coercion of the procedure at each element (deriv
    ;; spent a third of its time there).  A list that ends in something
    ;; other than () is what's left of it passed to the procedure, as
    ;; MAPCAR would have stopped there too.
    ("map" (f l0)
     (if (and (functionp f) (not qs:*chez-reader*))
	 (let* ((head (list nil)) (tail head))
	   (declare (dynamic-extent head))
	   (loop (if (consp l0)
		     (let ((c (list (funcall f (car l0)))))
		       (setf (cdr tail) c tail c l0 (cdr l0)))
		     (return)))
	   (if (null l0) (cdr head) (progn :call)))
	 :call))
    ("for-each" (f l0)
     (if (and (functionp f) (not qs:*chez-reader*))
	 (progn (loop (if (consp l0) (progn (funcall f (car l0)) (setq l0 (cdr l0))) (return)))
		(if (null l0) qs:unspecific (progn :call)))
	 :call))
    ;; two strings: CL's comparisons, which compare code points as R7RS does
    ("string=?" (a b) (if (and (simple-string-p a) (simple-string-p b)) (if (string= a b) t qs:false) :call))
    ("string<?" (a b) (if (and (simple-string-p a) (simple-string-p b)) (if (string< a b) t qs:false) :call))
    ("string>?" (a b) (if (and (simple-string-p a) (simple-string-p b)) (if (string> a b) t qs:false) :call))
    ("string<=?" (a b) (if (and (simple-string-p a) (simple-string-p b)) (if (string<= a b) t qs:false) :call))
    ("string>=?" (a b) (if (and (simple-string-p a) (simple-string-p b)) (if (string>= a b) t qs:false) :call))
    ;; the Chez mode's mutators (src/chez/chez.lisp), which refuse an immutable
    ;; object: one with the header flag of src/chez/host.lisp
    ("chez:vector-set!" (v k obj)
     (if (and (simple-vector-p v) (typep k 'fixnum) (< -1 k (length v))
	      #+sbcl (not (logtest (ash sb-vm:+vector-shareable-nonstd+ 8) (sb-kernel:get-header-data v)))
	      #-sbcl nil)
	 (progn (setf (svref v k) obj) qs:unspecific)
	 :call))
    ("chez:string-set!" (s k c)
     (if (and (typep s '(simple-array character (*))) (typep k 'fixnum) (< -1 k (length s))
	      (characterp c)
	      #+sbcl (not (logtest (ash sb-vm:+vector-shareable-nonstd+ 8) (sb-kernel:get-header-data s)))
	      #-sbcl nil)
	 (progn (setf (schar s k) c) qs:unspecific)
	 :call))
    ;; the Chez mode's comparisons, which check their arguments' types
    ,@(loop for (name test type) in '(("char=?" char= character) ("char<?" char< character)
				      ("char>?" char> character) ("char<=?" char<= character)
				      ("char>=?" char>= character) ("char-ci=?" char-equal character)
				      ("char-ci<?" char-lessp character) ("char-ci>?" char-greaterp character)
				      ("char-ci<=?" char-not-greaterp character) ("char-ci>=?" char-not-lessp character)
				      ("string=?" string= simple-string) ("string<?" string< simple-string)
				      ("string>?" string> simple-string) ("string<=?" string<= simple-string)
				      ("string>=?" string>= simple-string))
	    collect `(,(concatenate 'string "chez:" name) (a b)
		      (if (and (typep a ',type) (typep b ',type)) (if (,test a b) t qs:false) :call)))
    ;; R7RS define-record-type's procedures (src/r7rs/syntax.sls), for a
    ;; record of exactly the type: a subtype's, or an error, by the call
    ("r7rs:record-ref" (x rtd i who)
     (if (and (qs-r6rs::record-p x) (eq (qs-r6rs::record-rtd x) rtd))
	 (qs-r6rs::record-field x i)
	 :call))
    ("r7rs:record-set!" (x rtd i value who)
     (if (and (qs-r6rs::record-p x) (eq (qs-r6rs::record-rtd x) rtd))
	 (progn (setf (qs-r6rs::record-field x i) value) qs:unspecific)
	 :call))
    ("r7rs:record?" (x rtd)
     (if (and (qs-r6rs::record-p x) (eq (qs-r6rs::record-rtd x) rtd)) t :call))
    ;; a letrec variable's reference that may come before its init (LETREC-CHECKS)
    ("%letrec-check" (flag value name) (if (eq flag qs:false) :call value)))
  "(name lambda-list body): BODY, with the arguments bound to the
variables of LAMBDA-LIST, is the inline code, in which :CALL stands for
calling the primitive itself.  A primitive inlined at several numbers of
arguments has an entry for each.")

;;; A test of an inline primitive's value, (truep (f x)): the inline
;;; code with the test pushed into its branches, so that SBCL sees (if (<
;;; x y) t nil) rather than a boolean made and compared with #f.  Only the
;;; forms known to be values are gone through: an inline primitive's
;;; expansion (marked INLINE-PRIMITIVE), IF, LET, LET*, PROGN, COND, WHEN,
;;; UNLESS, a constant, and a call of a function marked TRUEP-OF, whose
;;; value is #t if its argument is true, else #f.

(defun push-truep (form env)
  "(truep FORM) made, and whether it's anything but that."
  (flet ((constant (value) (values (not (eq value qs:false)) t))
	 (tail (head forms)
	   (multiple-value-bind (new changed) (push-truep (car (last forms)) env)
	     (values `(,@head ,@(butlast forms) ,new) changed))))
    (cond ((and (atom form) (or (not (symbolp form)) (eq form t) (null form) (keywordp form)))
	   (constant form))
	  ((atom form) (values `(qs:truep ,form) nil))
	  ((eq (car form) 'quote) (constant (cadr form)))
	  ((and (eq (car form) 'load-time-value) (member (cadr form) '(qs:true qs:false)))
	   (constant (symbol-value (cadr form))))
	  ((and (eq (car form) 'if) (<= 3 (length form) 4))
	   (values `(if ,(cadr form) ,(push-truep (caddr form) env) ,(push-truep (cadddr form) env)) t))
	  ((and (member (car form) '(let let*)) (cddr form)) (tail (list (car form) (cadr form)) (cddr form)))
	  ((and (eq (car form) 'progn) (cdr form)) (tail '(progn) (cdr form)))
	  ((member (car form) '(cond when unless)) (push-truep (macroexpand-1 form env) env))
	  ((and (symbolp (car form)) (get (car form) 'truep-of) (= (length form) 2))
	   (values (cadr form) t))
	  ((and (symbolp (car form)) (get (car form) 'inline-primitive)
		(compiler-macro-function (car form)))
	   (let ((expansion (funcall (compiler-macro-function (car form)) form env)))
	     (if (eq expansion form) (values `(qs:truep ,form) nil) (push-truep expansion env))))
	  (t (values `(qs:truep ,form) nil)))))

(define-compiler-macro qs:truep (&whole whole test &environment env)
  (multiple-value-bind (new changed) (push-truep test env)
    (if changed new whole)))

(defun inline-primitive-expander (global entries)
  "The compiler macro of GLOBAL's function: ENTRIES are its (lambda-list
body), one for each number of arguments it's inlined at."
  (lambda (form env)
    (declare (ignore env))
    (let* ((args (if (eq (car form) 'funcall) (cddr form) (cdr form)))
	   (entry (find (length args) entries :key (lambda (e) (length (first e))))))
      (if (or (eq (car form) 'funcall) (null entry))
	  form		; the call in the slow path, or another arity
	  (destructuring-bind (params body) entry
	    (let ((vars (mapcar (lambda (p) (gensym (symbol-name p))) params)))
	      `(let ,(mapcar #'list vars args)
		 ,(sublis (acons :call
				 ;; the full call, not this expansion again: CCL makes
				 ;; (funcall #'f x) (f x) and expands that
				 #+sbcl `(funcall #',global ,@vars)
				 #-sbcl `(locally (declare (notinline ,global)) (,global ,@vars))
				 (mapcar #'cons params vars))
			  body))))))))

(defun arithmetic-globals ()
  "The host globals of the inline flonum, fixnum and bitwise operations."
  (loop for (name) in *inline-primitives*
	when (some (lambda (prefix) (eql (mismatch prefix name) (length prefix)))
		   '("fl" "fx" "fixnum->" "bitwise-"))
	  collect (location (sym name)) into globals
	finally (return (remove-duplicates globals))))

(defun install-inline-primitives ()
  (let ((names (remove-duplicates (mapcar #'first *inline-primitives*) :test #'string=)))
    (dolist (name names)
      (let ((global (location (sym name))))
	(setf (get global 'inline-primitive) t)
	(set-compiler-macro global
	      (inline-primitive-expander
	       global
	       (loop for (n . entry) in *inline-primitives*
		     when (string= n name) collect entry))))))
  ;; R7RS define-record-type's constructor, (r7rs:make-record rtd (vector
  ;; x ...)): the record made at once, without the vector
  (let ((global (location (sym "r7rs:make-record"))))
    (set-compiler-macro global
	  (lambda (form env)
	    (declare (ignore env))
	    (let ((args (cdr form)))
	      (if (and (not (eq (car form) 'funcall)) (= (length args) 2)
		       (consp (second args)) (eq (car (second args)) 'vector))
		  (let* ((fields (cdr (second args)))
			 (rtd (gensym "RTD"))
			 (vars (loop repeat (length fields) collect (gensym "F")))
			 (r (gensym "R")))
		    `(let* ((,rtd ,(first args)) ,@(mapcar #'list vars fields)
			    (,r (qs-r6rs::allocate-record ,rtd ,(length fields))))
		       ,@(loop for v in vars for i from 0 collect `(qs-r6rs::init-record-field ,r ,i ,v))
		       ,r))
		  form))))))

(defun host-signature ()
  "What compiled code depends on in a host: which primitives are R5RS's
own bindings, and so open-coded."
  (sort (mapcar #'qs:scheme-symbol-name *shared-primitives*) #'string<))

(defun call-with-host-compiler-options (thunk)
  "Call THUNK, which compiles a file of ours: psyntax's image or a
library.  In ECL that's one C file, of 8 MB for the image: with the usual
-g -O2 GCC takes three minutes over it and writes 100 MB; with -O1 and
no debugging information, one minute and 5 MB.  Its compiler also binds
specials as it goes down a form, deeper than its binding stack is."
  #-(or ccl ecl) (funcall thunk)
  ;; CCL keeps its warnings of undefined functions for the end of the
  ;; compilation unit, which may be a whole ASDF operation: thousands of
  ;; lines about names the image defines as it loads
  #+ccl
  (let ((*error-output* (make-broadcast-stream)))
    (with-compilation-unit (:override t) (funcall thunk)))
  #+ecl
  (progn
    (require :cmp)
    (ext:set-limit 'ext:binding-stack (max 262144 (ext:get-limit 'ext:binding-stack)))
    (progv (list (uiop:find-symbol* "*CC-FLAGS*" "C") (uiop:find-symbol* "*CC-OPTIMIZE*" "C"))
	(list (format nil "~{~A~^ ~}"
		      (remove-if (lambda (flag) (member flag '("-g" "-O2" "") :test #'string=))
				 (uiop:split-string
				  (symbol-value (uiop:find-symbol* "*CC-FLAGS*" "C")))))
	      "-O1")
      (funcall thunk))))

(defun compile-image (image fasl)
  "Translate the psyntax IMAGE (a .pp file) to Lisp and compile it into
FASL.  The translating is done in a host of its own, under another
package name, so that a host already running in this Lisp (ASDF may
recompile the image in a live session) is left alone; the code is then
written with the real host package's name."
  (let* ((compiling (concatenate 'string *host-package-name* " (compiling)"))
	 (*host* nil)
	 (*shared-primitives* '())
	 (qs-r6rs::*globals-hook* qs-r6rs::*globals-hook*)
	 ;; Written under temporary names and renamed into place: other
	 ;; Lisp processes sharing the fasl cache may be loading the old
	 ;; fasl.
	 (temp (format nil "~A-~36R" (pathname-name fasl) (random (expt 36 8) (make-random-state t))))
	 (lisp (make-pathname :name temp :type "lisp" :defaults fasl))
	 (temp-fasl (make-pathname :name temp :defaults fasl))
	 (forms (read-file-forms image)))
    (prepare-host compiling)
    (let* ((from (find-package compiling))
	   (to (or (find-package *host-package-name*)
		   (make-package *host-package-name* :use '("COMMON-LISP"))))
	   (signature (host-signature))
	   (code (handler-bind ((warning #'muffle-warning))
		   (let ((*optimize-off* t)) ; psyntax's own image: as it was
		     (mapcar (lambda (form) (qsl:tr "TRANSLATE" (open-primitives form) *host*))
			     forms)))))
      (labels ((rename (x)
		 (cond ((and (symbolp x) (eq (symbol-package x) from))
			(intern (symbol-name x) to))
		       ((consp x)		; iterative along the list
			(let* ((head (list nil)) (tail head))
			  (loop while (consp x)
				do (setf tail (setf (cdr tail) (list (rename (pop x))))))
			  (setf (cdr tail) (rename x))
			  (cdr head)))
		       (t x))))
	(setq code (mapcar #'rename code)))
      (delete-package from)
      (ensure-directories-exist lisp)
      (with-open-file (out lisp :direction :output :if-exists :supersede)
	(with-standard-io-syntax
	  (let ((*package* (find-package "SCHEME"))
		(*print-circle* t)
		(*print-readably* t))
	    (format out ";;; ~A, translated by COMPILE-IMAGE.~%" (file-namestring image))
	    (print `(unless (equal (host-signature) ',signature)
		      (throw 'stale-image nil))
		   out)
	    (dolist (form code) (print form out))))))
    (handler-bind ((warning #'muffle-warning))
      (with-standard-io-syntax
	(let ((*package* (find-package "SCHEME")))
	  (call-with-host-compiler-options
	   (lambda () (compile-file lisp :output-file temp-fasl))))))
    (delete-file lisp)
    (uiop:rename-file-overwriting-target temp-fasl fasl)
    fasl))

(defun load-compiled-image ()
  "Load *IMAGE-FASL* into *HOST*; false if there's none, if the image has
changed since (a REBUILD rewrites it), or if it was compiled for a host
that differs from this one."
  (and *image-fasl*
       (probe-file *image-fasl*)
       (>= (file-write-date *image-fasl*)
	   (or (file-write-date (vendor-file "psyntax-quasischeme.pp")) 0))
       (catch 'stale-image
	 (handler-bind ((warning #'muffle-warning))
	   (load *image-fasl*))
	 t)))

(defun boot (&key seed)
  "Create *HOST* and load psyntax into it: our own rebuilt image if there
is one (compiled, if ASDF has compiled it), else the original Scheme48
one (which lacks our entry points; see REBUILD).  SEED: T for the
Scheme48 image regardless, or the pathname of an image built from our
sources elsewhere (boot/ builds one with Chez Scheme)."
  (let ((*full-continuations* nil))	; booting: no Scheme procedures to speak of
    (boot-1 seed)))

(defun boot-1 (seed)
  (prepare-host)
  (let ((own (vendor-file "psyntax-quasischeme.pp")))
    (cond ((and seed (not (eq seed t)))
	   (load-image seed))
	  ((and (not seed) (load-compiled-image)))
	  ((and (not seed) (probe-file own))
	   (load-image own))
	  (t
	   (load-image (vendor-file "pre-built/psyntax-scheme48.pp") :drop-last t)
	   ;; The original image has none of our entry points, only its
	   ;; own script runner (the dropped last form), which calls
	   ;; EVAL-R6RS-TOP-LEVEL through this global.  That's enough to
	   ;; run the build script and get an image that has them.
	   (host-set! "psyntax:eval-r6rs-top-level" (host-ref "g$747$23171")))))
  ;; DELAY expands into ($delay thunk); promises are R7RS's.  (Not
  ;; HOST-EVAL: the translator's Scheme, with its macro delay-force, not core.)
  (host-eval-1 (car (read-scheme-text
		     "(define ($delay thunk) (delay-force (make-promise (thunk))))")))
  (when (boundp (location (sym "psyntax:file-locator")))
    (funcall (host-ref "psyntax:file-locator") #'locate-library-file))
  (when (boundp (location (sym "psyntax:library-locator")))
    (funcall (host-ref "psyntax:library-locator") #'locate-library))
  (install-library-cache-hooks)
  ;; one thread at a time expands (*EXPANDER-LOCK*)
  (when (boundp (location (sym "psyntax:expansion-lock-hook")))
    (funcall (host-ref "psyntax:expansion-lock-hook") #'call-with-expander-lock))
  *host*)

;;; ------------------------------------------------------------------
;;; Threads: psyntax's state is global, so one thread at a time expands.
;;; psyntax's entry points (expansion-lock-hook) hold *EXPANDER-LOCK*, a
;;; recursive lock, and eval-core lets go of it while the expanded code
;;; runs: what's serialized is expanding, not running.  A program's
;;; threads that load libraries or call eval wait for each other only
;;; while one of them is expanding.

(defstruct (expander-lock (:constructor make-expander-lock ()))
  (mutex (bt:make-lock "psyntax expander"))
  (owner nil)
  (depth 0 :type fixnum))

(defvar *expander-lock* (make-expander-lock))

(defun call-with-expander-lock (thunk)
  (let ((lock *expander-lock*) (self (bt:current-thread)))
    (if (eq (expander-lock-owner lock) self)
	(progn
	  (incf (expander-lock-depth lock))
	  (unwind-protect (funcall thunk)
	    (decf (expander-lock-depth lock))))
	(bt:with-lock-held ((expander-lock-mutex lock))
	  (setf (expander-lock-owner lock) self
		(expander-lock-depth lock) 1)
	  (unwind-protect (funcall thunk)
	    (setf (expander-lock-owner lock) nil
		  (expander-lock-depth lock) 0))))))

(defun call-without-expander-lock (thunk)
  "Call THUNK with the expander lock let go of, if this thread holds it,
and taken again after."
  (let ((lock *expander-lock*) (self (bt:current-thread)))
    (if (not (eq (expander-lock-owner lock) self))
	(funcall thunk)
	(let ((depth (expander-lock-depth lock)))
	  (setf (expander-lock-owner lock) nil
		(expander-lock-depth lock) 0)
	  (bt:release-lock (expander-lock-mutex lock))
	  (unwind-protect (funcall thunk)
	    (bt:acquire-lock (expander-lock-mutex lock))
	    (setf (expander-lock-owner lock) self
		  (expander-lock-depth lock) depth))))))

;;; ------------------------------------------------------------------
;;; Finding libraries in files

(defvar *library-path* (list "./")
  "Directories searched, in order, for library source files: (foo bar)
is looked for as foo/bar.sls, then .ss, .sld and .scm, in each.")

(defparameter *library-extensions* '("sls" "ss" "sld" "scm"))

(defparameter *implementation-variants* '("quasischeme" nil "chezscheme" "ikarus")
  "Implementation-specific variants of a library file to try, in order:
foo.quasischeme.sls first, then the generic foo.sls (NIL), then other
systems' variants, as Akku lays them out.  Chez's is next because
nearly every Akku package has one, and src/chez/ supplies the
(chezscheme) library such variants import; Ikarus is psyntax-based.")

(defun native-path (string)
  "STRING as a pathname, with no CL wildcard syntax (* ? [ in Scheme
file names, like and-let*.sls, are just characters)."
  (uiop:parse-native-namestring string))

(defun existing-file-p (path)
  "Whether there's a file at PATH.  ECL and ABCL take a * in a name for a
wildcard even so, and asking about one is an error: no file of ours."
  (handler-case (probe-file path) (file-error () nil)))

(defun candidate-files (stem
                        &optional (dirs (append *library-path*
                                                (list (cons "srfi" (qs::installed-file "src/srfi/"))))))
  "Files that might hold the library whose name gives STEM (foo/bar), in
search order: each variant (see *IMPLEMENTATION-VARIANTS*) in every
directory before the next variant, so a generic file anywhere on the
path beats another system's variant.  A (PREFIX . DIR) entry of DIRS
applies only to stems under PREFIX. The default SRFI entry searches the
installation's src/srfi/ after the user library path."
  (let ((roots (loop for d in (if (listp dirs) dirs (list dirs))
		     for (prefix . dir) = (if (consp d) d (cons nil d))
		     for p = (and prefix (concatenate 'string prefix "/"))
		     when (or (null p) (and (> (length stem) (length p))
					    (string= p stem :end2 (length p))))
		       collect (cons (uiop:native-namestring (uiop:ensure-directory-pathname dir))
				     (if p (subseq stem (length p)) stem)))))
    (loop for variant in *implementation-variants*
	  append (loop for (dir . stem) in roots
		       append (if variant
				  (list (native-path (format nil "~A~A.~A.sls" dir stem variant)))
				  (loop for ext in *library-extensions*
					collect (native-path (format nil "~A~A.~A" dir stem ext))))))))

(defun library-name-file-stem (name)
  "(foo bar (1)) -> \"foo/bar\": the identifiers of a library name,
version dropped."
  (format nil "~{~A~^/~}"
	  (loop for part in name
		while (symbolp part)
		collect (qs:scheme-symbol-name part))))

(defvar *library-form-hook* nil
  "If set, a function from a library name to its (R6RS library) form or
NIL; used before the plain file search, e.g. to translate R7RS
define-library forms (src/r7rs/front.lisp).")

(defvar *pending-libraries*)		; src/library-cache.lisp

(defun locate-library (name)
  "psyntax's LIBRARY-LOCATOR: the form defining library NAME, or #f."
  (or (let ((pending (assoc name *pending-libraries* :test #'equal)))
	;; just read by LOAD-COMPILED-LIBRARY, which found no compiled one
	(and pending (fourth pending)
	     (prog1 (fourth pending) (setf (fourth pending) nil))))
      (and *library-form-hook* (funcall *library-form-hook* name))
      ;; the file's first datum, if it is a library form (a file that
      ;; begins otherwise may define its library at top level, as Chez
      ;; allows: *LIBRARY-LOADERS*)
      (let ((file (locate-library-file name)))
	(and (stringp file)
	     (let ((form (with-open-file (in file) (funcall qs:*scheme-read* in))))
	       (and (qsl:keyword-head-p form "library") form))))
      qs:false))

(defun locate-library-file (name)
  "psyntax's FILE-LOCATOR: a file name for library NAME, or #f."
  (let ((stem (library-name-file-stem name)))
    (or (loop for path in (candidate-files stem)
	      when (existing-file-p path) return (namestring path))
	qs:false)))

;;; ------------------------------------------------------------------
;;; Entry points

(defun entry (name)
  (let ((loc (location (sym name))))
    (unless (boundp loc)
      (error "psyntax entry point ~A is missing: the loaded image predates ~
              vendor/psyntax/psyntax/main.ss -- run (qsx:rebuild)" name))
    (symbol-value loc)))


(defun eval-program (forms)
  "Run an R6RS top-level program: FORMS begin with (import ...)."
  (destructuring-bind (libraries core) (funcall (entry "psyntax:expand-r6rs-top-level") forms)
    (dolist (spec libraries)		; (id name version): this invokes it
      (funcall (entry "psyntax:library-export-bindings") (second spec)))
    (host-eval-program core)))

(defvar *closed-program*)		; src/continuations.lisp

(defvar *program-value-unused* nil
  "True for a program run from a file: nothing gets its last value, which
could be one of its procedures.")

(defvar *program-file* nil "The file of the program about to be run, or NIL.")

(defun host-eval-program (core)
  "HOST-EVAL of a program's CORE form, which is all there is of it.  The
compiled code of one run from a file is kept (src/code-cache.lisp)."
  (let* ((*closed-program* (shiftf *program-value-unused* nil))
	 (path (shiftf *program-file* nil))
	 (file (and path (code-file-for path)))
	 (core (checked-core core)))
    (cond ((null file) (host-eval-1 core))
	  ((<= (tree-size core) *letrec-definitions-limit*)
	   (handler-bind ((warning #'muffle-warning)) (host-eval-kept core file)))
	  (*full-continuations*
	   (handler-bind ((warning #'muffle-warning)) (eval-big-program core file)))
	  (t (host-eval-1 core)))))

(defun eval-library (form)
  "Expand, install and (lazily) instantiate an R6RS (library ...) form."
  (funcall (entry "psyntax:library-expander") form))

(defun definition-name (form)
  "NAME, if FORM is (define (NAME . formals) ...) or (define NAME (lambda ...))."
  ;; a file's forms are annotated with their source in the Chez mode
  (when (qs::annotation-p form) (setq form (qs::annotation-stripped form)))
  (flet ((named (x name) (and (symbolp x) x (string= (qs:scheme-symbol-name x) name))))
    (and (consp form) (named (car form) "define") (consp (cdr form))
	 (let ((target (cadr form)))
	   (cond ((and (consp target) (symbolp (car target)) (car target)))
		 ((and (symbolp target) target (consp (cddr form)) (consp (caddr form))
		       (named (car (caddr form)) "lambda"))
		  target))))))

(defun eval-top-level (form)
  "Evaluate FORM at the REPL, in (quasischeme interaction)."
  (let ((*top-level-self-calls* t)
	(*definition-name* (definition-name form)))
    (funcall (entry "psyntax:eval-top-level") form)))

(defun expand (form &optional (env (funcall (entry "psyntax:environment")
					     (list (mapcar #'sym '("rnrs"))))))
  (funcall (entry "psyntax:expand") form env))

(defun eval-forms (forms)
  "Evaluate a file's worth of forms: any (library ...) forms are
installed, and what follows them, if anything, is run as a program."
  (let ((result qs:unspecific))
    (loop while (and forms (qsl:keyword-head-p (car forms) "library"))
	  do (eval-library (pop forms)))
    (when forms
      (setq result (eval-program forms)))
    result))

(defun load-file (path)
  (let ((*program-value-unused* t) (*program-file* path))
    (eval-forms (read-file-forms path))))



;;; ------------------------------------------------------------------
;;; Rebuilding the expander image on Quasischeme itself

(defun rebuild (&key seed (directory (vendor-file "")))
  "Run psyntax-buildscript.ss -- the expander expanding its own sources --
writing psyntax-quasischeme.pp.  SEED is as for BOOT.  DIRECTORY holds
the build script and psyntax/ and receives the image; by default
vendor/psyntax/, else (as for boot/) a copy of it.  Escape-only: the
build is a program of no continuations to speak of, and big."
  (let ((*full-continuations* nil))
    (rebuild-1 seed directory)))

(defun rebuild-1 (seed directory)
  (boot :seed seed)
  (let* ((directory (truename directory))
	 (*default-pathname-defaults* directory)
	 (start (get-internal-real-time)))
    (eval-program (read-file-forms (merge-pathnames "psyntax-buildscript.ss" directory)))
    (canonicalize-gensyms (merge-pathnames "psyntax-quasischeme.pp" directory))
    (format t "~&Rebuilt psyntax in ~,1Fs~%"
	    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
  (boot))

(defun canonicalize-gensyms (image)
  "Rename the gensyms in IMAGE, which carry this session's prefix (see
*GENSYM-PREFIX*), to g$1, g$2 ... in order of appearance, so that the
image depends only on the sources and the image that built it.  (The
canonical names can't clash with those of a later session.)"
  (let* ((lines (with-open-file (in image)
		  (loop for line = (read-line in nil) while line collect line)))
	 (header (loop for line in lines
		       while (and (plusp (length line)) (char= (char line 0) #\;))
		       collect line))
	 (forms (read-file-forms image))
	 (names (make-hash-table :test #'eq))
	 (count 0))
    (labels ((rename (x)
	       (cond ((consp x)
		      (let ((a (rename (car x))) (d (rename (cdr x))))
			(if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))
		     ((vectorp x) (if (stringp x) x (map 'vector #'rename x)))
		     ((and (symbolp x)
			   (eq (symbol-package x) (find-package "SCHEME"))
			   (let ((name (symbol-name x)))
			     (and (> (length name) (length *gensym-prefix*))
				  (string= *gensym-prefix* name :end2 (length *gensym-prefix*)))))
		      ;; Named as the gensym host primitive names them.
		      (or (gethash x names)
			  (setf (gethash x names)
				(intern (format nil "g$~D" (incf count)) "SCHEME"))))
		     (t x))))
      (let ((forms (mapcar #'rename forms)))
	(with-open-file (out image :direction :output :if-exists :supersede)
	  (dolist (line header) (write-line line out))
	  (terpri out)
	  (dolist (form forms)
	    (funcall qs:*scheme-write* form out)
	    (format out "~%~%~%")))))))

;;; ------------------------------------------------------------------
;;; psyntax's identifier table

(defun table-exports (keys)
  "Names (strings) the build script's identifier->library-map sends to
any of the library KEYS (strings: \"r\" for (rnrs), \"r5\", ...)."
  (let* ((forms (read-file-forms (vendor-file "psyntax-buildscript.ss")))
	 (def (find-if (lambda (f)
			 (and (consp f) (consp (cdr f)) (symbolp (cadr f))
			      (string= (qs:scheme-symbol-name (cadr f)) "identifier->library-map")))
		       forms)))
    (loop for (name . libs) in (cadr (caddr def))
	  when (some (lambda (k) (member (qs:scheme-symbol-name k) keys :test #'string=)) libs)
	    collect (qs:scheme-symbol-name name))))

;;; ------------------------------------------------------------------
;;; Diagnostics

(defun missing-primitives ()
  "Names exported by some psyntax library that have no host binding."
  (let ((pslib (funcall (entry "psyntax:environment") (list (list (sym "quasischeme"))))))
    (declare (ignore pslib))
    nil))
