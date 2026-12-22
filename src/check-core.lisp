; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; The core language's validator (docs/core-language.md, which has the
;;;; grammar and says where each rule comes from).
;;;;
;;;; Every front end hands the back end core Scheme.  The passes that read
;;;; it take its shape for granted: a lambda's second body form is
;;;; dropped by one (src/continuations.lisp), a one-armed if's missing
;;;; branch read as () by another, a variable named like a primitive
;;;; taken for it.  CHECK-CORE signals INVALID-CORE for such a form, naming
;;;; the bad part, before any pass sees it.
;;;;
;;;; QUASISCHEME_CHECK_CORE=1 checks every form that enters HOST-EVAL, and
;;;; those that go to a compiled file instead (CHECKED-CORE's callers).
;;;; Off, the cost is a test of *CHECK-CORE* per top-level form.
;;;;
;;;; The walk keeps its own stack, so that a program nested as deep as the
;;;; heap allows is checked in constant control stack.  It doesn't enter
;;;; quoted data, which may be circular (R7RS 2.4) or hold any object at
;;;; all: Guile's variable sites, Racket's paths.

(in-package "QUASISCHEME-PSYNTAX")

(defun core-datum-text (x)
  "X printed for an error message: cut off in depth, width and length,
so that circular and big forms print too."
  (let ((text (let ((*print-level* 5) (*print-length* 10) (*print-circle* nil)
		    (*print-pretty* nil) (*print-readably* nil)
		    (*package* (find-package "SCHEME")))
		(if (null x) "()" (prin1-to-string x)))))
    (if (> (length text) 400) (concatenate 'string (subseq text 0 400) " ...") text)))

(define-condition invalid-core (error)
  ((reason :initarg :reason :reader invalid-core-reason
	   :documentation "What is wrong, a string.")
   (form :initarg :form :reader invalid-core-form
	 :documentation "The bad subform.")
   (context :initarg :context :reader invalid-core-context
	    :documentation "The form it is directly in, or NIL at the top."))
  (:documentation "A front end produced something that isn't core Scheme.")
  (:report (lambda (c stream)
	     (format stream "invalid core form: ~A: ~A~@[~%  in: ~A~]"
		     (invalid-core-reason c) (core-datum-text (invalid-core-form c))
		     (and (invalid-core-context c) (core-datum-text (invalid-core-context c)))))))

(defvar *core-forms-checked* 0 "How many top-level forms CHECK-CORE has been given.")
(defvar *core-forms-rejected* 0
  "How many of them it rejected: a program's handler may hide the error.")

(defun core-list-length (l)
  "L's length, or :DOTTED or :CIRCULAR if it isn't a proper list."
  (loop with slow = l
	for fast = l then (cddr fast)
	for n from 0 by 2
	do (cond ((null fast) (return n))
		 ((atom fast) (return :dotted))
		 ((null (cdr fast)) (return (1+ n)))
		 ((atom (cdr fast)) (return :dotted)))
	   (when (plusp n)
	     (setq slow (cdr slow))
	     (when (eq slow fast) (return :circular)))))

(defun core-literal-p (x)
  "Whether X is a constant that needs no quote (LITERAL?, src/form.scm)."
  (or (numberp x) (stringp x) (characterp x) (simple-vector-p x)
      (eq x qs:true) (eq x qs:false)))

(defun core-keyword-name-p (x)
  "Whether symbol X has a core keyword's name.  Some passes compare names
(KEYWORD-P, src/continuations.lisp), so another symbol of the same name
won't do either."
  (member (symbol-name x)
	  '("QUOTE" "IF" "BEGIN" "SET!" "DEFINE" "LAMBDA" "LETREC" "PRIMITIVE"
	    "LETREC*" "CASE-LAMBDA")
	  :test #'string=))

(defun translator-keyword-p (x)
  "Whether X, a Scheme symbol, is a macro or special form in *HOST*."
  (and (symbol-package x)
       (qsl:binding-defined-p *host* x)
       (not (host-variable-name-p x))))

(defun check-core (form)
  "FORM, if it is a core top-level form; else signal INVALID-CORE."
  (incf *core-forms-checked*)
  (let ((bound (make-hash-table :test 'eq))	; lexical -> :IN or :OUT of scope here
	(free (make-hash-table :test 'eq))	; other variable -> the first form it's in
	(defined (make-hash-table :test 'eq))	; variables FORM's definitions define
	(active (make-hash-table :test 'eq))	; the forms being checked: a circle's meet again
	(stack '()))
    (labels ((bad (reason form context)
	       (incf *core-forms-rejected*)
	       (error 'invalid-core :reason reason :form form :context context))
	     (later (kind x context) (push (list kind x context) stack))
	     (expression-later (x context) (later :expression x context))
	     (all-later (kind forms context)
	       ;; left to right: the last pushed is the first out
	       (dolist (x (reverse forms)) (later kind x context)))
	     (parts (form context)
	       ;; FORM's length, a proper list's
	       (let ((n (core-list-length form)))
		 (case n
		   (:dotted (bad "a dotted form" form context))
		   (:circular (bad "a circular form" form context))
		   (t n))))
	     (variable-name (v context)
	       ;; V must be a Scheme variable's name, not a keyword's
	       (cond ((or (not (symbolp v)) (null v) (eq v qs:false) (eq v qs:true))
		      (bad "not a variable" v context))
		     ((core-keyword-name-p v)
		      (bad "a keyword where a variable belongs" v context))
		     ((not (scheme-symbol-p v))
		      (bad "a Lisp symbol where a Scheme variable belongs" v context))
		     ((and (not (gethash v bound)) (translator-keyword-p v))
		      (bad "a macro of the translator's where a variable belongs" v context))))
	     (reference (v context)
	       (variable-name v context)
	       (case (gethash v bound)
		 (:in)
		 (:out (bad "a variable outside the form that binds it" v context))
		 (t (unless (gethash v free) (setf (gethash v free) context)))))
	     (bind (v context)
	       (variable-name v context)
	       (cond ((gethash v bound) (bad "a variable bound twice" v context))
		     ((primitive-symbol-p v) (bad "a binding of a primitive's name" v context))
		     ((nth-value 1 (gethash v free))
		      (bad "a variable outside the form that binds it" v (gethash v free))))
	       (setf (gethash v bound) :in))
	     (bind-formals (formals context)
	       ;; the variables of FORMALS: a circular list binds one twice
	       (let ((vars '()))
		 (loop for l = formals then (cdr l)
		       while l
		       do (let ((v (if (consp l) (car l) l)))
			    (bind v context)
			    (push v vars)
			    (unless (consp l) (return))))
		 vars))
	     (scope (vars) (when vars (later :end-scope vars nil)))
	     (special-form (keyword form n context)
	       (flet ((takes (count what)
			(unless (= n (1+ count)) (bad what form context))))
		 (ecase keyword
		   (:quote (takes 1 "quote takes one datum"))
		   (:primitive
		    (takes 1 "primitive takes one name")
		    (variable-name (cadr form) form))
		   (:if
		    (takes 3 "if takes a test and two branches")
		    (all-later :expression (cdr form) form))
		   (:begin
		    (when (= n 1) (bad "an empty begin in an expression" form context))
		    (all-later :expression (cdr form) form))
		   (:set!
		    (takes 2 "set! takes a variable and an expression")
		    (reference (cadr form) form)
		    (when (primitive-symbol-p (cadr form))
		      (bad "an assignment of a primitive" (cadr form) form))
		    (expression-later (caddr form) form))
		   (:lambda
		    (takes 2 "lambda takes formals and one body expression")
		    (scope (bind-formals (cadr form) form))
		    (expression-later (caddr form) form))
		   (:letrec
		    (takes 2 "letrec takes bindings and one body expression")
		    (let ((bindings (cadr form)))
		      (parts-of-bindings bindings form)
		      (scope (mapcar (lambda (b) (bind (car b) form) (car b)) bindings))
		      (expression-later (caddr form) form)
		      (dolist (b (reverse bindings)) (expression-later (cadr b) b))))
		   (:define (bad "a definition that isn't at top level" form context))
		   ((:letrec* :case-lambda)
		    (bad "a form the front ends lower, which the back end doesn't translate"
			 form context)))))
	     (parts-of-bindings (bindings context)
	       (if (listp bindings)
		   (parts bindings context)
		   (bad "not a list of bindings" bindings context))
	       (dolist (b bindings)
		 (unless (and (consp b) (eql (core-list-length b) 2))
		   (bad "not a binding, (variable expression)" b context))))
	     (compound (form context)
	       (let ((n (parts form context)) (head (car form)))
		 (when (gethash form active) (bad "a form that contains itself" form context))
		 (setf (gethash form active) t)
		 (later :end-form form nil)
		 (if (and (symbolp head) (cp-keyword head))
		     (special-form (cp-keyword head) form n context)
		     (all-later :expression form form))))
	     (expression (x context)
	       (cond ((consp x) (compound x context))
		     ((core-literal-p x))
		     ((and x (symbolp x)) (reference x context))
		     (t (bad "neither a variable nor a self-evaluating constant" x context))))
	     (definition (form context)
	       (unless (= (parts form context) 3)
		 (bad "define takes a variable and an expression" form context))
	       (let ((v (cadr form)))
		 (variable-name v form)
		 (when (gethash v bound) (bad "a definition of a lexical variable" v form))
		 (setf (gethash v defined) t)
		 (expression-later (caddr form) form)))
	     (top-level (x context)
	       (case (and (consp x) (symbolp (car x)) (cp-keyword (car x)))
		 (:define (definition x context))
		 ;; empty too: psyntax's expansion of a form that only defines
		 ;; syntax (EXPAND-TOP-LEVEL-1)
		 (:begin (parts x context)
		  (when (gethash x active) (bad "a form that contains itself" x context))
		  (setf (gethash x active) t)
		  (later :end-form x nil)
		  (all-later :top-level (cdr x) x))
		 (t (expression x context)))))
      (top-level form nil)
      (loop while stack
	    do (destructuring-bind (kind x context) (pop stack)
		 (ecase kind
		   (:expression (expression x context))
		   (:top-level (top-level x context))
		   (:end-scope (dolist (v x) (setf (gethash v bound) :out)))
		   (:end-form (remhash x active)))))
      ;; a symbol of no package is a compiler's lexical (MAKE-LEXICAL): no
      ;; other form can have defined it
      (maphash (lambda (v context)
		 (unless (or (symbol-package v) (gethash v defined))
		   (bad "an unbound lexical variable" v context)))
	       free)))
  form)
