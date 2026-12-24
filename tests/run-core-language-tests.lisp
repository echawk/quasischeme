; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-

;;;; Tests of the core language's validator (src/check-core.lisp,
;;;; docs/core-language.md): what it accepts, what it rejects and the
;;;; subform it names, where it runs, and that every front end's output
;;;; passes.  Guile's and Racket's compilers are checked on what they
;;;; make without a Guile or Racket installation (on SBCL: their systems
;;;; load nowhere else).
;;;;
;;;; Usage:  sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-core-language-tests.lisp

(require :asdf)
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(defparameter *root*
  (truename (merge-pathnames (make-pathname :directory '(:relative :up))
			     (make-pathname :name nil :type nil
					    :defaults (or *load-truename* *load-pathname*)))))
(pushnew *root* asdf:*central-registry* :test #'equal)

(defun load-quietly (system)
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning))
      (asdf:load-system system))))

(load-quietly :quasischeme/api)
(quasischeme-api::ensure-psyntax)	; *HOST*, whose keywords the validator asks

(defvar *run* 0)
(defvar *passed* 0)

(defun check (name ok)
  (incf *run*)
  (if ok (incf *passed*) (format t "~&FAIL ~A~%" name)))

(defun rd (text)
  "The first datum of TEXT, core Scheme."
  (with-input-from-string (in text) (funcall qs:*scheme-read* in)))

(defun rejection (form)
  "The INVALID-CORE that checking FORM signals, or NIL."
  (handler-case (progn (qsx::check-core form) nil)
    (qsx::invalid-core (e) e)))

;;; ------------------------------------------------------------------
;;; Accepted

(dolist (text '("'1" "12" "\"a string\"" "#\\a" "#t" "#f" "x" "'()"
		"(if a b c)"
		"(begin)"		; a top level that only defined syntax
		"(begin (define x '#f) (begin (define y (lambda () x))) (y))"
		"(set! x '1)"
		"(lambda () '1)" "(lambda (a b) (cons a b))"
		"(lambda (a . rest) rest)" "(lambda all all)"
		"(letrec ((f (lambda (n) (g n))) (g (lambda (m) (f m)))) (f '1))"
		"(letrec () '1)"
		"(primitive car)" "((primitive for-each) (primitive display) '(1 2))"
		"((lambda (a b) (begin (set! a '1) (set! b (lambda () a)) (b))) '#f '#f)"
		"(call-with-values (lambda () (values '1 '2)) (lambda (a b) a))"
		;; a call of anything is a form: wrong only when it runs
		"('5 '6)"
		;; quoted data isn't code
		"'(lambda (x x) . if)" "(f '#0=(a #0# . #0#) '#1=#(#1#))"))
  (let ((e (rejection (rd text))))
    (check (format nil "accepted: ~A~@[ (~A)~]" text e) (null e))))

(check "a lexical of no package, bound"
       (let ((v (qsx::make-lexical "v")))
	 (null (rejection (list (qsx::sym "lambda") (list v) v)))))
(check "a lexical of no package, defined at the top of the same form"
       (let ((v (qsx::make-lexical "v")))
	 (null (rejection (list (qsx::sym "begin") (list (qsx::sym "define") v '1) v)))))
(check "nested a million deep, in constant control stack"
       (let ((form (qsx::sym "x")))
	 ;; ABCL's EQ tables hash a cons by what's in it, four deep, so these
	 ;; all collide
	 (loop repeat #-abcl 1000000 #+abcl 10000 do (setq form (list (qsx::sym "car") form)))
	 (null (rejection form))))
(check "a million operands"
       (null (rejection (cons (qsx::sym "list") (make-list 1000000 :initial-element 1)))))

;;; ------------------------------------------------------------------
;;; Rejected: the text, the bad subform's text, and a part of the reason

(loop for (text bad reason)
	in '(("()" "()" "neither a variable")
	     ("(quote)" "(quote)" "one datum")
	     ("(quote a b)" "(quote a b)" "one datum")
	     ("(f (if a b))" "(if a b)" "two branches")
	     ("(f (if a b c d))" "(if a b c d)" "two branches")
	     ("(f (begin))" "(begin)" "empty begin")
	     ("(f a . b)" "(f a . b)" "dotted")
	     ("(begin a . b)" "(begin a . b)" "dotted")
	     ("(f if)" "if" "keyword")
	     ("(set! lambda '1)" "lambda" "keyword")
	     ("(lambda (begin) '1)" "begin" "keyword")
	     ("(let ((x '1)) x)" "let" "macro")
	     ("(f (cond (a b)))" "cond" "macro")
	     ("(f (letrec* ((a '1)) a))" "(letrec* ((a '1)) a)" "front ends lower")
	     ("(case-lambda ((a) a))" "(case-lambda ((a) a))" "front ends lower")
	     ("(set! x)" "(set! x)" "a variable and an expression")
	     ("(set! '1 '2)" "'1" "not a variable")
	     ("(set! car '1)" "car" "assignment of a primitive")
	     ("(lambda (x))" "(lambda (x))" "one body")
	     ("(f (lambda (x) (g x) x))" "(lambda (x) (g x) x)" "one body")
	     ("(lambda (x 3) x)" "3" "not a variable")
	     ("(lambda (x . 3) x)" "3" "not a variable")
	     ("(lambda (x #f) x)" "#f" "not a variable")
	     ("(lambda (x y x) y)" "x" "bound twice")
	     ("(lambda (x . x) x)" "x" "bound twice")
	     ("(lambda (x) (lambda (x) x))" "x" "bound twice")
	     ("(lambda (map) (map '1))" "map" "primitive's name")
	     ("(letrec x x)" "x" "list of bindings")
	     ("(letrec ((a '1) . b) a)" "((a '1) . b)" "dotted")
	     ("(letrec (a) a)" "a" "not a binding")
	     ("(letrec ((a '1 '2)) a)" "(a '1 '2)" "not a binding")
	     ("(letrec ((a '1) (a '2)) a)" "a" "bound twice")
	     ("(letrec ((a '1)))" "(letrec ((a '1)))" "one body")
	     ("(f (define x '1))" "(define x '1)" "top level")
	     ("(lambda () (begin (define x '1) x))" "(define x '1)" "top level")
	     ("(define x)" "(define x)" "a variable and an expression")
	     ("(define (f x) x)" "(f x)" "not a variable")
	     ("(primitive \"car\")" "\"car\"" "not a variable")
	     ("(primitive car cdr)" "(primitive car cdr)" "one name")
	     ("(f ((lambda (x) x) '1) x)" "x" "outside the form that binds it")
	     ("(f x (lambda (x) x))" "x" "outside the form that binds it"))
      do (let ((e (rejection (rd text))))
	   (check (format nil "rejected: ~A, naming ~A as ~A (~A)" text bad reason e)
		  (and e (equal (qsx::invalid-core-form e) (rd bad))
		       (search reason (qsx::invalid-core-reason e))
		       ;; the message shows it
		       (search (qsx::core-datum-text (rd bad)) (princ-to-string e))))))

(flet ((rejected-as (form bad reason)
	 (let ((e (rejection form)))
	   (and e (eq (qsx::invalid-core-form e) bad)
		(search reason (qsx::invalid-core-reason e))
		;; the message prints, whatever the form's shape
		(< (length (princ-to-string e)) 2000)))))
  (let ((v (qsx::make-lexical "v")))
    (check "rejected: an unbound lexical of no package"
	   (rejected-as (list (qsx::sym "f") v) v "unbound lexical")))
  (check "rejected: a Lisp symbol"
	 (rejected-as (list (qsx::sym "f") 'cl-user::x) 'cl-user::x "Lisp symbol"))
  (check "rejected: an unquoted object"
	 (let ((table (make-hash-table)))
	   (rejected-as (list (qsx::sym "f") table) table "neither a variable")))
  (let ((form (rd "(f . #0=(a . #0#))")))
    (check "rejected: circular operands" (rejected-as form form "circular")))
  (let ((form (rd "#0=(f (g #0#))")))
    (check "rejected: code that contains itself" (rejected-as form form "contains itself")))
  (let ((form (rd "#0=(begin #0#)")))
    (check "rejected: a top-level begin that contains itself" (rejected-as form form "contains itself")))
  (check "rejected: circular formals"
	 (let ((form (rd "(lambda #0=(a b . #0#) '1)")))
	   (rejected-as form (car (second form)) "bound twice")))
  (check "rejected: circular bindings"
	 (let ((form (rd "(letrec #0=((a '1) . #0#) '1)")))
	   (rejected-as form (second form) "circular"))))

;;; ------------------------------------------------------------------
;;; Where it runs

(defmacro with-checking ((on) &body body)
  `(let ((qsx::*check-core* ,on)) ,@body))

(defun signals-p (thunk)
  (handler-case (progn (funcall thunk) nil) (qsx::invalid-core () t)))

(let ((bad (rd "(f (if a b))")))
  (check "on, HOST-EVAL checks the form it is given"
	 (with-checking (t) (signals-p (lambda () (qsx:host-eval bad)))))
  (check "on, so does TRANSLATE-TOP-LEVEL (compiled programs and modules)"
	 (with-checking (t) (signals-p (lambda () (qsx::translate-top-level bad)))))
  (check "on, so does THUNK-FORM (cached libraries)"
	 (with-checking (t) (signals-p (lambda () (qsx::thunk-form bad))))))
(check "off, nothing is checked"
       (with-checking (nil)
	 (let ((before qsx::*core-forms-checked*))
	   (and (eql 3 (qsx:host-eval (rd "((lambda (a) (begin a '3)) '1)")))
		(= before qsx::*core-forms-checked*)))))
(check "a rejected form is counted"
       (let ((before qsx::*core-forms-rejected*))
	 (rejection (rd "(if)"))
	 (= qsx::*core-forms-rejected* (1+ before))))
(let ((old (uiop:getenv "QUASISCHEME_CHECK_CORE")) (on qsx::*check-core*))
  (check "QUASISCHEME_CHECK_CORE=1 turns it on, and nothing else does"
	 (equal '(nil nil t)
		(loop for value in '("" "0" "1")
		      do (setf (uiop:getenv "QUASISCHEME_CHECK_CORE") value)
		      collect (progn (qsx::read-check-core) (and qsx::*check-core* t)))))
  (setf (uiop:getenv "QUASISCHEME_CHECK_CORE") (or old ""))
  (setq qsx::*check-core* on))

;;; ------------------------------------------------------------------
;;; The front ends' output

(defun passes (name form)
  "Check that FORM, NAME's, is core, and that it still is opened and optimized."
  (let ((e (or (rejection form)
	       ;; what the later passes read is core too
	       (rejection (qsx::open-top-level form)))))
    (check (format nil "~A~@[: ~A~]" name e) (null e))))

(check "psyntax's own image, as it was built"
       (loop for form in (qsx::read-file-forms (qsx::vendor-file "psyntax-quasischeme.pp"))
	     never (rejection form)))

(defparameter *expressions*
  '("(let loop ((i 0) (acc '())) (if (< i 3) (loop (+ i 1) (cons i acc)) acc))"
    "(let* ((x 1) (y x)) (let ((x y)) (set! x 2) (cons x y)))"
    "(letrec ((even? (lambda (n) (or (= n 0) (odd? (- n 1))))) (odd? (lambda (n) (and (> n 0) (even? (- n 1)))))) (even? 4))"
    "(let () (define a 1) (define (f . r) (cons a r)) (set! a 2) (f a))"
    "(case (* 2 3) ((2 3 5) 'prime) ((1.5 a) 'b) (else '()))"
    "(do ((i 0 (+ i 1))) ((= i 3) i) (vector i))"
    "(call-with-values (lambda () (values 1 2)) list)"
    "`(1 ,(+ 1 1) ,@(list 3) #(4 ,5))"
    "(cond ((assv 2 '((1 . a) (2 . b))) => cdr) (else (if #f #f)))"
    "(call-with-current-continuation (lambda (k) (dynamic-wind (lambda () 1) (lambda () (k 2)) (lambda () 3))))"
    "(let-syntax ((swap! (syntax-rules () ((_ a b) (let ((t a)) (set! a b) (set! b t)))))) (let ((t 1) (u 2)) (swap! t u) (list t u)))"
    "(force (delay (+ 1 2)))"))

(loop for (language expand . more)
	in `(("R5RS" r5rs:expand)
	     ("R6RS" r6rs:expand
		     "(case-lambda ((a) a) ((a b . c) c))"
		     "(letrec* ((a 1) (b a)) b)"
		     "(guard (e (#t (condition-message e))) (error 'f \"no\"))"
		     "(let-values (((a . b) (values 1 2)) (c (values))) (list a b c))"
		     "(syntax-case #'(a b) () ((x y) #'(y x)))")
	     ("R7RS" r7rs:expand
		     "(case (* 2 3) ((2 3) => list) (else => vector))"
		     "(case-lambda ((a) a) ((a b . c) c))"
		     "(letrec* ((a 1) (b a)) b)"
		     "(let ((p (make-parameter 1))) (parameterize ((p 2)) (p)))"
		     "(let () (define-record-type point (make-point x) point? (x point-x)) (point-x (make-point 1)))"
		     "(let () (define-values (a b . c) (values 1 2 3)) (list a b c))"
		     "(guard (e ((symbol? e) e)) (raise 'oops))"))
      do (dolist (text (append *expressions* more))
	   (passes (format nil "~A: ~A" language text) (funcall expand text))))

(check "whole programs and libraries, evaluated with checking on"
       (with-checking (t)
	 (let ((checked qsx::*core-forms-checked*) (rejected qsx::*core-forms-rejected*))
	   (and (equal '(3 1)
		       (r7rs:eval "(define-library (core test) (export twice) (import (scheme base))
				     (begin (define-syntax twice (syntax-rules () ((_ e) (begin e e))))))
				   (import (scheme base) (core test))
				   (define n 0)
				   (define (bump!) (set! n (+ n 1)) n)
				   (define k #f)
				   (list (+ 1 (call-with-current-continuation (lambda (c) (set! k c) (twice (bump!)))))
					 (vector-length (vector k)))"))
		(> qsx::*core-forms-checked* checked)
		(= qsx::*core-forms-rejected* rejected)))))

#+sbcl
(flet ((loaded-p (system)
	 (handler-case (progn (load-quietly system) t)
	   (error (e) (format t "~&~A not checked: ~A~%" system e) nil))))
  ;; Guile's own expander needs its boot-9; the pre-expander makes the
  ;; same Tree-IL without it (src/guile/compile.lisp)
  (when (loaded-p :quasischeme/guile)
    (flet ((g (name &rest args) (apply 'uiop:symbol-call "QUASISCHEME-GUILE" name args)))
      (handler-bind ((warning #'muffle-warning))
	(g "INSTALL-COMPILER-PRIMITIVES")
	(setf (symbol-value (uiop:find-symbol* "*GUILE-SOURCE-DIRECTORY*" "QUASISCHEME-GUILE")) *root*)
	(g "INSTALL-ROOT-BINDINGS")
	(g "INSTALL-ELISP-LIST-PROCEDURES"))
      (dolist (text (append
		     '("(define (f x) (g x (lambda y (car y))))"
		       "(letrec* ((a 1) (f (lambda (n) (if (= n 0) a (f (- n 1))))) (b (f a))) b)"
		       "(letrec ((a (list 1)) (b (list 2))) (cons a b))"
		       "(letrec* ((a (lambda () b)) (b (vector a))) (a))"
		       "(case-lambda ((a) a) ((a b . c) c))"
		       "(lambda* (a #:optional (b 2) (c b) #:key (d 3) (e d) #:rest r) (list a b c d e r))"
		       "(begin (define a 1) (set! a 2) (case a ((1 2) 'x) (else (vector a))))"
		       "(let ((a (f 1)) (g (lambda () 2))) (letrec* ((h (lambda () (g)))) (h)))"
		       "((@@ primitive car) (@ (guile) cons))"
		       "(call-with-prompt 'tag (lambda () (abort-to-prompt 'tag 1)) (lambda (k x) x))"
		       "`(1 ,(append '(2) '(3)) #(4))")
		     (list (first *expressions*) (second *expressions*))))
	(let ((core (progv (list (uiop:find-symbol* "*LEXICALS*" "QUASISCHEME-GUILE")) (list (make-hash-table :test 'eq))
		      (g "COMPILE-TREE-IL" (g "PRE-EXPAND" (with-input-from-string (in text) (g "GUILE-READ" in)))))))
	  (passes (format nil "Guile: ~A" text) core)
	  ;; a big form's lets made definitions (EVAL-TREE-IL)
	  (passes (format nil "Guile, flattened: ~A" text) (g "FLATTEN-TOP-LEVEL-LETS" core))))
      ;; Guile's own arithmetic, which the optimizer types as the standard
      ;; one (QSM-0.48)
      (check "Guile: its arithmetic typed"
	     (let ((qsx::*vi* (make-hash-table)))
	       (equal (mapcar (lambda (name) (qsx::typed-name (list (qsx::sym name)))) '("%guile-<" "%guile-sub2" "%guile-/"))
		      '("<" "-" "/"))))))
  ;; the linklets of tests/racket/linklets/, lowered whole and split
  (when (loaded-p :quasischeme/racket)
    (flet ((r (name &rest args) (apply 'uiop:symbol-call "QUASISCHEME-RACKET" name args)))
      (handler-bind ((warning #'muffle-warning)) (r "LINKLET-BOOT"))
      (dolist (file (directory (merge-pathnames "tests/racket/linklets/*.rktl" *root*)))
	(let ((n 0))
	  (dolist (form (r "READ-RACKET-FILE" file))
	    (let ((form (if (qsl:keyword-head-p form "define-linklet") (third form) form)))
	      (dolist (split '(nil t))
		;; an import set's first element names its instance
		;; (RUN-LINKLET-FORMS)
		(let ((core (r "COMPILED-LINKLET-FORM"
			       (r "COMPILE-LINKLET-FORM"
				  (list* (first form) (mapcar #'cdr (second form)) (cddr form))
				  :split split))))
		  (dolist (c (if split (cddr core) (list core)))
		    (passes (format nil "Racket: ~A.rktl, linklet form ~D" (pathname-name file) (incf n))
			    c)))))))))))

(format t "~&Core language: ~D of ~D tests passed.~%" *passed* *run*)
(uiop:quit (if (= *passed* *run*) 0 1))
