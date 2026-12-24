; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-
;;;; cpmodcons: recursion that builds a list, made a loop ("tail recursion
;;;; modulo cons"; docs/deep-recursion.md), after cp0 and before cptypes, on
;;;; the core forms every mode makes (OPTIMIZE-CORE, src/cp0.lisp).
;;;;
;;;;   (define (evens l)
;;;;     (cond ((null? l) '())
;;;;           ((even? (car l)) (cons (car l) (evens (cdr l))))
;;;;           (else (evens (cdr l)))))
;;;;
;;;; calls itself for each element to have the rest of the list to put in
;;;; the pair, so the stack grows with the list, and each frame is written
;;;; and read again.  But all that is left to do after the call is to store
;;;; its value in the pair, which can be made before, and the callee told
;;;; where its value goes:
;;;;
;;;;   (define (evens l0)
;;;;     (let ((head (cons #f '())))
;;;;       (let loop ((last head) (l l0))
;;;;         (cond ((null? l) (set-cdr! last '()))
;;;;               ((even? (car l))
;;;;                (let ((p (cons (car l) '()))) (set-cdr! last p) (loop p (cdr l))))
;;;;               (else (loop last (cdr l)))))
;;;;       (cdr head)))
;;;;
;;;; HEAD goes on the stack (%cp-new-head).  A list of 500 takes a third of
;;;; the time, and a list of a few pairs the same as before.
;;;;
;;;; Nothing can see a pair before it has its cdr, unless a continuation
;;;; captured in the recursion is called again after the list was returned:
;;;; the second return would change the first one's list.  So it's only done
;;;; to a procedure that can't capture one (FIND-SAFE-PROCEDURES,
;;;; src/continuations.lisp), or in a program that can't, or where
;;;; continuations are escape-only.  What is in the cons's car is evaluated
;;;; before the call as it was, so the order of effects is the same.
;;;;
;;;; QUASISCHEME_MODCONS=0 turns the pass off.  It's all portable.

(in-package "QUASISCHEME-PSYNTAX")

(defvar *modcons* :unset "Whether to do it: QUASISCHEME_MODCONS=0 says not.")

#+sbcl (pushnew (lambda () (setq *modcons* :unset)) sb-ext:*init-hooks*)

(defun modcons-p ()
  (when (eq *modcons* :unset)
    (setq *modcons* (not (equal (uiop:getenv "QUASISCHEME_MODCONS") "0"))))
  *modcons*)

(defvar *modcons-loops* 0 "How many procedures were made loops, for the tests.")

(defun cons-call-p (e)
  (and (consp e) (equal (primitive-call-name e) "cons") (= (length e) 3)))

(defun let-call-p (e)
  "Whether E is ((lambda (v ...) body) arg ...), one body and as many arguments."
  (and (consp e) (cp-lambda-p (car e)) (proper-list-p (cadr (car e))) (proper-list-p e)
       (null (cdddr (car e))) (= (length (cadr (car e))) (length (cdr e)))))

(defun modcons-tail-p (e f n &optional inside)
  "Whether E, in tail position, may end in a call of F, with N arguments,
as the cdr of a pair (or, if INSIDE, at all)."
  (cond ((atom e) nil)
	((quote-p e) nil)
	((cp-lambda-p e) nil)
	((eq (car e) f) (and inside (= (length (cdr e)) n)))
	((cons-call-p e) (modcons-tail-p (third e) f n t))
	((let-call-p e) (modcons-tail-p (third (car e)) f n inside))
	(t (case (cp-keyword (car e))
	     (:if (some (lambda (x) (modcons-tail-p x f n inside)) (cddr e)))
	     (:begin (modcons-tail-p (car (last e)) f n inside))
	     ((:letrec :letrec*) (and (null (cdddr e)) (modcons-tail-p (caddr e) f n inside)))))))

(defun modcons-body (e f n loop last)
  "E, in tail position in F, as an expression that puts its value in LAST's
cdr, calling LOOP for F."
  (let ((store (sym "%cp-set-cdr!")))
    (labels ((walk (e last)
	       (cond ((or (atom e) (quote-p e) (cp-lambda-p e)) (list store last e))
		     ((and (eq (car e) f) (= (length (cdr e)) n)) (list* loop last (cdr e)))
		     ((and (cons-call-p e) (modcons-tail-p (third e) f n t))
		      (let ((p (fresh)))
			`((,(sym "lambda") (,p)
			   (,(sym "begin") (,store ,last ,p) ,(walk (third e) p)))
			  (,(car e) ,(second e) ,(cp-quote '())))))
		     ((let-call-p e)
		      (cons (list (car (car e)) (cadr (car e)) (walk (third (car e)) last)) (cdr e)))
		     (t (case (cp-keyword (car e))
			  (:if (if (cdddr e)
				   (list* (car e) (cadr e) (mapcar (lambda (x) (walk x last)) (cddr e)))
				   (list store last e)))
			  (:begin (append (butlast e) (list (walk (car (last e)) last))))
			  ((:letrec :letrec*)
			   (if (null (cdddr e))
			       (list (car e) (cadr e) (walk (caddr e) last))
			       (list store last e)))
			  (t (list store last e)))))))
      (walk e last))))

(defun cpmodcons (form)
  "FORM, a core form cp0 has optimized, with its procedures that build a
list by calling themselves made loops.  *VI* is FORM's."
  (let ((safe :unknown))
    (labels
	((safe-p (f)
	   (or (not *full-continuations*) *no-captures*
	       (progn
		 (when (eq safe :unknown)
		   (setq safe (let ((*known-procedures* nil) (*safe-procedures* nil))
				(find-safe-procedures form))))
		 (gethash f safe))))
	 (binding (b)
	   (let ((f (car b)) (l (cadr b)))
	     (if (and (consp (cdr b)) (cp-lambda-p l) (proper-list-p (cadr l)) (null (cdddr l))
		      (not (assigned-p f))
		      (modcons-tail-p (caddr l) f (length (cadr l)))
		      (safe-p f))
		 (list f (looping f l))
		 (cons f (mapcar #'walk (cdr b))))))
	 (looping (f l)
	   (incf *modcons-loops*)
	   (let* ((formals (cadr l)) (body (caddr l))
		  (outer (mapcar #'fresh-variable formals))
		  (loop (fresh-variable f)) (last (fresh)) (head (fresh)) (marker nil))
	     ;; a name for the procedure stays first in its body
	     (when (and (consp body) (eq (cp-keyword (car body)) :begin) (name-marker-p (cadr body)))
	       (setq marker (cadr body)
		     body (if (cdddr body) (cons (car body) (cddr body)) (caddr body))))
	     (let ((new `((,(sym "lambda") (,head)
			   (,(sym "letrec")
			    ((,loop (,(sym "lambda") (,last ,@formals)
				     ,(modcons-body (walk body) f (length formals) loop last))))
			    (,(sym "begin") (,loop ,head ,@outer) (,(sym "%cp-cdr") ,head))))
			  (,(sym "%cp-new-head")))))
	       (list (car l) outer (if marker (list (sym "begin") marker new) new)))))
	 (walk (e)
	   (cond ((atom e) e)
		 ((quote-p e) e)
		 ((and (member (cp-keyword (car e)) '(:letrec :letrec*)) (listp (cadr e)))
		  (list* (car e) (mapcar #'binding (cadr e)) (mapcar #'walk (cddr e))))
		 (t (let ((a (walk (car e))) (d (walk-rest (cdr e))))
		      (if (and (eq a (car e)) (eq d (cdr e))) e (cons a d))))))
	 (walk-rest (l)
	   (if (atom l)
	       l
	       (let ((a (walk (car l))) (d (walk-rest (cdr l))))
		 (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d))))))
      (walk form))))

(defun install-cpmodcons-primitives ()
  (flet ((primitive (name function code)
	   (host-set! name function)
	   (set-compiler-macro (location (sym name))
		 (lambda (form env)
		   (declare (ignore env))
		   (if (and (consp form) (not (eq (car form) 'funcall)))
		       (apply code (cdr form))
		       form)))))
    ;; STACK-ALLOCATE-MARKED (src/cpdx.lisp) puts a variable's on the stack
    (primitive "%cp-new-head" (lambda () (list nil)) (lambda () '(list nil)))
    (primitive "%cp-cdr" (lambda (p) (cdr p))
	       (lambda (p) `(cdr (#+sbcl sb-ext:truly-the #-sbcl the cons ,p))))
    (primitive "%cp-set-cdr!" (lambda (p x) (setf (cdr p) x) qs:unspecific)
	       (lambda (p x)
		 `(progn (setf (cdr (#+sbcl sb-ext:truly-the #-sbcl the cons ,p)) ,x) nil))))
  (register-primitive-names '("%cp-new-head" "%cp-cdr" "%cp-set-cdr!")))
