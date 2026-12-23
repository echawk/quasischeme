; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-
;;;; Tests of the optimizer's passes (src/cp0.lisp and after): for now
;;;; cpcommonize (src/cpcommonize.lisp), which merges a letrec's
;;;; procedures that differ only in their variables' names.
;;;;
;;;; Usage:  sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-optimizer-tests.lisp

(require :asdf)
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))
(let* ((here (make-pathname :name nil :type nil
			    :defaults (or *load-truename* *load-pathname*)))
       (root (merge-pathnames (make-pathname :directory '(:relative :up)) here)))
  (pushnew (truename root) asdf:*central-registry* :test #'equal))
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system :quasischeme/api)))

(quasischeme-api::ensure-psyntax)	; *HOST*, which analyze asks

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (name ok)
  (if ok
      (incf *passed*)
      (progn (incf *failed*) (format t "~&FAIL ~A~%" name))))

(defun s (name) (qsx::sym name))

(defun core (tree)
  "TREE with its keywords and variables as the core's symbols: a symbol
named X becomes (sym \"x\")."
  (cond ((and (symbolp tree) tree) (s (string-downcase (symbol-name tree))))
	((consp tree) (cons (core (car tree)) (core (cdr tree))))
	(t tree)))

(defun commonize (tree)
  (let ((qsx::*cpcommonize-merges* 0))
    (values (qsx::cpcommonize (core tree)) qsx::*cpcommonize-merges*)))

(defun binders (letrec) (mapcar #'car (second letrec)))

;;; two procedures equal but for their variables' names: one binding
;;; left, and both calls go to it
(multiple-value-bind (out merges)
    (commonize '(letrec ((a (lambda (x) (car (cdr x))))
			 (b (lambda (y) (car (cdr y)))))
		  (list (a l) (b l))))
  (check "identical procedures merged" (= merges 1))
  (check "one binding kept" (equal (binders out) (list (s "a"))))
  (check "the dropped one's calls go to the kept one"
	 (equal (third out) (core '(list (a l) (a l))))))

;;; different bodies, or different free variables: nothing merged
(check "different bodies kept apart"
       (= 0 (nth-value 1 (commonize '(letrec ((a (lambda (x) (car x)))
					      (b (lambda (y) (cdr y))))
				       (list (a l) (b l)))))))
(check "different free variables kept apart"
       (= 0 (nth-value 1 (commonize '(letrec ((a (lambda (x) (p x)))
					      (b (lambda (y) (q y))))
				       (list (a l) (b l)))))))

;;; nested binders renamed in order: equal up to the inner names too
(check "nested lambdas compared up to their binders"
       (= 1 (nth-value 1 (commonize '(letrec ((a (lambda (x) ((lambda (u) (car u)) x)))
					      (b (lambda (y) ((lambda (v) (car v)) y))))
				       (list (a l) (b l)))))))

;;; a sibling's reference to the dropped procedure is rewritten too
(multiple-value-bind (out merges)
    (commonize '(letrec ((a (lambda (x) (car x)))
			 (b (lambda (y) (car y)))
			 (c (lambda (z) (b z))))
		  (c l)))
  (check "sibling's reference rewritten"
	 (and (= merges 1)
	      (equal (second (find (s "c") (second out) :key #'car))
		     (core '(lambda (z) (a z)))))))

;;; a letrec in an operator lambda, ((lambda ...) ...), is reached
(check "letrec inside an operator lambda merged"
       (= 1 (nth-value 1 (commonize '((lambda (k)
					(letrec ((a (lambda (x) (car x)))
						 (b (lambda (y) (car y))))
					  (list (a k) (b k))))
				      l)))))

;;; a procedure that assigns, or a variable assigned: left alone
(check "an assigning procedure not merged"
       (= 0 (nth-value 1 (commonize '(letrec ((a (lambda (x) (set! k x)))
					      (b (lambda (y) (set! k y))))
				       (list (a 1) (b 2)))))))

;;; a name bound twice: the form is left as it is
(let ((form '(letrec ((a (lambda (x) (car x)))
		      (b (lambda (x) (car x))))
	      (list (a l) (b l)))))
  (check "a name bound twice: unchanged"
	 (multiple-value-bind (out merges) (commonize form)
	   (and (= merges 0) (equal out (core form))))))

;;; end to end: a program with duplicate procedures runs as before
(check "a program's duplicates run the same"
       (equal (r7rs:eval "(import (scheme base))
			  (letrec ((f (lambda (l) (if (pair? l) (+ (car l) (f (cdr l))) 0)))
				   (g (lambda (l) (if (pair? l) (+ (car l) (f (cdr l))) 0))))
			    (list (f '(1 2 3)) (g '(4 5 6))))")
	      '(6 15)))

;;; call-with-values (CP-CALL-WITH-VALUES): the consumer moved to where
;;; the producer returns its values
(defun sink (producer consumer)
  (let ((qsx::*vi* (make-hash-table :test 'eq)))
    (qsx::analyze (core (list producer consumer)))
    (qsx::cp-call-with-values (core producer) (core consumer))))
(check "no values after an effect: a sequence"
       (equal (sink '(lambda () (begin (f) (values))) '(lambda () (loop i)))
	      (core '(begin (f) (loop i)))))
(check "values past a let"
       (equal (sink '(lambda () ((lambda (x) (values x 2)) (f))) '(lambda (a b) (g b a)))
	      (core '((lambda (x) ((lambda (a b) (g b a)) x 2)) (f)))))
(check "no values from both branches of an if"
       (equal (sink '(lambda () (if t (begin (f) (values)) (values))) '(lambda () (loop i)))
	      (core '(if t (begin (f) (loop i)) (loop i)))))
(check "a consumer that binds isn't copied into two branches"
       (null (sink '(lambda () (if t (values) (values))) '(lambda () (lambda (x) x)))))
(check "a wrong number of values is left to raise its error"
       (null (sink '(lambda () (begin (f) (values 1))) '(lambda () (loop i)))))
(check "an unknown number of values is left alone"
       (null (sink '(lambda () (begin (f) (g))) '(lambda () (loop i)))))
(check "a loop that ends in no values: a sequence, as for*'s inner loop is"
       (equal (sink '(lambda () (letrec ((inner (lambda (j) (if (f j) (begin (g j) (inner (h j))) (values))))) (inner 0)))
		    '(lambda () (loop i)))
	      (core '(letrec ((inner (lambda (j) (if (f j) (begin (g j) (inner (h j))) (values))))) (begin (inner 0) (loop i))))))
(check "a loop that ends in one value"
       (equal (sink '(lambda () (letrec ((inner (lambda (j) (if (f j) (inner (h j)) j)))) (inner 0))) '(lambda (x) (loop x)))
	      (core '(letrec ((inner (lambda (j) (if (f j) (inner (h j)) j)))) ((lambda (x) (loop x)) (inner 0))))))
(check "a loop that ends in two ways, a call or an endless one is left alone"
       (loop for body in '((if (f j) (values) (values 1 2)) (if (f j) (g j) (values)) (inner j) (begin (values) (g j)))
	     always (null (sink `(lambda () (letrec ((inner (lambda (j) ,body))) (inner 0))) '(lambda () (loop i))))))
(check "a loop assigned to is left alone"
       (null (sink '(lambda () (letrec ((inner (lambda (j) (values)))) (begin (set! inner g) (inner 0)))) '(lambda () (loop i)))))

(qs:disable-float-traps)			; as a program runs: NaN's comparisons

;;; the inline flonum, fixnum and bitwise operations (*INLINE-PRIMITIVES*):
;;; the value the procedure gives (called through a variable it isn't
;;; inlined), for every pair of these arguments, and its error
(let ((program
	"(import (scheme base) (rnrs arithmetic flonums (6)) (rnrs arithmetic fixnums (6))
		 (rnrs arithmetic bitwise (6)))
	 (define-syntax result
	   (syntax-rules () ((_ e) (guard (x (#t 'error)) e))))
	 (define (same? a b)
	   (or (eqv? a b) (and (real? a) (real? b) (not (= a a)) (not (= b b)))))
	 (define wrong '())
	 (define procedure (vector #f))
	 (define-syntax two
	   (syntax-rules ()
	     ((_ values op ...)
	      (for-each
	       (lambda (a)
		 (for-each
		  (lambda (b)
		    (begin
		      (vector-set! procedure 0 op)
		      (unless (same? (result (op a b)) (result ((vector-ref procedure 0) a b)))
			(set! wrong (cons (list 'op a b) wrong))))
		    ...)
		  values))
	       values))))
	 (define-syntax one
	   (syntax-rules ()
	     ((_ values op ...)
	      (for-each
	       (lambda (a)
		 (begin
		   (vector-set! procedure 0 op)
		   (unless (same? (result (op a)) (result ((vector-ref procedure 0) a)))
		     (set! wrong (cons (list 'op a) wrong))))
		 ...)
	       values))))
	 (define flonums (list 0.0 -0.0 1.5 -2.25 1e308 -1e308 5e-324 +inf.0 -inf.0 +nan.0 3 'x))
	 (define integers (list 0 1 -1 5 -7 30 31 32 60 61 62 1000007 ; (a shift by it too: 125 KB)
				(greatest-fixnum) (least-fixnum) (+ 1 (greatest-fixnum)) 2.0 'x))
	 (two flonums fl+ fl- fl* fl/ fl=? fl<? fl>? fl<=? fl>=? flmin flmax)
	 (one flonums fl- flabs flsqrt flonum? fixnum->flonum)
	 (two integers fx+ fx- fx* fx=? fx<? fx>? fx<=? fx>=? fxand fxior fxxor
	      fxarithmetic-shift-left fxarithmetic-shift-right
	      bitwise-and bitwise-ior bitwise-xor bitwise-arithmetic-shift bitwise-bit-set?)
	 (one integers fxnot bitwise-not fixnum->flonum)
	 (list wrong (fl+ 1.0 2.0 3.0) (fl- 1.0 2.0 3.0) (fl* 2.0 3.0 4.0) (fl/ 1.0 2.0 4.0)
	       (result (fl+ 1.0 2.0 3)) (eqv? (fl- 0.0) -0.0))"))
  (let ((got (r7rs:eval program)))
    (check "a program of many GUARDs is compiled, not interpreted" (null qsx::*compile-error*))
    (check (format nil "inline arithmetic agrees with the procedures: ~S" got)
	   (equal (rest got) (rest (r7rs:eval "(list '() 6.0 -4.0 24.0 0.125 'error #t)"))))
    (check (format nil "... for every pair of arguments: ~S" (first got)) (null (first got)))))


;;; quotient, remainder, modulo and the comparisons, inline for fixnums
;;; and flonums: as the procedures and as exact arithmetic have them
(let ((got (r7rs:eval
	    "(import (scheme base) (scheme inexact) (rnrs arithmetic fixnums (6)))
	     (define-syntax result
	       (syntax-rules () ((_ e) (guard (x (#t 'error)) e))))
	     (define wrong '())
	     (define (note! . l) (set! wrong (cons l wrong)))
	     (define procedure (vector #f))
	     (define integers (list 0 1 -1 2 7 -7 10 (greatest-fixnum) (least-fixnum) (+ 1 (greatest-fixnum)) (- (expt 10 30)) 2.0 -7.0 1.5 'x))
	     (define-syntax same
	       (syntax-rules ()
		 ((_ values op ...)
		  (for-each
		   (lambda (a)
		     (for-each
		      (lambda (b)
			(begin
			  (vector-set! procedure 0 op)
			  (unless (eqv? (result (op a b)) (result ((vector-ref procedure 0) a b)))
			    (note! 'op a b)))
			...)
		      values))
		   values))))
	     (same integers quotient remainder modulo)
	     (for-each
	      (lambda (a)
		(for-each
		 (lambda (b)
		   (when (and (exact-integer? a) (exact-integer? b) (not (zero? b)))
		     (unless (and (= a (+ (* b (quotient a b)) (remainder a b)))
				  (< (abs (remainder a b)) (abs b)) (< (abs (modulo a b)) (abs b))
				  (or (zero? (remainder a b)) (eqv? (negative? (remainder a b)) (negative? a)))
				  (or (zero? (modulo a b)) (eqv? (negative? (modulo a b)) (negative? b)))
				  (zero? (remainder (- a (modulo a b)) b)))
		       (note! 'division a b))))
		 integers))
	      integers)
	     (define reals (list 0 -1 5 1/2 (expt 2 53) (+ 1 (expt 2 53)) (greatest-fixnum) (least-fixnum) (expt 2 70)
				 0.0 -0.0 -1.0 5.5 9007199254740992.0 1e300 +inf.0 -inf.0 +nan.0 'x))
	     (same reals = < > <= >=)
	     (for-each
	      (lambda (a)
		(for-each
		 (lambda (b)
		   (when (and (real? a) (real? b) (not (nan? a)) (not (nan? b)) (not (infinite? a)) (not (infinite? b)))
		     (let ((d (- (exact a) (exact b))))
		       (unless (and (eqv? (= a b) (zero? d)) (eqv? (< a b) (negative? d)) (eqv? (> a b) (positive? d))
				    (eqv? (<= a b) (not (positive? d))) (eqv? (>= a b) (not (negative? d))))
			 (note! 'order a b)))))
		 reals))
	      reals)
	     (list wrong (result (quotient 1 0)) (result (modulo 1 0)) (quotient (least-fixnum) -1)
		   (map (lambda (f) (list (f 1) (f 1 2 3) (f 3 2.0 1) (f 1 1.0 1) (f 1 +nan.0))) (list = < > <= >=)))")))
  (check (format nil "integer division and comparisons agree with the procedures: ~S" (first got)) (null (first got)))
  (check (format nil "... and their errors, limits and other numbers of arguments: ~S" (rest got))
	 (equal (rest got)
		(rest (r7rs:eval "(list 0 'error 'error 4611686018427387904
					(list (list #t #f #f #t #f) (list #t #t #f #f #f) (list #t #f #t #f #f)
					      (list #t #t #f #t #f) (list #t #f #t #t #f)))")))))

;;; the clock: SBCL's own moves every 4 ms on Linux
(check "current-jiffy tells a tenth of a millisecond"
       (eq qs:true
	   (r7rs:eval "(import (scheme base) (scheme time))
		       (let ((start (current-jiffy)))
			 (let loop ()
			   (let ((now (current-jiffy)))
			     (if (= now start) (loop) (< (- now start) (quotient (jiffies-per-second) 10000))))))")))

(format t "~&Optimizer: ~D of ~D tests passed.~%" *passed* (+ *passed* *failed*))
(uiop:quit (if (zerop *failed*) 0 1))
