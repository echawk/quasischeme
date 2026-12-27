; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-
;;;; Tests of the optimizer's passes (src/cp0.lisp and after): cpcommonize
;;;; (src/cpcommonize.lisp), which merges a letrec's procedures that differ
;;;; only in their variables' names, cpmodcons (src/cpmodcons.lisp),
;;;; which makes loops of recursion that builds a list, cpspecialize (src/cpspecialize.lisp),
;;;; which copies a procedure for the procedures passed to it, and others.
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
		 (rnrs arithmetic bitwise (6)) (scheme inexact))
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
	 (one flonums fl- flabs flsqrt flonum? fixnum->flonum sqrt)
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
		(rest (r7rs:eval (format nil "(list 0 'error 'error ~D
					(list (list #t #f #f #t #f) (list #t #t #f #f #f) (list #t #f #t #f #f)
					      (list #t #t #f #t #f) (list #t #f #t #t #f)))"
						 (1+ most-positive-fixnum)))))))

;;; Loops and recursion that step an integer (cptypes's fixnum versions),
;;; from numbers nothing's known of: across the ends of the fixnums, and
;;; from numbers that aren't fixnums.  Each is run with the versions and
;;; without them; the values are Chez's.
(let ((program "(let ()
	(define most (greatest-fixnum))
	(define least (least-fixnum))
	(define (args . l) (apply values l))
	(define (result thunk)
	  (call-with-current-continuation
	   (lambda (k) (with-exception-handler (lambda (e) (k 'error)) thunk))))
	(define (up i k) (do ((i i (+ i 1)) (n 0 (+ n 1))) ((= n k) i)))
	(define (down i k) (do ((i i (- i 1)) (n 0 (+ n 1))) ((= n k) i)))
	(define (up-3 i k) (do ((i i (+ 3 i)) (n k (- n 1))) ((<= n 0) i)))
	(define (sum i s) (if (< i 0) s (sum (- i 1) (+ s i))))
	(define (sum-to i n s) (if (>= i n) (list i s) (sum-to (+ i 2) n (+ s i))))
	(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
	(define (fact n) (if (zero? n) 1 (* n (fact (- n 1)))))
	(define (ack m n)
	  (cond ((= m 0) (+ n 1)) ((= n 0) (ack (- m 1) 1)) (else (ack (- m 1) (ack m (- n 1))))))
	(define (above i) (if (> i -7) (above (- i 5)) i))
	(define (digits n)
	  (let loop ((n n) (ds '()))
	    (if (= n 0) ds (loop (quotient n 10) (cons (remainder n 10) ds)))))
	(define (nested n)
	  (let outer ((i n) (s 0))
	    (if (negative? i)
		s
		(outer (- i 1) (let inner ((j i) (s s)) (if (not (positive? j)) s (inner (- j 1) (+ s i j))))))))
	(define (hits v x)
	  (let loop ((i (- (vector-length v) 1)) (n 0))
	    (if (< i 0) n (loop (- i 1) (if (eqv? (vector-ref v i) x) (+ n 1) n)))))
	(list (up (args (- most 3)) (args 6)) (up (args most) 0) (up (args (+ most 1)) 2)
	      (up (args (- least 3)) (args 6)) (down (args (+ least 3)) (args 6)) (down (args (+ most 3)) (args 6))
	      (up (args 1/2) (args 3)) (up (args 0.5) (args 3))
	      (up-3 (args (- most 4)) (args 3)) (up-3 (args (- most 7)) (args 2.5))
	      (sum (args 10) 0) (sum (args 10.5) 0) (sum (args 5) (args most))
	      (sum-to (args (- most 5)) (args (+ most 2)) 0) (sum-to (args 0) (args 9.5) (args 0.0))
	      (fib (args 15)) (fib (args 7.0)) (fib (args -3)) (fib (args 5/2)) (result (lambda () (fib (args 'a))))
	      (fact (args 25)) (fact (args 5.0)) (ack (args 2) (args 3)) (above (args 100))
	      (digits (args least)) (digits (args (+ most 1))) (nested (args 6)) (nested (args 3.0))
	      (hits (args (vector 1 2 1)) (args 1))
	      (result (lambda () (up (args 'a) 1))) (result (lambda () (fact (args \"no\"))))))")
      ;; the fixnums are the host's: 62 bits in SBCL, 61 in CCL and ECL
      (expected
	(let* ((most most-positive-fixnum)
	       (least most-negative-fixnum)
	       (digits (map 'list #'digit-char-p (princ-to-string (1+ most)))))
	  (format nil "(~D ~D ~D ~D ~D ~D 7/2 3.5 ~D ~D 55 60.5 ~D (~D ~D) (10 20.0) 610 13.0 -3 2 error 15511210043330985984000000 120.0 9 -10 (~{~D~^ ~}) (~{~D~^ ~}) 147 24.0 2 error error)"
		  (+ most 3) most (+ most 3) (+ least 3) (- least 3) (- most 3)
		  (+ most 5) (+ most 2) (+ most 15) (+ most 3) (- (* 4 most) 8)
		  (mapcar #'- digits) digits))))
  (r7rs:eval "(import (rnrs))")
  (dolist (versions '(t nil))
    (setf qsx::*fixnum-versions* versions)
    (clrhash qsx::*typed-versions*)
    (let ((got (r7rs:eval (format nil "(call-with-string-output-port (lambda (port) (write ~A port)))" program))))
      (check (format nil "loops that step an integer, ~:[without~;with~] fixnum versions: ~A" versions got)
	     (equal got expected))
      (when versions
	(check "fixnum versions are made" (plusp (hash-table-count qsx::*typed-versions*))))))
  (setf qsx::*fixnum-versions* :unset))

;;; ------------------------------------------------------------------
;;; cpmodcons: recursion that builds a list, made a loop

(defun modcons (name loops program expected)
  "Check PROGRAM's value, with the pass and without, and that with it
LOOPS procedures are made loops."
  (let ((text (format nil "(let ((value (let () ~A))) (call-with-string-output-port (lambda (port) (write value port))))"
		      program)))
    (dolist (on '(t nil))
      (setf qsx::*modcons* on qsx::*modcons-loops* 0)
      (let ((got (handler-case (r7rs:eval text) (error (e) (princ-to-string e)))))
	(check (format nil "modulo cons ~A, ~:[without~;with~] the pass: ~A" name on got) (equal got expected))
	(check (format nil "modulo cons ~A: ~D loops" name qsx::*modcons-loops*)
	       (= qsx::*modcons-loops* (if on loops 0)))))
    (setf qsx::*modcons* :unset)))

(r7rs:eval "(import (rnrs))")

(modcons "append" 1
	 "(define (app a b) (if (null? a) b (cons (car a) (app (cdr a) b))))
	  (list (app '() '()) (app '() 5) (app '(1) '(2)) (app '(1 2 3) 4) (length (app (vector->list (make-vector 10000 0)) '())))"
	 "(() 5 (1 2) (1 2 3 . 4) 10000)") ; deeper overflows CCL's stack without the pass
(modcons "filtering, through let, and, begin and several pairs at once" 1
	 "(define seen '())
	  (define (f l)
	    (cond ((null? l) '())
		  ((not (pair? l)) (list 'end l))
		  ((> (car l) 3) (let* ((x (cdr l)) (y (car l))) (cons y (cons* 'a 'b (cons (- y) (f x))))))
		  ((= (car l) 1) (cons 1 2))
		  ((= (car l) 2) (begin (set! seen (cons 'two seen)) (f (cdr l))))
		  (else (cons (begin (set! seen (cons (car l) seen)) 'n) (begin (set! seen (cons 'then seen)) (f (cdr l)))))))
	  (list (map f '(() (1) (2 2) (2 4 3 5 . 6) (3 0 4 1 9))) (reverse seen))"
	 "((() (1 . 2) () (4 a b -4 n 5 a b -5 end 6) (n n 4 a b -4 1 . 2)) (two two two 3 then 3 then 0 then))")
(modcons "calling itself elsewhere too" 2
	 "(define (copy x) (if (pair? x) (cons (copy (car x)) (copy (cdr x))) x))
	  (define (flat x) (cond ((null? x) '()) ((pair? (car x)) (append (flat (car x)) (flat (cdr x)))) (else (cons (car x) (flat (cdr x))))))
	  (define t '((1 (2 . 3)) (4) 5 . 6))
	  (list (copy t) (equal? (copy t) t) (eq? (copy t) t) (flat '((1 (2)) 3 ((4) 5))))"
	 "(((1 (2 . 3)) (4) 5 . 6) #t #f (1 2 3 4 5))")
(modcons "with a named let, inlined twice" 2
	 "(define (iota* n) (let loop ((i 0)) (if (= i n) '() (cons i (loop (+ i 1))))))
	  (list (iota* 0) (iota* 5))"
	 "(() (0 1 2 3 4))")
(modcons "not with other arguments, not assigned" 0
	 "(define (f l . r) (if (null? l) r (cons (car l) (f (cdr l) (car l)))))
	  (define (g l) (if (null? l) '() (cons (car l) (g (cdr l)))))
	  (define h g)
	  (set! g (lambda (l) 'new))
	  (list (f '(1 2)) (h '(1 2)))"
	 "((1 2 2) (1 . new))")
;; an unknown procedure can capture a continuation, which called again
;; returns another list; so can the recursion itself
(modcons "not where a continuation can be captured" 0
	 "(define k #f) (define n 0) (define lists '())
	  (define (m f l) (if (null? l) '() (cons (f (car l)) (m f (cdr l)))))
	  (define (get x) (if (= x 3) (call/cc (lambda (c) (set! k c) x)) x))
	  (define (go l) (if (null? l) '() (cons (car l) (go (begin (get (car l)) (cdr l))))))
	  (let ((l (m (if (vector-ref (vector #t) 0) get car) '(1 2 3 4))))
	    (set! lists (cons l lists))
	    (set! n (+ n 1))
	    (if (< n 3) (k (* n 10)) (list lists (go '(3 4)))))"
	 "(((1 2 20 4) (1 2 10 4) (1 2 3 4)) (3 4))")
(let ((loops 0))
  (setf qsx::*modcons* t qsx::*modcons-loops* 0)
  (check "modulo cons: a procedure keeps its arity"
	 (search "argument" (string-downcase
			     (handler-case (princ-to-string
					    (r7rs:eval "(let () (define (app a b) (if (null? a) b (cons (car a) (app (cdr a) b)))) (define v (vector app)) ((vector-ref v 0) '(1)))"))
			       (error (e) (princ-to-string e))))))
  (setq loops qsx::*modcons-loops*)
  (check "modulo cons: one that is passed about" (= loops 1))
  (setf qsx::*modcons* :unset))

;;; ------------------------------------------------------------------
;;; cpunpack: loops over vectors of flonums, on unboxed copies

(defun unpacked (name nests runs program expected)
  "Check PROGRAM's value, with the pass and without, and that with it NESTS
nests have an unpacked version, and RUNS times one ran."
  (let ((text (format nil "(let ((value (let () ~A))) (call-with-string-output-port (lambda (port) (write value port))))"
		      program)))
    (dolist (on '(t nil))
      (setf qsx::*unpack* on qsx::*unpacked-nests* 0 qsx::*unpackings* 0)
      (let ((got (handler-case (r7rs:eval text) (error (e) (princ-to-string e)))))
	;; CCL writes a flonum's exponent with an E
	(check (format nil "unpacked vectors ~A, ~:[without~;with~] the pass: ~A" name on got) (string-equal got expected))
	(check (format nil "unpacked vectors ~A: ~D nests, ~D runs" name qsx::*unpacked-nests* qsx::*unpackings*)
	       (and (= qsx::*unpacked-nests* (if on nests 0)) (= qsx::*unpackings* (if on runs 0))))))
    (setf qsx::*unpack* :unset)))

(defparameter *sweeps*
  ;; K sweeps over V, each element half of it and the one before
  "(define (sweeps v k)
     (let ((n (vector-length v)))
       (let outer ((j 0))
	 (if (< j k)
	     (begin
	       (let inner ((i 1))
		 (if (< i n)
		     (begin (vector-set! v i (* 0.5 (+ (vector-ref v i) (vector-ref v (- i 1)))))
			    (inner (+ i 1)))))
	       (outer (+ j 1)))))))
   (define (ramp n x) (let ((v (make-vector n x))) (let loop ((i 0)) (if (= i n) v (begin (vector-set! v i (+ x i)) (loop (+ i 1)))))))
   (define (ends v) (let ((n (vector-length v))) (list n (vector-ref v 0) (vector-ref v 1) (vector-ref v (- n 1)))))
   (define (handled thunk f) (call/cc (lambda (k) (with-exception-handler (lambda (e) (k (f))) thunk))))")

(unpacked "swept" 1 3
	  (concatenate 'string *sweeps*
		       "(define a (ramp 100 0.5)) (define b (ramp 100 0.5)) (define c (ramp 10 1.5))
			(sweeps a 1) (sweeps b 40) (sweeps c 40)
			(list (ends a) (ends b) (ends c))")
	  "((100 0.5 1.0 98.5) (100 0.5 0.5000000000009095 59.50000037054405) (10 1.5 1.5000000000009095 1.5000023928833137))")
;; the empty one too, with nothing to copy
(unpacked "that hold more than flonums, or special ones" 1 2
	  (concatenate 'string *sweeps*
		       "(define a (ramp 100 1)) (define b (ramp 100 0.0)) (define c (vector))
			(vector-set! b 3 +inf.0) (vector-set! b 0 -0.0) (vector-set! b 97 (- +inf.0 +inf.0))
			(sweeps a 10) (sweeps b 10) (sweeps c 1000)
			(list (vector-ref a 0) (vector-ref a 99) (vector-ref b 0) (vector-ref b 3) (vector-ref b 60) (nan? (vector-ref b 98)))")
	  "(1 90.0 -0.0 +inf.0 +inf.0 #t)")
;; an element that's out of range, and another error: the handler sees the
;; vector as far as it was written
(let ((program "(define (f v k bad zero)
		  (let outer ((j 0))
		    (if (< j k)
			(let inner ((i 0))
			  (if (< i (vector-length v))
			      (begin (vector-set! v i (+ 1.0 (vector-ref v i)))
				     (if (and (= j 7) (= i 33)) (begin (vector-set! v bad 5.0) (quotient i zero)))
				     (inner (+ i 1)))
			      (outer (+ j 1)))))))
		(define (try bad zero)
		  (define v (ramp 80 0.0))
		  (list (handled (lambda () (f v 10 bad zero) 'done) (lambda () (ends v)))
			(vector-ref v 33) (vector-ref v 34)))
		(list (try 80 1) (try -1 1) (try 'a 1) (try 2 0) (try 2 1))"))
  (unpacked "with an error" 1 5 (concatenate 'string *sweeps* program)
	    "(((80 8.0 9.0 86.0) 41.0 41.0) ((80 8.0 9.0 86.0) 41.0 41.0) ((80 8.0 9.0 86.0) 41.0 41.0) ((80 8.0 9.0 86.0) 41.0 41.0) (done 43.0 44.0))"))
(unpacked "one of them twice, and a number of any kind" 1 5
	  (concatenate 'string *sweeps*
		       "(define (add u w a k)
			  (do ((j 0 (+ j 1))) ((= j k))
			    (do ((i 0 (+ i 1))) ((= i (vector-length u)))
			      (vector-set! w i (+ (* a (vector-ref u i)) (vector-ref w (- (vector-length w) i 1)))))))
			(define a (ramp 70 1.0)) (define b (ramp 70 2.0)) (define c (ramp 70 3.0)) (define d (ramp 70 4.0))
			(add a a 0.25 6) (add b c 0.25 6) (add c d 1/4 6) (add d d 0 6) (add d b 0.0 6)
			(list (ends a) (ends b) (ends c) (ends d))")
	  "((70 475.132080078125 469.76611328125 573.53515625) (70 71.0 70.0 71.0) (70 163.75 163.0 181.5) (70 590.875 587.25 590.875))")
;; what isn't known to be a flonum is tested, at a turn of the outer loop
(unpacked "with a number that may be anything" 1 3
	  (concatenate 'string *sweeps*
		       "(define any (vector 0.25 1/4 1.0+2.0i 0.5))
			(define (add u a s k)
			  (let outer ((j 0) (s s))
			    (if (= j k)
				s
				(begin
				  (do ((i 0 (+ i 1))) ((= i (vector-length u)))
				    (vector-set! u i (* s (+ (* a (vector-ref u i)) (vector-ref u (- (vector-length u) i 1))))))
				  (outer (+ j 1) (* s a))))))
			(define (try a s) (let* ((v (ramp 70 1.0)) (s (add v (vector-ref any a) (vector-ref any s) 6))) (cons s (list (vector-ref v 0) (vector-ref v 1)))))
			(list (try 0 0) (try 1 0) (try 0 3) (try 0 1) (try 2 0))")
	  "((6.103515625e-5 2.3989052472090207e-13 2.36961626349678e-13) (6.103515625e-5 2.3989052472090207e-13 2.36961626349678e-13) (1.220703125e-4 2.8412614112589135e-11 2.8079632477702454e-11) (6.103515625e-5 2.3989052472090207e-13 2.36961626349678e-13) (29.25+11.0i 448946.3778283596+1583383.0526714325i 430641.9952008724+1573383.3737607002i))")
(unpacked "nowhere another procedure, or vector, may see them" 0 0
	  (concatenate 'string *sweeps*
		       "(define (f v g k)
			  (do ((j 0 (+ j 1))) ((= j k))
			    (do ((i 0 (+ i 1))) ((= i (vector-length v)))
			      (vector-set! v i (* 0.5 (g i))))))
			(define (h m k)
			  (do ((j 0 (+ j 1))) ((= j k))
			    (do ((i 0 (+ i 1))) ((= i (vector-length m)))
			      (vector-set! (vector-ref m i) 0 (* 0.5 (vector-ref (vector-ref m i) 0))))))
			(define a (ramp 70 1.0)) (define b (ramp 70 1.0)) (define m (vector a b a))
			(f a (vector-ref (vector (lambda (i) (vector-ref a (- 69 i)))) (if (vector? a) 0 1)) 9) (h m 50)
			(list (ends a) (ends b))")
	  "((70 4.2129717533470784e-34 5.2642822265625e-4 2.6702880859375e-4) (70 8.881784197001252e-16 2.0 70.0))")

;;; cpspecialize: copies of a procedure for the procedures passed to it

(defparameter *big*
  ;; too big for cp0 to inline
  "(define (big x) (if (< x 0) (vector x x) (if (= x 5) (list x) (let loop ((i 0) (a x)) (if (= i 3) (+ a i) (loop (+ i 1) (* a 2)))))))")

(defun specialized (name copies program expected)
  "Check PROGRAM's value, with the pass and without, and that with it
COPIES are made (T: some)."
  (let ((text (format nil "(let ((value (let () ~A ~A))) (call-with-string-output-port (lambda (port) (write value port))))"
		      *big* program)))
    (dolist (on '(t nil))
      (setf qsx::*specialize* on qsx::*specializations* 0)
      (let ((got (handler-case (r7rs:eval text) (error (e) (princ-to-string e)))))
	(check (format nil "specialized ~A, ~:[without~;with~] the pass: ~A" name on got) (equal got expected))
	(check (format nil "specialized ~A: ~D copies" name qsx::*specializations*)
	       (if (and on (eq copies t))
		   (plusp qsx::*specializations*)
		   (= qsx::*specializations* (if on copies 0))))))
    (setf qsx::*specialize* :unset)))

(r7rs:eval "(import (rnrs))")

;; the copy calls itself, not the procedure it's a copy of
(let ((qsx::*vi* (make-hash-table :test 'eq))
      (qsx::*imported-procedures* (make-hash-table :test 'eq))
      (form (core '(letrec ((walk (lambda (f l) (if (null? l) l (begin (f (car l)) (walk f (cdr l)))))))
		    (walk (lambda (x) (list x y)) z)))))
  (qsx::analyze form)
  (multiple-value-bind (out changed) (qsx::cpspecialize form)
    (labels ((mentions (e) (cond ((atom e) (if (eq e (s "walk")) 1 0))
				 (t (+ (mentions (car e)) (mentions (cdr e)))))))
      (check (format nil "a copy calls itself: ~S" out)
	     ;; bound, and calling itself
	     (and changed (= (mentions out) 2))))))

;; a copy for each procedure, shared by the calls that pass the same one
(specialized "for known procedures" 3
	     "(define (walk f a l) (if (null? l) a (walk f (f (car l) a) (cdr l))))
	      (define (add x a) (+ (big x) a))
	      (define (g l) (walk add 0 l))
	      (define (h l) (list (walk add 1 l) (walk + 0 l) (walk cons '() l)))
	      (list (g '(1 2 3)) (h '(2 3)))"
	     "(57 (47 5 (3 2)))")
(specialized "for lambda expressions with variables of their own" t
	     "(define (mapp f l) (if (null? l) '() (cons (f (car l)) (mapp f (cdr l)))))
	      (define (g k l) (mapp (lambda (x) (vector k (big x) (mapp (lambda (y) (+ x y k)) l))) l))
	      (list (g 1 '(1 2)) (g 2 '(7 8)))"
	     "((#(1 11 (3 4)) #(1 19 (4 5))) (#(2 59 (16 17)) #(2 67 (17 18))))")
(specialized "when it's passed on to another procedure, or to map" t
	     "(define (even2 p x) (if (= x 0) (p x) (odd2 p (- x 1))))
	      (define (odd2 p x) (if (= x 0) (p (- 1)) (even2 p (- x 1))))
	      (define (mm f ls) (if (null? ls) '() (cons (map f (car ls)) (mm f (cdr ls)))))
	      (list (even2 big 10) (odd2 big 10) (even2 (lambda (x) (big (+ x 5))) 4) (mm big '((1 2) (3))))"
	     "(3 #(-1 -1) (5) ((11 19) (27)))")
;; a copied procedure with procedures of every shape in it (SRFI 140)
(specialized "with rest arguments inside" t
	     "(define (go f n acc)
		(let ((k (lambda (a . r) (cons (f a) r))) (c (case-lambda ((x) (f x)) ((x . r) (cons x r)))))
		  (if (= n 0) acc (go f (- n 1) (cons (list (k n 1 2) (c n) (c n 3) (map (lambda (g) (g n 4)) (list k c))) acc)))))
	      (define (rest f . l) (if (null? l) '() (cons (f (car l)) (apply rest f (cdr l)))))
	      (list (go big 1 '()) (go (lambda x (cons 'l x)) 1 '()) (rest big 1 2))"
	     "((((11 1 2) 11 (1 3) ((11 4) (1 4)))) ((((l 1) 1 2) (l 1) (1 3) (((l 1) 4) (1 4)))) (11 19))")
;; a procedure is itself wherever it goes
(specialized "keeping the procedure's identity" 1
	     "(define (go f l acc) (if (null? l) acc (go f (cdr l) (cons (cons (f (car l)) f) acc))))
	      (define (sq x) (list (big x) x))
	      (let ((r (go sq '(1 2 3) '())))
		(list (eq? (cdar r) (cdadr r)) (eq? sq (cdar r)) (map car r)))"
	     "(#t #t ((27 3) (19 2) (11 1)))")
;; continuation-passing style: a new procedure for each call
(specialized "but not where the procedure changes" 0
	     "(define (len l k) (if (null? l) (k 0) (len (cdr l) (lambda (n) (k (+ n 1))))))
	      (list (len '(1 2 3) (lambda (n) (big n))) (len '(1 2 3) big))"
	     "(27 27)")
(specialized "but not on an assigned parameter" 0
	     "(define (go f n) (if (= n 0) (f n) (begin (if (= n 2) (set! f (lambda (x) 'other))) (go f (- n 1)))))
	      (go big 4)"
	     "other")
;; procedures passed to each other: the copying ends
(specialized "for procedures that pass themselves" t
	     "(define (a f n) (if (= n 0) 1 (+ (f a (- n 1)) 1)))
	      (define (b g n) (if (= n 0) 2 (+ (g b (- n 1)) 2)))
	      (define (y f n) (if (= n 0) 'done (y y2 (- n 1))))
	      (define (y2 f n) (y f n))
	      (list (a b 5) (b a 6) (y y2 5))"
	     "(9 11 done)")
(specialized "with a continuation taken in the argument" 1
	     "(define (go f n acc) (if (= n 0) (reverse acc) (go f (- n 1) (cons (f n) acc))))
	      (define k #f) (define count 0)
	      (let ((r (go (lambda (n) (call/cc (lambda (c) (if (= n 2) (set! k c)) (list n count)))) 4 '())))
		(set! count (+ count 1))
		(if (< count 3) (k (list 'again count)) r))"
	     "((4 0) (3 0) (again 2) (1 2))")
;; an argument that makes a procedure, inlined: each its own variables,
;; and everything in the order it was
(specialized "for a procedure an argument makes" t
	     "(define (mk) (let ((n 0)) (lambda () (set! n (+ n 1)) (if (> n 100) (big n) n))))
	      (define (rep f k) (if (= k 0) (f) (begin (f) (rep f (- k 1)))))
	      (define c (mk)) (define d (mk))
	      (define (add a) (lambda (b) (lambda (c) (+ (big a) b c))))
	      (define (mp f l) (if (null? l) '() (cons (f (car l)) (mp f (cdr l)))))
	      (let* ((a (rep c 5)) (b (rep d 3)) (e (rep c 1)) (f (rep (mk) 9)) (g (c)) (h (d)))
		(list a b e f g h (mp ((add 1) 2) '(1 2)) (mp ((add 3) 4) '(5 6))))"
	     "(6 4 8 10 9 5 (14 15) (36 37))")
(specialized "with the arguments in order" t
	     "(define out '())
	      (define (note x) (set! out (cons x out)) x)
	      (define (mk a) (let ((v (make-vector 3 (note a)))) (vector-set! v 1 (big a)) (lambda (i) (vector-ref v i))))
	      (define (go p f q g n acc) (if (= n 3) (list p q acc) (go p f q g (+ n 1) (cons (g n) (cons (f n) acc)))))
	      (define (r x) (go (note 7) (mk 1) (note 8) (mk 2) (note 0) (note x)))
	      (let* ((a (r 11)) (b (r 12))) (list a b))"
	     "((7 8 (2 1 19 11 2 1 . 11)) (7 8 (2 1 19 11 2 1 . 12)))")

;;; flonum expressions (src/cptypes.lisp), and procedures known to return
;;; flonums
(defun flonum-expressions (name made program expected)
  "Check PROGRAM's value, with the pass and without, and that with it MADE
expressions are made twice (T: some)."
  (let ((text (format nil "(let ((value (let () ~A))) (call-with-string-output-port (lambda (port) (write value port))))"
		      program)))
    (dolist (on '(t nil))
      (setf qsx::*flonum-expressions* on qsx::*flonum-expression-count* 0)
      (let ((got (handler-case (r7rs:eval text) (error () "an error"))))
	(check (format nil "flonum expressions, ~A, ~:[without~;with~] the pass: ~A" name on got) (equal got expected))
	(check (format nil "flonum expressions, ~A: ~D made" name qsx::*flonum-expression-count*)
	       (cond ((not on) (zerop qsx::*flonum-expression-count*))
		     ((eq made t) (plusp qsx::*flonum-expression-count*))
		     (t (= made qsx::*flonum-expression-count*))))))
    (setf qsx::*flonum-expressions* :unset)))

(defparameter *rotate*
  "(define (rotate! v j k wr wi)
     (let* ((a (- (* wr (vector-ref v j)) (* wi (vector-ref v k))))
	    (b (+ (* wr (vector-ref v k)) (* wi (vector-ref v j)) (* 0.0 1))))
       (vector-set! v j (- (vector-ref v j) a))
       (vector-set! v k (+ (vector-ref v k) b))
       v))")
(flonum-expressions "on flonums" t (format nil "~A (rotate! (vector 1.5 2.5) 0 1 0.5 -2.0)" *rotate*) "#(-4.25 0.75)")
(flonum-expressions "on integers" t (format nil "~A (rotate! (vector 1 2) 0 1 3 4)" *rotate*) "#(6 12.0)")
(flonum-expressions "on ratios and complex numbers" t
		    (format nil "~A (list (rotate! (vector 1/2 2.5) 0 1 3/2 4) (rotate! (vector 1.0 2+i) 0 1 1.0 2.0))" *rotate*)
		    "(#(9.75 8.25) #(4.0+2.0i 6.0+2.0i))")
(flonum-expressions "on what isn't a number" t (format nil "~A (rotate! (vector 1.0 'x) 0 1 1.0 2.0)" *rotate*) "an error")
(flonum-expressions "with infinities, NaN and -0.0" t
		    "(define (f v i) (let* ((a (* 1.0 (vector-ref v i))) (b (- (* a a) a))) (list (* b 1.0) (/ 1.0 (- a)) (< a 0.5))))
		     (define v (vector 0.0 -0.0 +inf.0 +nan.0 1 1/2))
		     (map (lambda (i) (f v i)) '(0 1 3 4 5))"
		    "((0.0 -inf.0 #t) (0.0 +inf.0 #t) (+nan.0 +nan.0 #f) (0.0 -1.0 #f) (-0.25 -2.0 #f))")
(flonum-expressions "whose value escapes" t
		    "(define (f x y) (let ((a (+ (* x 2.0) y))) (list a (lambda () (* a 2.0)) (- a 1.0))))
		     (let ((r (f (car (list 1)) 2.0)) (s (f 1.5 (car (list 2.5))))) (list (car r) ((cadr r)) (caddr r) (car s) ((cadr s)) (caddr s)))"
		    "(4.0 8.0 3.0 5.5 11.0 4.5)")
(flonum-expressions "whose value a closure keeps" t
		    "(define (f x y) (let ((a (+ (* x 2.0) y))) (cons (lambda () (* a 2.0)) (lambda (z) (- a z)))))
		     (let ((r (f 1 2)) (s (f 1.5 2.5))) (list ((car r)) ((cdr r) 1) ((car s)) ((cdr s) 0.5) ((cdr s) 1/2)))"
		    "(8.0 3.0 11.0 5.0 5.0)")
(flonum-expressions "whose operands have effects, in order" t
		    "(define out '())
		     (define (note x) (set! out (cons x out)) x)
		     (define (f v) (let ((a (+ (* 2.0 (vector-ref v (note 0))) (note 1.5)))) (let ((b (* a (note 3.0)))) (- b 1.0))))
		     (let* ((x (f (vector 1.0))) (y (f (vector 1)))) (list x y (reverse out)))"
		    "(9.5 9.5 (0 1.5 3.0 0 1.5 3.0))")
(flonum-expressions "with a continuation taken in an operand" t
		    "(define k #f) (define count 0)
		     (define (f v) (let ((a (* 2.0 (call/cc (lambda (c) (set! k c) (vector-ref v 0)))))) (+ a (* a 1.0))))
		     (let ((r (f (vector 1.5)))) (set! count (+ count 1)) (if (< count 3) (k (list-ref '(2 1/4) (- count 1))) r))"
		    "1.0")
(flonum-expressions "bound by one let" t
		    "(define (step v c) (let ((a (* (vector-ref v 0) 1.5)) (n (vector-length v)) (b (* (vector-ref v 1) c)))
				      (vector n (+ a b) (- (* a a) b))))
		     (list (step (vector 1.0 2.0) 0.5) (step (vector 2 3) 4) (step (vector 1.0 2) 1/2))"
		    "(#(2 2.5 1.25) #(2 15.0 -3.0) #(2 2.5 1.25))")
;; none left to make: the loop has a version for flonums
(flonum-expressions "in a loop's own version" 0
		    "(define (f x c) (let loop ((z x) (n 10)) (let ((a (* z z)) (b (* z c))) (if (or (= n 0) (> (+ a b) 16.0)) (list z n) (loop (+ (- a b) c) (- n 1))))))
		     (list (f 0.5 0.25) (f 1 2) (f 3.0 3) (f 2 5.0))"
		    "((0.2500009143429191 0) (1 0) (3.0 10) (11.0 8))")
(flonum-expressions "of integers only: none" 0
		    "(define (f v i) (+ (* 3 (vector-ref v i)) (vector-ref v 0))) (f (vector 1 2 3) 2)" "10")
;; known to return a flonum, or not always
(dolist (test '(("(define (fib n) (if (< n 2.0) n (+ (fib (- n 1.0)) (fib (- n 2.0))))) (list (fib 20.0) (fib 1.0) (fib 0.0))"
		 "(6765.0 1.0 0.0)")
		("(define (f n x) (if (= n 0) (if (< x 0.0) 'negative x) (f (- n 1) (- x 1.0)))) (list (f 3 1.0) (f 3 4.0))"
		 "(negative 1.0)")
		("(define (g x) (if (> x 10.0) x (g (* x 2.0)))) (define (h x) (if (> x 0.0) (g x) 'no)) (list (h 1.0) (h -1.0))"
		 "(16.0 no)")))
  (check (format nil "flonum results: ~A" (first test))
	 (equal (r7rs:eval (format nil "(let ((value (let () ~A))) (call-with-string-output-port (lambda (port) (write value port))))"
				   (first test)))
		(second test))))

;;; every mode's primitives are the optimizer's to know (QSM-0.48)
(check "R6RS's primitives known" (every (lambda (name) (qsx::primitive-symbol-p (s name))) '("fl*" "fx+" "f64vector-ref" "bitwise-and" "car")))
(progn (qsx::type-primitive-as "%test-less" "<")
       (check "a mode's own primitives known" (let ((qsx::*vi* (make-hash-table))) (equal (qsx::typed-name (list (s "%test-less") 1 2)) "<"))))

;;; what integers can be (QSM-0.47): each result and each comparison of
;;; numbers at the ends of the ranges is within what's worked out
(let* ((most most-positive-fixnum) (limit qsx::+index-limit+)
       (numbers (loop for n in (list 0 1 2 3 7 100 limit most (* 2 most) (* most most))
		      append (list n (1- n) (1+ n) (- n) (- -1 n))))
       (x (s "x")) (y (s "y")) (wrong '()) (known 0)
       (qsx::*vi* (make-hash-table)) (qsx::*known* (make-hash-table)) (qsx::*ptypes* (make-hash-table))
       (qsx::*vtypes* (make-hash-table)) (qsx::*facts* (make-hash-table)))
  (qsx::analyze `(,(s "lambda") (,x ,y) (,(s "cons") ,x ,y)))
  (labels ((call (name a b)
	     (cond ((string= name "+") (+ a b)) ((string= name "-") (- a b)) ((string= name "*") (* a b))
		   ((string= name "max") (max a b)) ((string= name "min") (min a b))
		   ((zerop b) nil)
		   ((string= name "quotient") (truncate a b)) ((string= name "remainder") (rem a b))
		   (t (mod a b))))
	   (within (n type) (qsx::subtype-p (qsx::datum-type n) type))
	   (try (name a b ea eb ta tb)
	     (let ((type (qsx::integer-result-type name (list ea eb) (list ta tb))) (n (call name a b)))
	       (when type (incf known))
	       (when (and n type (not (within n type))) (push (list name a b ea eb type) wrong)))))
    (dolist (a numbers)
      (dolist (b numbers)
	(let ((ta (qsx::datum-type a)) (tb (qsx::datum-type b)))
	  (dolist (name '("+" "-" "*" "max" "min" "quotient" "remainder" "modulo"))
	    (try name a b x y ta tb)
	    (try name a b x (qsx::cp-quote b) ta tb)
	    (try name a b (qsx::cp-quote a) y ta tb)
	    (try name a b x y (logior ta (qsx::datum-type (- b))) (logior tb (qsx::datum-type 5))))
	  (dolist (test '("<" ">" "<=" ">=" "="))
	    (let ((true (funcall (intern test "CL") a b)))
	      (let ((decided (qsx::decided-comparison test (list x y) (list ta tb))))
		(when decided
		  (incf known)
		  (unless (eq (eq decided t) true) (push (list test a b decided) wrong))))
	      (dolist (args (list (list x (qsx::cp-quote b)) (list (qsx::cp-quote a) y)))
		(dolist (fact (qsx::comparison-facts test args true))
		  (incf known)
		  (unless (within (if (eq (car fact) x) a b) (cdr fact)) (push (list test a b args fact) wrong))))))))))
  (check (format nil "integer ranges hold: ~S" (subseq wrong 0 (min 3 (length wrong)))) (null wrong))
  (check "integer ranges are known" (> known 10000)))

;;; complex numbers known to be of two flonums (QSM-0.37): as the general
;;; arithmetic has them, signs of zero, infinities and NaN too
(let* ((parts '("0.0" "-0.0" "1.5" "-2.25" "+inf.0" "+nan.0"))
       (value (r7rs:eval (format nil "(import (scheme base) (scheme complex) (scheme write) (only (rnrs arithmetic flonums) fl*))
	 (define (all z w x)
	   (list (+ z w) (- z w) (* z w) (+ z x) (- z x) (* z x) (+ x z) (- x z) (* x z)
		 (real-part z) (imag-part (* z w)) (make-rectangular x (imag-part z)) (* z 2) (+ 1/2 z) (- z) (+ z w w)))
	 (define (known a b c d x)	; all of it on known flonums
	   (let ((a (fl* 1.0 a)) (b (fl* 1.0 b)) (c (fl* 1.0 c)) (d (fl* 1.0 d)) (x (fl* 1.0 x)))
	     (let loop ((z (make-rectangular a b)) (w (make-rectangular c d)) (n 1))
	       (if (= n 0)
		   (list (+ z w) (- z w) (* z w) (+ z x) (- z x) (* z x) (+ x z) (- x z) (* x z)
			 (real-part z) (imag-part (* z w)) (make-rectangular x (imag-part z)) (* z 2) (+ 1/2 z) (- z) (+ z w w))
		   (loop w z (- n 1))))))
	 (define (string x) (let ((port (open-output-string))) (write x port) (get-output-string port)))
	 (define parts (list ~{~A ~}))
	 (define procedures (vector all known))
	 (define wrong '())
	 (for-each
	   (lambda (a) (for-each (lambda (b) (for-each (lambda (c) (for-each (lambda (d) (for-each (lambda (x)
	     (let ((general (string ((vector-ref procedures 0) (make-rectangular c d) (make-rectangular a b) x)))
		   (fast (string ((vector-ref procedures 1) a b c d x))))
	       (if (not (string=? general fast)) (set! wrong (cons (list a b c d x general fast) wrong)))))
	     parts)) parts)) parts)) parts)) parts)
	 (if (null? wrong) \"none\" (string (car wrong)))" parts))))
  (check (format nil "complex arithmetic: ~A" value) (equal value "none")))
(check "complex arithmetic open-coded"
       (search "%cp-cc*" (string-downcase (prin1-to-string (r7rs:translate "(let loop ((z 0.5+0.5i) (n 0)) (if (< (magnitude z) 4.0) (loop (+ (* z z) 0.25+0.5i) (+ n 1)) n))")))))

;; a vector of numbers' inline accesses: what's stored and read, and the errors
(dolist (test '(("(import (scheme base) (srfi 4))
		  (define v (make-s16vector 3 0)) (define (put! i x) (s16vector-set! v i x))
		  (define (try i x) (guard (e (#t 'no)) (put! i x) (s16vector-ref v i)))
		  (list (try 0 -32768) (try 1 32767) (try 2 32768) (try 3 0) (try -1 0) (try 0 1.5) (s16vector-length v))"
		 "(-32768 32767 no no no no 3)")
		("(import (scheme base) (srfi 4))
		  (define v (make-f64vector 2 0.5)) (define w (make-f32vector 2 0.5))
		  (define (put! i x) (f64vector-set! v i x) (f32vector-set! w i x) (list (f64vector-ref v i) (f32vector-ref w i)))
		  (define (len x) (guard (e (#t 'no)) (f64vector-length x)))
		  (list (put! 0 1) (put! 1 0.25) (len v) (len w) (len '#(1.0)) (guard (e (#t 'no)) (put! 0 'x)))"
		 "((1.0 1.0) (0.25 0.25) 2 no no no)")
		("(import (scheme base))
		  (define b (bytevector 1 2 255))
		  (define (sum b) (let loop ((i 0) (n 0)) (if (= i (bytevector-length b)) n (loop (+ i 1) (+ n (bytevector-u8-ref b i))))))
		  (define (try thunk) (guard (e (#t 'no)) (thunk)))
		  (list (sum b) (try (lambda () (sum '#(1)))) (try (lambda () (bytevector-u8-ref b 3)))
			(try (lambda () (bytevector-u8-set! b 0 256))) (try (lambda () (bytevector-u8-set! b 0 7) (sum b))))"
		 "(258 no no no 264)")))
  (let ((value (r7rs:eval (first test))))
    (check (format nil "vectors of numbers: ~A" (second test))
	   (equal (quasischeme-api:write-to-string value) (second test)))))

;;; arithmetic open-coded for one argument, for / and for a constant beside
;;; a variable (src/numbers.lisp): as the operations called out of line
(let ((numbers (list 0 1 -1 2 7 -7 12 1/2 most-positive-fixnum most-negative-fixnum (expt 2 53) (1+ (expt 2 53)) (expt 2 70)
		     0d0 -0d0 1d0 1.5d0 -2.25d0 1d308 5d-324 qs::+inf+ qs::-inf+ qs::+nan+ #c(1 2) #c(1d0 2d0) 'x))
      (wrong '()) (tried 0))
  (labels ((result (f &rest args) (handler-case (multiple-value-list (apply f args)) (error () :error)))
	   (same-p (a b) (or (equal a b) (string= (prin1-to-string a) (prin1-to-string b)))) ; (a NaN)
	   (try (what fast slow &rest args)
	     (incf tried)
	     (let ((a (apply #'result fast args)) (b (apply #'result slow args)))
	       (unless (same-p a b) (push (list what args a b) wrong))))
	   (compiled (form) (handler-bind ((warning #'muffle-warning))
			      (let ((*error-output* (make-broadcast-stream))) (compile nil form)))))
    (loop for (op slow) in '((qs:scheme/ /) (qs:scheme+ qs:scheme+) (qs:scheme- qs:scheme-) (qs:scheme* qs:scheme*)
			     (qs:scheme-max qs:scheme-max) (qs:scheme-min qs:scheme-min)
			     (qs:scheme= qs:scheme=) (qs:scheme< qs:scheme<) (qs:scheme> qs:scheme>)
			     (qs:scheme<= qs:scheme<=) (qs:scheme>= qs:scheme>=))
	  do (let ((fast (compiled `(lambda (a b) (,op a b)))) (slow (symbol-function slow)))
	       (dolist (a numbers) (dolist (b numbers) (try op fast slow a b)))
	       (dolist (k (list 0 1 -1 2 -3 (expt 2 53) (1+ (expt 2 53)) (expt 2 70) 0d0 0.5d0))
		 (let ((left (compiled `(lambda (a) (,op ',k a)))) (right (compiled `(lambda (a) (,op a ',k)))))
		   (dolist (a numbers)
		     (try (list op k 'a) left (lambda (a) (funcall slow k a)) a)
		     (try (list op 'a k) right (lambda (a) (funcall slow a k)) a))))))
    (loop for (op slow) in '((qs:scheme- -) (qs:scheme-abs abs) (qs:scheme-plusp plusp) (qs:scheme-minusp minusp)
			     (qs:inexact qs:inexact) (qs:scheme-oddp qs:scheme-oddp) (qs:scheme-evenp qs:scheme-evenp)
			     (qs:integer-number-p qs:integer-number-p) (qs:rational-number-p qs:rational-number-p)
			     (qs:exact-p qs:exact-p) (qs:inexact-p qs:inexact-p)
			     (qs:scheme-floor qs:scheme-floor) (qs:scheme-round qs:scheme-round))
	  do (let ((fast (compiled `(lambda (a) (,op a)))) (slow (symbol-function slow)))
	       (dolist (a numbers) (try op fast slow a)))))
  (check (format nil "open-coded arithmetic, ~D times: ~S" tried (subseq wrong 0 (min 4 (length wrong)))) (null wrong)))

;;; what a call of the unspecified value, a vector's own operations and
;;; string-append of substrings are made
(dolist (test '(("(define (f n) (do ((i 0 (+ i 1))) ((= i n)))) (define (g n) (f n) (if #f #f) n) (g 3)" "3" nil "(void)")
		("(define (f n) (let ((v (make-vector n 1))) (let loop ((i 0) (s 0)) (if (= i n) s (loop (+ i 1) (+ s (vector-ref v i))))))) (f 5)"
		 "5" "%cp-assume-vector" nil)
		("(define (try v) (guard (e (#t 'no)) (+ (vector-ref v 0) (vector-ref v 1)))) (list (try '#(1 2)) (try '(1 2)) (try \"ab\") (try '#(1)))"
		 "(3 no no no)" nil nil)
		("(define (f s i) (string-append (substring s i (string-length s)) \"-\" (substring s 0 i))) (list (f \"abcdef\" 2) (f \"abc\" 0) (guard (e (#t 'no)) (f \"abc\" 4)))"
		 "(\"cdef-ab\" \"abc-\" no)" "%cp-append-parts" nil)
		("(define s (string #\\a #\\b)) (define (g!) (string-set! s 0 #\\z) \"!\") (string-append (substring s 0 1) (substring \"xy\" 1 2))"
		 "\"ay\"" "%cp-append-parts" nil)
		("(define (f s x) (string-append x (substring s 1 3))) (list (f \"abcd\" \"12\") (guard (e (#t 'no)) (f \"abcd\" 'x)) (guard (e (#t 'no)) (f 'x \"\")))"
		 "(\"12bc\" no no)" "%cp-append-parts" nil)
		("(define (f x l) (list (assq x l) (assv x l) (assoc x l) (member x '(1 a #\\b 2.5 \"s\" (c)))))
		  (list (f 'a '((1 . 2) (a . b))) (f 2.5 '((2.5 . 1))) (f \"s\" '((\"s\" . 1))) (f '(c) '(((c)))) (f 7 '())
			(guard (e (#t 'no)) (assq 'a '(1 2))) (guard (e (#t 'no)) (assoc 'a '((b . c) d)))
			(guard (e (#t 'no)) (assv 3 '((b . c) . d))))"
		 "(((a . b) (a . b) (a . b) (a #\\b 2.5 \"s\" (c))) (#f (2.5 . 1) (2.5 . 1) (2.5 \"s\" (c))) (#f #f (\"s\" . 1) (\"s\" (c))) (#f #f ((c)) ((c))) (#f #f #f #f) no no no)"
		 nil nil)
		;; a procedure a call returns, its own calls inlined (CP-AGAIN)
		("(define (f n) (let* ((adder (lambda (k) (lambda (x) (+ x k)))) (add2 (adder 2))) (list (add2 n) (add2 (add2 n)))))
		  (list (f 1) (f 10) (guard (e (#t 'no)) (f 'a)))"
		 "((3 5) (12 14) no)" nil "add2")
		("(define (f n) (let* ((c (lambda (a) (lambda (b) (lambda (x) (list a b x))))) (c1 (c 1)) (c12 (c1 2))) (list (c12 n) (c12 4) ((c1 3) n))))
		  (f 7)"
		 "((1 2 7) (1 2 4) (1 3 7))" nil "c12")
		("(define (f n) (let* ((counter (lambda (i) (lambda () (set! i (+ i 1)) i))) (c (counter n)) (d (counter n))) (list (c) (c) (d) (c))))
		  (list (f 1) (f 10))"
		 "((2 3 2 4) (11 12 11 13))" nil nil)))
  (destructuring-bind (program expected with without) test
    (let ((value (quasischeme-api:write-to-string (r7rs:eval (format nil "(import (scheme base)) ~A" program))))
	  (code (string-downcase (prin1-to-string (r7rs:translate (format nil "(let () ~A)" program))))))
      (check (format nil "~A: ~A" program value) (equal value expected))
      (when with (check (format nil "~A has ~A" program with) (search with code)))
      (when without (check (format nil "~A hasn't ~A" program without) (not (search without code)))))))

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
