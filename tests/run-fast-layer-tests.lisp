; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-

;;;; Tests of the fast layer (src/sbcl-vops.lisp on arm64,
;;;; src/sbcl-vops-x86-64.lisp on x86-64), which bin/quasischeme has and
;;;; the other suites don't: fixnum addition and subtraction at the
;;;; edges, recursion that returns without the processor's stack of
;;;; return addresses, frame pointers computed from the stack pointer
;;;; (among frames with things above them), and then the continuation
;;;; suite again, whose sites are now marks in the code.  Elsewhere, and
;;;; with QUASISCHEME_FAST=0, it tests the same programs as SBCL has them.
;;;;
;;;; Usage:  sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-fast-layer-tests.lisp

(require :asdf)

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(defun load-system (system)
  (if (find-package "QL")
      (uiop:symbol-call "QL" "QUICKLOAD" system :silent t)
      (asdf:load-system system)))

(defvar *here* (make-pathname :name nil :type nil :defaults (or *load-truename* *load-pathname*)))

(pushnew (truename (merge-pathnames (make-pathname :directory '(:relative :up)) *here*))
	 asdf:*central-registry* :test #'equal)

(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (load-system :quasischeme/api)
    (load-system :quasischeme/fast)))

(defvar *run* 0)
(defvar *passed* 0)

(defmacro check (name form)
  `(progn (incf *run*)
	  (if (handler-case ,form (error (e) (format t "~&~A~%" e) nil))
	      (incf *passed*)
	      (format t "~&FAIL ~A~%" ,name))))

(defun compiled (form)
  (handler-bind ((warning #'muffle-warning))
    (compile nil `(lambda ,(second form) (declare (optimize speed)) ,@(cddr form)))))

;;; Fixnums: an overflowing sum or difference is a bignum, of the right
;;; sign, and its operands are left as they were.

(let* ((most most-positive-fixnum)
       (least most-negative-fixnum)
       (values (append (list 0 1 -1 2 -2 5 -5 most least (1- most) (1+ least) (- most 4) (+ least 4)
			     (ash 1 60) (- (ash 1 60)) (ash 1 61) (- (ash 1 61)))
		       (loop repeat 20 collect (- (random (ash 1 62)) (ash 1 61))))))
  (loop for (name operation) in '(("+" +) ("-" -))
	do (let ((f (compiled `(lambda (a b) (declare (fixnum a b)) (list (,operation a b) a b)))))
	     (check (format nil "a ~A b" name)
		    (loop for a in values
			  always (loop for b in values
				       always (equal (funcall f a b)
						     (list (funcall operation a b) a b)))))
	     (check (format nil "a ~A constant" name)
		    (loop for c in '(1 2 5 1023 -1 -7)
			  for g = (compiled `(lambda (a) (declare (fixnum a)) (list (,operation a ,c) a)))
			  always (loop for a in values
				       always (equal (funcall g a) (list (funcall operation a c) a))))))))

;;; A function that calls itself in one place (not a tail call): each
;;; return tells its own call from its caller's

(let ((f (compiled '(lambda (l) (labels ((len (l) (if (null l) 0 (+ 1 (the fixnum (len (cdr l)))))))
				  (declare (notinline len))
				  (list (len l) (len (cdr l))))))))
  (check "recursion down a list" (equal (funcall f (list 1 2 3)) '(3 2)))
  (check "recursion down a long list" (equal (funcall f (make-list 1000000)) '(1000000 999999))))

(let ((f (compiled '(lambda (n)
		     (labels ((down (n) (if (= n 0) (values 1 2 3)
					    (multiple-value-bind (a b c) (down (- (the fixnum n) 1))
					      (values c a b)))))
		       (declare (notinline down))
		       (multiple-value-list (down n)))))))
  (check "recursion returning several values" (equal (funcall f 10001) '(2 3 1))))

(let ((f (compiled '(lambda (n)
		     (labels ((down (n) (case n
					  (0 (values))
					  (1 (values 'one 'more))
					  (t (list n (down (- (the fixnum n) 1)))))))
		       (declare (notinline down))
		       (list (down n) (multiple-value-list (down 0)) (multiple-value-list (down 1))))))))
  (check "recursion returning any number of values"
	 (equal (funcall f 3) '((3 (2 one)) nil (one more)))))

(let ((f (compiled '(lambda (n k)
		     (labels ((down (n) (if (= n 0) (funcall (the function k)) (cons n (down (- (the fixnum n) 1))))))
		       (declare (notinline down))
		       (block out (length (the list (down n)))))))))
  (check "recursion left by a throw"
	 (loop repeat 100 always (eql (catch 'up (funcall f 1000 (lambda () (throw 'up 7)))) 7)))
  (check "a collection deep in a recursion"
	 (eql (funcall f 5000 (lambda () #+sbcl (sb-ext:gc) nil)) 5000))
  (check "an error's backtrace deep in a recursion"
	 #+sbcl (search "DOWN" (block nil
				 (funcall f 20 (lambda ()
						 (return (with-output-to-string (s)
							   (sb-debug:print-backtrace :stream s :count 12)))))))
	 #-sbcl t))

(let ((f (compiled '(lambda (m n)
		     (labels ((ack (m n) (declare (fixnum m n))
				(cond ((= m 0) (+ n 1))
				      ((= n 0) (ack (- m 1) 1))
				      (t (ack (- m 1) (the fixnum (ack m (- n 1))))))))
		       (ack m n))))))
  (check "ack" (eql (funcall f 2 9) 21)))

;;; The caller's frame pointer after a local call, whatever the caller's
;;; frame has above it

(let ((f (compiled '(lambda (n)
		     (labels ((fib (n) (declare (fixnum n))
				(if (< n 2) n (+ (the fixnum (fib (- n 1))) (the fixnum (fib (- n 2)))))))
		       (fib n))))))
  (check "fib" (eql (funcall f 20) 6765)))

(let ((f (compiled '(lambda (n &rest more)
		     (labels ((tree (n k)
				(declare (fixnum n))
				(let ((v (vector n k 'x)) (c (lambda (y) (list n y))))
				  (declare (dynamic-extent v c))
				  (if (= n 0)
				      (list (length v))
				      (append (tree (- n 1) v) (tree (- n 1) c)
					      (list (svref v 0) (car (the list (funcall c 1)))
						    (eq (svref v 1) k))))))
			      (spread (n)
				(declare (fixnum n))
				(if (= n 0)
				    (values 1 2 3 4 5)
				    (multiple-value-call #'values (spread (- n 1)) (spread 0)))))
		       (declare (notinline tree spread))
		       (list (tree n nil) (multiple-value-list (spread n)) (length more)))))))
  (check "frames with vectors, closures and values above them"
	 (equal (funcall f 2 'a 'b 'c)
		'((3 3 1 1 t 3 3 1 1 t 2 2 t) (1 2 3 4 5 1 2 3 4 5 1 2 3 4 5) 3))))

(let ((f (compiled '(lambda (n)
		     (let ((log '()))
		       (labels ((down (n)
				  (declare (fixnum n))
				  (if (= n 0)
				      'end
				      (unwind-protect (let ((r (down (- n 1)))) (list n r (down 0)))
					(push n log)))))
			 (declare (notinline down))
			 (list (down n) log)))))))
  (check "frames with unwind-protect" (equal (funcall f 2) '((2 (1 end end) end) (2 1)))))

;;; Continuations: whether the sites' marks are used here, and the suite

#+(and sbcl (or arm64 x86-64))
(unless (equal (uiop:getenv "QUASISCHEME_FAST") "0")
  (check "stack sites are on" (uiop:symbol-call "QUASISCHEME-PSYNTAX" "STACK-SITES-P")))

(let* ((output (with-output-to-string (*standard-output*)
		 (load (merge-pathnames "run-continuation-tests.lisp" *here*))))
       (tally (search "Continuations: " output :from-end t)))
  (check "the continuation suite"
	 (and tally
	      (let ((words (uiop:split-string (subseq output tally) :separator " ")))
		(and (string= (second words) (fourth words)) (plusp (parse-integer (second words)))))))
  (when (search "FAIL" output) (write-string output)))

;;; LOOP COLLECT and MAPCAR keep the head of their list on the stack, above
;;; the frame, so that a frame pointer computed from the stack pointer
;;; after a call would be wrong there.

(let ((copy '(labels ((copy (e) (if (atom e) e (loop for x on e while (consp x) collect (copy (car x))))))
	      (list (copy form) (loop for (nil b) in form collect (copy b)))))
      (map '(labels ((copy (e v) (if (atom e) (list e v) (mapcar (lambda (x) (copy x v)) e))))
	     (list (copy form 1) (mapcar (lambda (b) (copy b 2)) form))))
      (form '((a (b (c d) ((e)))) (f (g h)))))
  (check "a list collected from calls of the procedure itself"
	 (equal (funcall (compiled `(lambda (form) ,copy)) form)
		'(((a (b (c d) ((e)))) (f (g h))) ((b (c d) ((e))) (g h)))))
  (check "a list mapped by the procedure itself"
	 (equal (funcall (compiled `(lambda (form) ,map)) form)
		(labels ((copy (e v) (if (atom e) (list e v) (loop for x in e collect (copy x v)))))
		  (declare (notinline copy))
		  (list (copy form 1) (loop for b in form collect (copy b 2)))))))

;;; A fault of these VOPs' in SBCL's compiler isn't an error: the form is
;;; compiled another way or interpreted, and is only slow.  This program's
;;; closures over their maker's parameters failed so.

(let ((value (uiop:symbol-call "R7RS" "EVAL" "(let ()
        (define (rectangle left right bottom top) (lambda (x y) (and (<= left x) (<= x right) (<= bottom y) (<= y top))))
        (define (rectangle-index) (let ((index (make-vector 4096))) (do ((i 0 (+ i 1))) ((= i 4096) index) (let ((x1 (modulo i 8)) (y1 (modulo (quotient i 8) 8)) (x2 (modulo (quotient i 64) 8)) (y2 (quotient i 512))) (vector-set! index i (rectangle (min x1 x2) (max x1 x2) (min y1 y2) (max y1 y2)))))))
        (define (range-query)
        (define (spans x) (- (* 2 (+ x 1) (- 8 x)) 1))
          (let ((index (rectangle-index)))
            (let points ((p 0)) (or (= p 64) (let ((x (modulo p 8)) (y (quotient p 8)))
                (let count ((i 0) (hits 0)) (if (= i 4096) (and (= hits (* (spans x) (spans y))) (points (+ p 1))) (count (+ i 1) (if ((vector-ref index i) x y) (+ hits 1) hits))))))))) (range-query))")))
  (check "closures over parameters are compiled"
	 (and value (null (symbol-value (find-symbol "*COMPILE-ERROR*" "QUASISCHEME-PSYNTAX"))))))

(format t "~&Fast layer: ~D of ~D tests passed.~%" *passed* *run*)
