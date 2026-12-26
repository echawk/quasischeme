; -*- Mode: Lisp; Syntax: Common-Lisp; Package: PS; -*-

;;;; Scheme numbers on Common Lisp numbers
;;;;
;;;; CL already has Scheme's numeric tower (integers, ratios, floats,
;;;; complexes); what differs is the edges, which this file fixes:
;;;;
;;;;  * Inexact means DOUBLE-FLOAT.  CL's transcendental functions return
;;;;    SINGLE-FLOATs for rational arguments ((sqrt 2) => 1.4142135), and
;;;;    FLOAT of a rational is single by default.
;;;;  * Exactness and integer-ness are separate: (integer? 3.0) is #t,
;;;;    (floor 3.5) is 3.0, (max 1 2.0) is 2.0 (R7RS 6.2.6).
;;;;  * Syntax: #x #b #o #d #e #i prefixes, rationals, decimals with any
;;;;    exponent marker, +inf.0 -inf.0 +nan.0, rectangular and polar
;;;;    complexes (R7RS 7.1.1, R6RS 4.2.8) -- parsed here rather than by
;;;;    the CL reader, and printed the way Scheme prints them.
;;;;
;;;; builtin.scm's integrations and rts.lisp's STRING->NUMBER /
;;;; NUMBER->STRING call these.

(in-package "QS")

(defconstant +inf+ float-features:double-float-positive-infinity)
(defconstant -inf+ float-features:double-float-negative-infinity)
(defparameter +nan+ float-features:double-float-nan)

(defun nan-p (x) (and (floatp x) (float-features:float-nan-p x)))
(defun infinite-p (x) (and (floatp x) (float-features:float-infinity-p x)))

(defun call-with-ieee-arithmetic (thunk)
  "Run THUNK with float traps off, so inexact arithmetic produces
infinities and NaNs (R6RS 3.5, R7RS 6.2.4) instead of signalling."
  #-abcl (float-features:with-float-traps-masked t
	   (funcall thunk))
  ;; float-features turns on, in ABCL, the traps it's asked to mask
  #+abcl (let ((modes (ext:get-floating-point-modes)))
	   (ext:set-floating-point-modes :traps '())
	   (unwind-protect (funcall thunk)
	     (apply #'ext:set-floating-point-modes modes))))

#+ccl
(defun ccl-float-traps-off ()
  (ccl:set-fpu-mode :overflow nil :underflow nil :division-by-zero nil
		    :invalid nil :inexact nil))

;; CCL turns a hardware trap (CAR of a fixnum) into a Lisp error in a
;; callback from its kernel, which starts with the float modes the thread
;; had when it last left Lisp code called back so: the default ones, traps
;; on, which stay on if a handler exits.  Turning them off in a callback
;; that returns makes that the state the kernel keeps.
#+ccl
(ccl:defcallback ccl-float-traps-off-callback (:void) (ccl-float-traps-off))

(defun disable-float-traps ()
  "Turn float traps off for the rest of this thread (the command-line
program does this once at startup).  float-features only masks traps
around a body, so this is per implementation."
  #+sbcl (sb-int:set-floating-point-modes :traps '())
  #+ecl (ext:trap-fpe t nil)
  #+abcl (ext:set-floating-point-modes :traps '())
  #+miser (miser-ext:set-floating-point-modes :traps '())
  #+ccl (progn (ccl-float-traps-off)
	       (ccl:ff-call ccl-float-traps-off-callback :void)
	       (ccl-float-traps-off))
  t)

;; SBCL's runtime declares thread_control_stack_size as a C unsigned int.
;; SB-ALIEN:UNSIGNED is 64 bits, and a write that wide also clears the
;; variable after it: on x86-64 Linux that is os_vm_page_size, and
;; saving an image then divides by zero without end (QSM-0.16).
#+sbcl
(defun thread-stack-size ()
  "The size in bytes of the control stack SBCL gives a new thread."
  (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned-int))

#+sbcl
(defun (setf thread-stack-size) (bytes)
  (setf (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned-int)
	bytes))

(defun limit-thread-stack-size (bytes)
  "Give the threads created from now on control stacks of BYTES, if
that's less than they'd get.  SBCL gives every thread a stack the size
of the main thread's, and making one takes time in proportion (2.6 ms
for 256 MB on an M4, the command line's size, against 0.3 ms for
32 MB), so a program making many threads waits on it.  Only ever
lowers the size: SBCL reuses a finished thread's memory for a new
thread without checking its size, so raising it again could give a
thread a stack longer than its memory.  So it's for the start of a
program, as the command line calls it, not for a library.

SBCL's finalizer thread, started before this with the main thread's
size, is started again with the new one: every collection zeroes each
thread's unused control stack (SBCL 2.6.9's scrub_thread_control_stack),
and an idle finalizer's 256 MB of it was half of that work (with 32 MB,
deriv takes 12% fewer cycles, cpstak 16%)."
  #+sbcl (when (< 0 bytes (thread-stack-size))
	   (setf (thread-stack-size) bytes)
	   (when (and (find-symbol "*FINALIZER-THREAD*" "SB-IMPL")
		      (typep (symbol-value (find-symbol "*FINALIZER-THREAD*" "SB-IMPL")) 'sb-thread:thread))
	     (sb-impl::finalizer-thread-stop)
	     (sb-impl::finalizer-thread-start)))
  #-sbcl (progn bytes)
  (values))

;;; ------------------------------------------------------------------
;;; Operations of one argument, inline on a fixnum and, where it says how,
;;; on a flonum; and max and min of two fixnums.  (Before the operations,
;;; which use each other.)
(macrolet ((def-inline (name fixnum flonum)
	     `(define-compiler-macro ,name (&whole form &rest args)
		(if (and (eq (car form) ',name) (= (length args) 1))
		    (let ((x (gensym "X")))
		      `(let ((,x ,(first args)))
			 (typecase ,x
			   (fixnum ,(subst x 'x ',fixnum))
			   ,@,(and flonum `(list (list 'double-float (subst x 'x ',flonum))))
			   (t (values (locally (declare (notinline ,',name)) (,',name ,x)))))))
		    form)))
	   (def-extreme-inline (name op)
	     `(define-compiler-macro ,name (&whole form &rest args)
		(if (and (eq (car form) ',name) (= (length args) 2))
		    (let ((x (gensym "X")) (y (gensym "Y")))
		      `(let ((,x ,(first args)) (,y ,(second args)))
			 (if (and (typep ,x 'fixnum) (typep ,y 'fixnum))
			     (if (,',op ,x ,y) ,x ,y)
			     (values (locally (declare (notinline ,',name)) (,',name ,x ,y))))))
		    form))))
  (def-inline scheme-plusp (> x 0) (flonum-compare > x 0d0))
  (def-inline scheme-minusp (< x 0) (flonum-compare < x 0d0))
  (def-inline scheme-abs (abs x) (abs x))
  (def-inline inexact (coerce x 'double-float) x)
  (def-inline scheme-oddp (oddp x) nil)
  (def-inline scheme-evenp (evenp x) nil)
  (def-inline integer-number-p (progn x t) nil)
  (def-inline rational-number-p (progn x t) nil)
  (def-inline exact-p (progn x t) (progn x nil))
  (def-inline inexact-p (progn x nil) (progn x t))
  (def-inline scheme-floor x nil)
  (def-inline scheme-ceiling x nil)
  (def-inline scheme-truncate x nil)
  (def-inline scheme-round x nil)
  (def-extreme-inline scheme-max >)
  (def-extreme-inline scheme-min <))

;;; ------------------------------------------------------------------
;;; Exactness and the numeric predicates

(defun real-double (x)
  "The real X as a double, an infinity past the largest one, as IEEE rounds
it: CCL, ABCL and Miser signal an error there, whatever their float traps."
  #-(or ccl abcl miser) (coerce x 'double-float)
  #+(or ccl abcl miser) (if (and (rationalp x) (not (typep x 'fixnum))
		 ;; halfway from the largest double to 2^1024, a tie going up
		 (>= (abs x) (load-time-value (- (expt 2 1024) (expt 2 970)))))
	    (if (minusp x) -inf+ +inf+)
	    (coerce x 'double-float)))

(defun inexact (x)
  "EXACT->INEXACT: double floats throughout."
  (typecase x
    (double-float x)
    (real (real-double x))
    (complex (complex (real-double (realpart x)) (real-double (imagpart x))))
    (t (scheme-error "inexact: not a number: ~S" x))))

(defun exact (x)
  "INEXACT->EXACT: the exact value of a float (not a nearby simpler one)."
  (typecase x
    (rational x)
    (float (when (or (nan-p x) (infinite-p x))
	     (scheme-error "exact: no exact representation for ~S" x))
	   (rational x))
    (complex (let ((r (exact (realpart x))) (i (exact (imagpart x))))
	       (if (zerop i) r (complex r i))))
    (t (scheme-error "exact: not a number: ~S" x))))

(defun exact-p (x)
  (typecase x
    (rational t)
    (float nil)
    (complex (rationalp (realpart x)))
    (t (scheme-error "exact?: not a number: ~S" x))))

(defun inexact-p (x) (not (exact-p x)))

(defun real-number-p (x) (realp x))

(defun rational-number-p (x)
  (or (rationalp x) (and (floatp x) (not (nan-p x)) (not (infinite-p x)))))

(defun integer-number-p (x)
  (or (integerp x)
      (and (floatp x) (rational-number-p x) (= x (ffloor x)))))

;; odd? and even? take any integer, 5.0 included.
(declaim (inline scheme-oddp scheme-evenp))
(defun scheme-oddp (x) (oddp (if (integerp x) x (integral x))))
(defun scheme-evenp (x) (evenp (if (integerp x) x (integral x))))
(defun integral (x)
  ;; An integral flonum's integer, else X itself for ODDP to reject.
  (if (and (floatp x) (integer-number-p x)) (truncate x) x))

;; A real's imaginary part is exact 0, a flonum's included.
(defun scheme-imag-part (z) (if (realp z) 0 (imagpart z)))

(defun dbl (x)
  "Make a CL result Scheme-inexact if it's a single float."
  (typecase x
    (single-float (coerce x 'double-float))
    (complex (if (typep (realpart x) 'single-float) (inexact x) x))
    (t x)))

(defun arg (x)
  "Prepare an argument for a CL transcendental function, which would
compute an exact one in single floats."
  (cond ((rationalp x) (real-double x))
	((and (complexp x) (rationalp (realpart x)))
	 (complex (real-double (realpart x)) (real-double (imagpart x))))
	(t x)))

;;; ------------------------------------------------------------------
;;; Operations whose exactness CL gets differently

(defmacro def-rounding (name exact-op float-op)
  `(defun ,name (x)
     (cond ((rationalp x) (values (,exact-op x)))
	   ((floatp x) (if (or (nan-p x) (infinite-p x)) x (values (,float-op x))))
	   (t (scheme-error "~(~A~): not a real number: ~S" ',name x)))))

(def-rounding scheme-floor floor ffloor)
(def-rounding scheme-ceiling ceiling fceiling)
(def-rounding scheme-truncate truncate ftruncate)
(def-rounding scheme-round round fround)	; both round to even, as Scheme does

;; two fixnums, the usual case, without a list of the arguments
(macrolet ((def-extreme (name op)
	     `(defun ,name (x &optional (y nil y-p) &rest more)
		(cond ((and (typep x 'fixnum) (typep y 'fixnum) (null more)) (,op x y))
		      ((not y-p) (,op x))
		      (t (let ((m (reduce #',op more :initial-value (,op x y))))
			   (if (or (floatp x) (floatp y) (some #'floatp more)) (inexact m) m)))))))
  (def-extreme scheme-max max)
  (def-extreme scheme-min min))

(define-compiler-macro scheme-sqrt (&whole form &rest args)
  "In line for a positive flonum (not a subnormal, whose root SBCL gets
wrong)."
  (if (and (eq (car form) 'scheme-sqrt) (= (length args) 1))
      (let ((x (gensym "X")))
	`(let ((,x ,(first args)))
	   (if (and (typep ,x 'double-float) (>= ,x least-positive-normalized-double-float))
	       (sqrt (the (double-float (0d0)) ,x))
	       (values (locally (declare (notinline scheme-sqrt)) (scheme-sqrt ,x))))))
      form))

(defun scheme-sqrt (x)
  (declare (notinline scheme-sqrt))
  ;; Exact for exact perfect squares (R7RS: (sqrt 9) => 3).
  (cond ((and (integerp x) (>= x 0))
	 (let ((r (isqrt x))) (if (= (* r r) x) r (sqrt (arg x)))))
	((and (rationalp x) (> x 0))
	 (let ((n (scheme-sqrt (numerator x))) (d (scheme-sqrt (denominator x))))
	   (if (and (integerp n) (integerp d)) (/ n d) (sqrt (arg x)))))
	((and (integerp x) (< x 0))
	 (let ((r (scheme-sqrt (- x))))
	   (if (integerp r) (complex 0 r) (dbl (sqrt (arg x))))))
	;; the branch cut's side is the zero's sign, which ABCL's SQRT ignores
	#+abcl
	((and (complexp x) (floatp (imagpart x)) (zerop (imagpart x))
	      (minusp (float-sign (imagpart x))) (minusp (realpart x)))
	 (complex 0d0 (- (sqrt (- (float (realpart x) 1d0))))))
	(t (dbl (sqrt (arg x))))))

(defun scheme-exp (x) (if (eql x 0) 1 (dbl (exp (arg x)))))

(defun scheme-log (x &optional (base nil base-p))
  (cond (base-p (/ (scheme-log x) (scheme-log base)))
	((eql x 1) 0)
	(t (dbl (log (arg x))))))

(defun scheme-sin (x) (if (eql x 0) 0 (dbl (sin (arg x)))))
(defun scheme-cos (x) (if (eql x 0) 1 (dbl (cos (arg x)))))
(defun scheme-tan (x) (if (eql x 0) 0 (dbl (tan (arg x)))))
(defun scheme-asin (x) (if (eql x 0) 0 (dbl (asin (arg x)))))
(defun scheme-acos (x) (if (eql x 1) 0 (dbl (acos (arg x)))))
(defun scheme-atan (y &optional (x nil x-p))
  (if x-p
      (if (and (eql y 0) (rationalp x) (> x 0)) 0 (dbl (atan (arg y) (arg x))))
      (if (eql y 0) 0 (dbl (atan (arg y))))))

(defun scheme-magnitude (z)
  (cond ((rationalp z) (abs z))
	;; Exact when it can be: (magnitude 3+4i) => 5.
	((rationalp (realpart z))
	 (scheme-sqrt (+ (* (realpart z) (realpart z)) (* (imagpart z) (imagpart z)))))
	(t (abs z))))

(defun scheme-angle (z)
  (cond ((and (rationalp z) (>= z 0)) 0)
	;; (ECL's PHASE of a negative real is minus this)
	((and (realp z) (minusp z)) (coerce pi 'double-float))
	(t (dbl (phase (arg z))))))

(defun scheme-make-polar (magnitude angle)
  (if (eql angle 0) magnitude (* magnitude (cis (arg angle)))))

(defun scheme-expt (base power)
  (dbl (cond ;; one, inexact if either is: CL leaves a zero base to an
	     ;; inexact zero power undefined, and SBCL before 2.6 signals
	     ((and (zerop power) (not (rationalp power))) (+ 1 (* 0 base) power))
	     ((and (rationalp base) (floatp power)) (expt (arg base) power))
	     ;; CL computes an exact base to a ratio power in single floats
	     ((typep power 'ratio) (expt (arg base) (arg power)))
	     (t (expt base power)))))

;;; Arithmetic.  The translator integrates (+ a b) as a call to SCHEME+,
;;; and so on.  With two arguments, both fixnums or both double-floats,
;;; it's CL's own operation inline (fixnums overflowing into bignums as
;;; usual); otherwise a call of GENERIC+ and so on, out of line.  More
;;; arguments associate to the left, as in CL.

;;;
;;; An integer constant and a flonum, (* 2 x) or (> x 0), are such an
;;; operation too: on the constant's flonum, which holds it exactly.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun flonum-of-constant (form)
    "The flonum equal to FORM, if that's an integer constant a flonum
holds, as compiled; else FORM."
    (let ((k (if (and (consp form) (eq (car form) 'quote)) (second form) form)))
      (if (typep k '(signed-byte 53)) (coerce k 'double-float) form)))

  (defun integer-constant-p (form) (not (eq (flonum-of-constant form) form)))

  (defun flonum-operands-form (x a y b)
    "Whether variables X and Y, holding A and B, are flonums, or one of
them is and the other a constant."
    (cond ((integer-constant-p a) `(typep ,y 'double-float))
	  ((integer-constant-p b) `(typep ,x 'double-float))
	  (t `(and (typep ,x 'double-float) (typep ,y 'double-float)))))

  (defun arith2-form (op generic a b)
    (let ((x (gensym "A")) (y (gensym "B")))
      `(let ((,x ,a) (,y ,b))
         (cond ((and (typep ,x 'fixnum) (typep ,y 'fixnum)) (,op ,x ,y))
               (,(flonum-operands-form x a y b)
		(,op ,(if (integer-constant-p a) (flonum-of-constant a) x)
		     ,(if (integer-constant-p b) (flonum-of-constant b) y)))
               ;; one value, known to be (docs/deep-recursion.md)
               (t (values (,generic ,x ,y))))))))

;;; The out-of-line cases: CL's generic operation, except for two
;;; inexact complex numbers, where SBCL's generic one dispatches and
;;; boxes its intermediate results (mbrotZ spent 60% of its time there),
;;; and a real and a complex number added or subtracted, which is the
;;; real parts' sum: CL makes the real a complex of zero imaginary part
;;; first, so -0.0's sign was lost ((+ -3.0 0.0-0.0i) was -3.0+0.0i, and
;;; SRFI 278's atanh took the wrong side of its branch cut).
(macrolet ((def-generic (name op complex-form &rest clauses)
	     `(defun ,name (a b)
		(cond ((and (typep a '(complex double-float)) (typep b '(complex double-float)))
		       (let ((ar (realpart a)) (ai (imagpart a)) (br (realpart b)) (bi (imagpart b)))
			 (declare (double-float ar ai br bi))
			 ,complex-form))
		      ,@clauses
		      ;; a bignum past the doubles (REAL-DOUBLE)
		      #+(or ccl abcl miser) ((and (floatp a) (rationalp b)) (,op a (real-double b)))
		      #+(or ccl abcl miser) ((and (rationalp a) (floatp b)) (,op (real-double a) b))
		      (t (,op a b))))))
  (def-generic generic+ + (complex (+ ar br) (+ ai bi))
    ((and (realp a) (complexp b)) (complex (+ a (realpart b)) (imagpart b)))
    ((and (complexp a) (realp b)) (complex (+ (realpart a) b) (imagpart a))))
  (def-generic generic- - (complex (- ar br) (- ai bi))
    ((and (realp a) (complexp b)) (complex (- a (realpart b)) (- (imagpart b))))
    ((and (complexp a) (realp b)) (complex (- (realpart a) b) (imagpart a))))
  ;; an exact imaginary (+i, -2i) times a number: its parts swapped and
  ;; scaled, exactly, as Kahan's algorithms multiply by i: CL's product
  ;; adds 0*x terms, losing -0.0's sign, and 0*inf is NaN
  (def-generic generic* * (complex (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br)))
    ((exact-imaginary-p a) (times-exact-imaginary (imagpart a) b))
    ((exact-imaginary-p b) (times-exact-imaginary (imagpart b) a))))

(defun exact-imaginary-p (x)
  (and (complexp x) (typep (realpart x) 'rational) (zerop (realpart x))))

(defun times-exact-imaginary (k z)
  "(* K*i Z), K an exact real."
  (if (complexp z)
      (complex (- (* k (imagpart z))) (* k (realpart z)))
      (complex 0 (* k z))))

(defmacro def-arith (name op generic)
  `(progn
     ;; called as a procedure: as the inline code, left to right, two
     ;; numbers without a list of them
     (defun ,name (&optional (a nil a-p) (b nil b-p) &rest more)
       (cond (b-p (let ((result ,(arith2-form op generic 'a 'b)))
		    (dolist (x more result)
		      (setq result ,(arith2-form op generic 'result 'x)))))
	     (a-p (,op a))
	     (t (apply (symbol-function ',op) '()))))
     (define-compiler-macro ,name (&rest args)
       (case (length args)
	 (0 (list ',op))
	 (1 (let ((x (gensym "A")))
	      `(let ((,x ,(first args)))
		 (typecase ,x (fixnum (,',op ,x)) (double-float (,',op ,x)) (t (values (,',op ,x)))))))
	 (2 (arith2-form ',op ',generic (first args) (second args)))
	 (t (list* ',name (list ',name (first args) (second args)) (cddr args)))))))

(def-arith scheme+ + generic+)
(def-arith scheme- - generic-)
(def-arith scheme* * generic*)

;;; An integer division of a bignum and a flonum: CL converts the bignum to
;;; a flonum, which overflows ((remainder #e1e1000 3.0) was an error), so
;;; the flonum, an integer, is made exact, the division done exactly, and
;;; its result made inexact, as Racket's and Chez's are.

;; ECL 26.5.5 and ABCL 1.9 make the least fixnum of its quotient by -1,
;; which is a bignum: TRUNCATE, FLOOR and CEILING do, though not / or -.
(declaim (inline exact-truncate exact-floor exact-ceiling))
(macrolet ((def (name op)
	     `(defun ,name (a b)
		(if #+(or ecl abcl) (and (eql b -1) (integerp a)) #-(or ecl abcl) nil
		    (values (- a) 0)
		    (,op a b)))))
  (def exact-truncate truncate)
  (def exact-floor floor)
  (def exact-ceiling ceiling))

(defun integer-division (op a b)
  (flet ((exactly (x) (if (and (floatp x) (not (infinite-p x)) (not (nan-p x))) (rational x) x))
	 (inexact (r)
	   ;; past the flonums: an infinity of its sign
	   (if (> (integer-length r) 1024)
	       (if (minusp r) -inf+ +inf+)
	       (coerce r 'double-float))))
    (if (or (and (typep a '(and integer (not fixnum))) (floatp b))
	    (and (typep b '(and integer (not fixnum))) (floatp a)))
	(let ((ea (exactly a)) (eb (exactly b)))
	  (if (and (rationalp ea) (rationalp eb) (not (zerop eb)))
	      (inexact (values (funcall op ea eb)))
	      (values (funcall op a b))))
	(let ((r (values (funcall op a b))))
	  ;; TRUNCATE's quotient is an integer even of flonums: inexact, as
	  ;; Scheme's, a zero signed as IEEE division signs it
	  (if (and (rationalp r) (or (floatp a) (floatp b)))
	      (if (zerop r)
		  (float-sign (/ (coerce a 'double-float) (coerce b 'double-float)) 0d0)
		  (coerce r 'double-float))
	      r)))))

;;; quotient, remainder, modulo and zero?: CL's TRUNCATE, REM, MOD and
;;; ZEROP, called out of line unless the arguments' types are known;
;;; so inline when they are fixnums, as the operations above are.
(macrolet ((def-integer-op (name lambda-list form &optional (fixnums form))
	     `(progn
		(defun ,name ,lambda-list ,form)
		(define-compiler-macro ,name ,lambda-list
		  (let ((vars (list ,@(mapcar (lambda (v) `(gensym ,(symbol-name v))) lambda-list))))
		    `(let ,(mapcar #'list vars (list ,@lambda-list))
		       (if (and ,@(mapcar (lambda (v) `(typep ,v 'fixnum)) vars))
			   ,(sublis (mapcar #'cons ',lambda-list vars) ',fixnums)
			   (values ,(sublis (mapcar #'cons ',lambda-list vars) ',form)))))))))
  (def-integer-op scheme-quotient (a b) (integer-division #'exact-truncate a b) (values (exact-truncate a b)))
  (def-integer-op scheme-remainder (a b) (integer-division #'rem a b) (rem a b))
  (def-integer-op scheme-modulo (a b) (integer-division #'mod a b) (mod a b))
  (def-integer-op scheme-zerop (a) #-ccl (zerop a) #+ccl (and (zerop a) (not (nan-p a))) (zerop a)))

(defun scheme-plusp (x) (plusp x))
(defun scheme-minusp (x) (minusp x))
(defun scheme-abs (x) (abs x))

;;; Division: two flonums inline; two fixnums, one a multiple of the other,
;;; without the greatest common divisor of a ratio.
(defun generic/ (a b)
  (cond ((and (typep a 'fixnum) (typep b 'fixnum) (/= b 0))
	 (multiple-value-bind (q r) (exact-truncate a b)
	   (if (= r 0) q (/ a b))))
	((and (typep a 'double-float) (typep b '(signed-byte 53)) (/= b 0)) (/ a (coerce b 'double-float)))
	((and (typep a '(signed-byte 53)) (typep b 'double-float)) (/ (coerce a 'double-float) b))
	(t (/ a b))))

(defun scheme/ (a &rest more)
  (cond ((null more) (/ a))
	(t (dolist (b more a) (setq a (generic/ a b))))))

(define-compiler-macro scheme/ (&whole form &rest args)
  (if (and (eq (car form) 'scheme/) (= (length args) 2))
      (let ((x (gensym "A")) (y (gensym "B")) (a (first args)) (b (second args)))
	`(let ((,x ,a) (,y ,b))
	   (if ,(if (eql (flonum-of-constant b) 0d0)
		    'nil			; (/ x 0) is an error
		    (flonum-operands-form x a y b))
	       (/ ,(if (integer-constant-p a) (flonum-of-constant a) x)
		  ,(if (integer-constant-p b) (flonum-of-constant b) y))
	       (values (generic/ ,x ,y)))))
      form))

;;; Comparisons.  CL compares a rational with a float by converting the
;;; float to a rational, which fails for infinities and NaNs; Scheme
;;; says NaN compares false with everything and infinities are beyond
;;; every finite number.

(defmacro flonum-compare (op a b)
  "(OP A B), A and B variables holding flonums, false of a NaN.  CCL 1.13
compiles =, < and <= so that they're true of one (x86's COMISD sets the
flags of both equal and below), and > and >= right, so there it's asked
with those.  Evergreen 0.1 signals an error for one, whatever the traps."
  #-(or ccl egcl) `(,op ,a ,b)
  #+egcl (if (eq op '/=) `(not (compare-flonums '= ,a ,b)) `(compare-flonums ',op ,a ,b))
  #+ccl (ecase op
	  ((> >=) `(,op ,a ,b))
	  (< `(> ,b ,a))
	  (<= `(>= ,b ,a))
	  (= `(and (>= ,a ,b) (>= ,b ,a)))
	  (/= `(not (and (>= ,a ,b) (>= ,b ,a))))))

(defun finite-stand-in (x other)
  "X if finite; for an infinity compared with OTHER, a finite number on
the same side of every finite OTHER."
  (cond ((not (infinite-p x)) x)
	((rationalp other) (if (> x 0) (1+ (abs other)) (- (1+ (abs other)))))
	(t x)))

(declaim (inline compare-flonums))
(defun compare-flonums (op a b)
  "OP of flonums A and B: false of a NaN, asked first, since comparing
one is an error where the caller has invalid operations trap."
  (declare (double-float a b))
  (and (not (nan-p a)) (not (nan-p b))
       (ecase op (= (= a b)) (< (< a b)) (> (> a b)) (<= (<= a b)) (>= (>= a b)))))

(defun compare2 (op a b)
  "Whether OP, a comparison, is true of numbers A and B, in the cases it
isn't compiled inline for."
  (cond ;; a flonum and a fixnum a flonum holds exactly
	((and (typep a 'double-float) (typep b '(signed-byte 53)))
	 (compare-flonums op a (coerce b 'double-float)))
	((and (typep b 'double-float) (typep a '(signed-byte 53)))
	 (compare-flonums op (coerce a 'double-float) b))
	((or (nan-p a) (nan-p b)) nil)
	((and (realp a) (realp b)
	      (or (and (infinite-p a) (rationalp b)) (and (infinite-p b) (rationalp a))))
	 (if (eq op '=)
	     nil
	     (funcall op (finite-stand-in a b) (finite-stand-in b a))))
	(t (funcall op a b))))

(defmacro compare-inline (op a b)
  "(OP A B), A and B variables: fixnums and flonums here, others by COMPARE2."
  `(cond ((and (typep ,a 'fixnum) (typep ,b 'fixnum)) (,op ,a ,b))
	 ((and (typep ,a 'double-float) (typep ,b 'double-float)) (compare-flonums ',op ,a ,b))
	 (t (values (compare2 ',op ,a ,b)))))

(defmacro def-compare (name op)
  `(progn
     (defun ,name (a &optional (b nil b-p) &rest more)
       ;; one argument: true of a number (a real for an ordering), as
       ;; Racket's and Chez's are
       (if (not b-p)
	   (if (,(if (eq op '=) 'numberp 'realp) a) t (error 'type-error :datum a :expected-type 'real))
	   (and (compare-inline ,op a b)
		(loop for (x y) on (cons b more)
		      while y
		      always (compare-inline ,op x y)))))
     ;; Two arguments, both fixnums or both double-floats: CL's own
     ;; comparison, inline (IEEE comparisons are already false for NaN
     ;; and order infinities).  The translator integrates (< a b) as a
     ;; call to this, so this is what Scheme arithmetic tests compile to.
     (define-compiler-macro ,name (&whole form a &optional (b nil b-p) &rest more)
       (if (or more (not b-p))
	   form
	   (let ((x (gensym "A")) (y (gensym "B")))
	     (list 'let (list (list x a) (list y b))
		   (list 'cond
			 (list (list 'and (list 'typep x ''fixnum) (list 'typep y ''fixnum))
			       (list ',op x y))
			 (list (flonum-operands-form x a y b)
			       (list 'flonum-compare ',op
				     (if (integer-constant-p a) (flonum-of-constant a) x)
				     (if (integer-constant-p b) (flonum-of-constant b) y)))
			 (list t (list 'values (list 'compare2 '',op x y))))))))))

(def-compare scheme= =)
(def-compare scheme< <)
(def-compare scheme> >)
(def-compare scheme<= <=)
(def-compare scheme>= >=)

;;; ------------------------------------------------------------------
;;; Parsing (STRING->NUMBER and the reader)

(defun digit-value* (c radix)
  (digit-char-p c radix))

(defun parse-uinteger (s start end radix)
  (when (and (< start end)
	     (loop for i from start below end always (digit-value* (char s i) radix)))
    (parse-integer s :start start :end end :radix radix)))

(defun exponent-marker-p (c)
  (member (char-downcase c) '(#\e #\s #\f #\d #\l)))

(defvar *exact-decimals* nil
  "True while a number is read whose value is to be exact (#e): PARSE-DECIMAL
then makes the exact rational, not a double.")

(#+sbcl sb-ext:defglobal #-sbcl defparameter +exact-powers-of-ten+
    (coerce (loop for k from 0 to 22 collect (float (expt 10 k) 1d0)) 'simple-vector)
  "10^0 to 10^22, each exactly a double.")

(defun parse-decimal (s start end)
  "Digits with optional point and exponent, as an exact rational."
  (let ((i start) (mantissa 0) (scale 0) (digits 0))
    (loop while (and (< i end) (digit-char-p (char s i)))
	  do (setq mantissa (+ (* mantissa 10) (digit-char-p (char s i))))
	     (incf digits) (incf i))
    (when (and (< i end) (char= (char s i) #\.))
      (incf i)
      (loop while (and (< i end) (digit-char-p (char s i)))
	    do (setq mantissa (+ (* mantissa 10) (digit-char-p (char s i))))
	       (incf digits) (decf scale) (incf i)))
    (when (zerop digits) (return-from parse-decimal nil))
    (when (and (< i end) (exponent-marker-p (char s i)))
      (incf i)
      (let ((sign 1))
	(when (and (< i end) (member (char s i) '(#\+ #\-)))
	  (when (char= (char s i) #\-) (setq sign -1))
	  (incf i))
	(let ((e (parse-uinteger s i end 10)))
	  (unless e (return-from parse-decimal nil))
	  (incf scale (* sign e))
	  (setq i end))))
    ;; R6RS mantissa width suffix, |53: accepted and ignored.
    (when (and (< i end) (char= (char s i) #\|))
      (unless (parse-uinteger s (1+ i) end 10) (return-from parse-decimal nil))
      (setq i end))
    (when (= i end)
      ;; An exponent of millions would take minutes to compute exactly:
      ;; far beyond a double's range, the value is taken as infinite or
      ;; 0.0 (so #e1e200000 is not a number here).
      (let ((magnitude (+ scale (floor (* (integer-length mantissa) 0.30103)))))
	(cond ((zerop mantissa) 0)
	      ;; Clinger's fast path: a mantissa a double holds exactly,
	      ;; times or over a power of ten it holds exactly, is one
	      ;; correctly rounded operation, the double the exact value
	      ;; rounds to (and it was a fifth of reading decimals)
	      ((and (not *exact-decimals*) (< mantissa (expt 2 53)) (<= -22 scale 22))
	       (if (minusp scale)
		   (/ (float mantissa 1d0) (svref +exact-powers-of-ten+ (- scale)))
		   (* (float mantissa 1d0) (svref +exact-powers-of-ten+ scale))))
	      ((> magnitude 100000) +inf+)
	      ((< magnitude -100000) 0d0)
	      (t (* mantissa (expt 10 scale))))))))

(defun parse-hex-float (s start end)
  "SRFI 270: hex digits with an optional point, then an optional p and a
decimal exponent of 2 (p may be followed by an R6RS exponent marker),
as an exact rational."
  (let ((i start) (mantissa 0) (scale 0) (digits 0))
    (flet ((hex-digits (fractional)
	     (loop while (and (< i end) (digit-char-p (char s i) 16))
		   do (setq mantissa (+ (* mantissa 16) (digit-char-p (char s i) 16)))
		      (incf digits) (incf i)
		      (when fractional (decf scale 4)))))
      (hex-digits nil)
      (when (and (< i end) (char= (char s i) #\.))
	(incf i)
	(hex-digits t))
      (when (zerop digits) (return-from parse-hex-float nil))
      (when (and (< i end) (char-equal (char s i) #\p))
	(incf i)
	(when (and (< i end) (member (char-downcase (char s i)) '(#\s #\f #\d #\l)))
	  (incf i))
	(let ((sign 1))
	  (when (and (< i end) (member (char s i) '(#\+ #\-)))
	    (when (char= (char s i) #\-) (setq sign -1))
	    (incf i))
	  (let ((e (parse-uinteger s i end 10)))
	    (unless e (return-from parse-hex-float nil))
	    (incf scale (* sign e))
	    (setq i end))))
      (when (and (< i end) (char= (char s i) #\|))
	(unless (parse-uinteger s (1+ i) end 10) (return-from parse-hex-float nil))
	(setq i end))
      (when (= i end)
	(* mantissa (expt 2 scale))))))

(defun parse-ureal (s start end radix)
  "Returns the value and whether it is inexact by default."
  (let ((slash (position #\/ s :start start :end end)))
    (cond ((find #\# s :start start :end end)
	   (parse-hashed-ureal s start end radix))
	  ((and slash (= radix 10) *chez-reader*
		(find-if #'exponent-marker-p s :start (1+ slash) :end end))
	   ;; Chez Scheme's 1/5e4 (its reader only): the exponent scales the ratio
	   (let* ((e (position-if #'exponent-marker-p s :start (1+ slash) :end end))
		  (ratio (parse-ureal s start e radix))
		  (scale (parse-decimal (concatenate 'string "1" (subseq s e end)) 0 (- (1+ end) e))))
	     (and ratio scale (values (* ratio scale) t))))
	  (slash
	   (let ((n (parse-uinteger s start slash radix))
		 (d (parse-uinteger s (1+ slash) end radix)))
	     (and n d (not (zerop d)) (values (/ n d) nil))))
	  ((parse-uinteger s start end radix)
	   (values (parse-uinteger s start end radix) nil))
	  ((and (= radix 10)
		(find-if (lambda (c) (or (char= c #\.) (exponent-marker-p c))) s :start start :end end))
	   (let ((v (parse-decimal s start end)))
	     (and v (values v t))))
	  ((and (= radix 16)
		(find-if (lambda (c) (or (char= c #\.) (char-equal c #\p))) s :start start :end end))
	   (let ((v (parse-hex-float s start end)))
	     (and v (values v t))))
	  ((and (< radix 10) *chez-reader*
		(find-if (lambda (c) (or (char= c #\.) (char-equal c #\e))) s :start start :end end))
	   (let ((v (parse-radix-float s start end radix)))
	     (and v (values v t)))))))

(defun parse-hashed-ureal (s start end radix)
  "R4RS's 98##: a # for each unknown trailing digit, read as 0, which
makes the number inexact.  A #'s only followers in its part (before a /
or exponent) are #'s and a point.  0/0# is +nan.0; a denominator of 0
written without a # is no number."
  (let ((slash (position #\/ s :start start :end end)))
    (flet ((valid-part-p (a b)
	     (let ((seen-digit nil) (seen-hash nil))
	       (loop for i from a below b
		     for c = (char s i)
		     do (cond ((and (= radix 10) (exponent-marker-p c)) (return))
			      ((char= c #\#)
			       (unless seen-digit (return-from valid-part-p nil))
			       (setq seen-hash t))
			      ((digit-char-p c radix)
			       (when seen-hash (return-from valid-part-p nil))
			       (setq seen-digit t))))
	       t))
	   (plain (a b) (substitute #\0 #\# (subseq s a b))))
      (if slash
	  (when (and (valid-part-p start slash) (valid-part-p (1+ slash) end))
	    (let* ((n (parse-ureal (plain start slash) 0 (- slash start) radix))
		   (dtext (plain (1+ slash) end))
		   (d (parse-uinteger dtext 0 (length dtext) radix)))
	      (cond ((null n) nil)
		    ((and d (zerop d))
		     (and (find #\# s :start (1+ slash) :end end)
			  (values (if (zerop n) +nan+ +inf+) t)))
		    (t (let ((v (parse-ureal (concatenate 'string (plain start (1+ slash)) dtext)
					     0 (+ (- slash start) 1 (length dtext)) radix)))
			 (and v (values v t)))))))
	  (when (valid-part-p start end)
	    (let ((v (parse-ureal (plain start end) 0 (- end start) radix)))
	      (and v (values v t))))))))

(defun parse-radix-float (s start end radix)
  "Chez Scheme's (in its reader, *CHEZ-READER*) #b1.01e11: digits with a point and an exponent, both in
RADIX (below 10), as an exact rational; or NIL."
  (let* ((e (position-if (lambda (c) (char-equal c #\e)) s :start start :end end))
	 (mantissa-end (or e end))
	 (point (position #\. s :start start :end mantissa-end))
	 (whole (if point
		    (concatenate 'string (subseq s start point) (subseq s (1+ point) mantissa-end))
		    (subseq s start mantissa-end)))
	 (fraction-digits (if point (- mantissa-end point 1) 0)))
    (when (and (plusp (length whole))
	       (every (lambda (c) (digit-char-p c radix)) whole))
      (let ((exponent (if e
			  (let* ((i (1+ e))
				 (sign (if (and (< i end) (member (char s i) '(#\+ #\-)))
					   (prog1 (if (char= (char s i) #\-) -1 1) (incf i))
					   1))
				 (n (parse-uinteger s i end radix)))
			    (and n (* sign n)))
			  0)))
	(when exponent
	  (* (parse-integer whole :radix radix)
	     (expt radix (- exponent fraction-digits))))))))

(defun parse-real (s start end radix)
  "Returns value and inexact-by-default-p, or NIL."
  (when (>= start end) (return-from parse-real nil))
  (flet ((is (text) (string-equal s text :start1 start :end1 end)))
    (cond ((is "+inf.0") (values +inf+ t :special))
	  ((is "-inf.0") (values -inf+ t :special))
	  ((or (is "+nan.0") (is "-nan.0")) (values +nan+ t :special))
	  (t
	   (let ((sign 1) (i start))
	     (when (member (char s i) '(#\+ #\-))
	       (when (char= (char s i) #\-) (setq sign -1))
	       (incf i))
	     (multiple-value-bind (v inexact) (parse-ureal s i end radix)
	       (cond ((null v) nil)
		     ;; -0.0 is its own number (R6RS 3.6)
		     ((and inexact (zerop v) (= sign -1)) (values -0d0 t))
		     (t (values (* sign v) inexact)))))))))

(defun apply-exactness (value inexact-default exactness)
  (when (eql value -0d0)
    (return-from apply-exactness (if (eq exactness :exact) 0 -0d0)))
  (case exactness
    (:exact (if (and (floatp value) (or (nan-p value) (infinite-p value)))
		(return-from apply-exactness nil)
		(exact value)))
    (:inexact (inexact value))
    (t (if inexact-default (inexact value) value))))

(defun exponent-sign-p (s start i)
  "Does the sign at I follow an exponent marker: a decimal one after a
digit, or SRFI 270's p (perhaps then an R6RS marker) after a hex digit
or point?"
  (flet ((at (j) (and (>= j start) (char s j))))
    (let ((a (at (- i 1))) (b (at (- i 2))) (c (at (- i 3))))
      (or (and a b (exponent-marker-p a) (digit-char-p b))
	  (and a b (char-equal a #\p) (or (digit-char-p b 16) (char= b #\.)))
	  (and a b c (member (char-downcase a) '(#\s #\f #\d #\l)) (char-equal b #\p)
	       (or (digit-char-p c 16) (char= c #\.)))))))

(defun imaginary-split (s start end)
  "For text ending in i: the index of the sign starting the imaginary
part, or NIL.  The sign can't be the first character of a real part or
follow an exponent marker."
  (loop for i from (1- end) downto start
	for c = (char s i)
	when (and (member c '(#\+ #\-))
		  (or (= i start)
		      (not (exponent-sign-p s start i))))
	  return i))

(defun parse-complex (s start end radix exactness)
  (flet ((real-part* (a b)
	   (multiple-value-bind (v inexact) (parse-real s a b radix)
	     (and v (apply-exactness v inexact exactness))))
	 (imag (a b)
	   ;; text from a sign up to (not including) the i
	   (if (= (- b a) 1)
	       (apply-exactness (if (char= (char s a) #\-) -1 1) nil exactness)
	       (multiple-value-bind (v inexact) (parse-real s a b radix)
		 (and v (apply-exactness v inexact exactness))))))
    (cond
      ((and (> end start) (char-equal (char s (1- end)) #\i))
       (let ((split (imaginary-split s start (1- end))))
	 (when split
	   (let ((im (imag split (1- end)))
		 (re (if (= split start) 0 (real-part* start split))))
	     (and re im (if (and (rationalp im) (zerop im)) re (complex re im)))))))
      ((position #\@ s :start start :end end)
       (let* ((at (position #\@ s :start start :end end))
	      (mag (real-part* start at))
	      (ang (real-part* (1+ at) end)))
	 (and mag ang
	      (if (eql ang 0) mag
		  (let ((z (* mag (cis (arg ang)))))
		    (dbl z))))))
      (t (real-part* start end)))))

(defun parse-plain-decimal (string)
  "STRING's number if it is [+-]digits[.digits][e[+-]digits] (at least one
digit before the exponent) and simply read: an integer, or a decimal
Clinger's fast path reads (see PARSE-DECIMAL).  NIL for anything else,
which PARSE-SCHEME-NUMBER then reads: one pass over the text, where that
makes several (reading data files of decimals, the reader's time)."
  (declare (optimize speed))
  (when (simple-string-p string)
    (let* ((s string) (n (length s)) (i 0) (sign 1) (mantissa 0) (digits 0) (scale 0)
	   (inexact nil))
      (declare (simple-string s) (fixnum n i sign digits scale)
	       (type (integer 0 #.(expt 10 19)) mantissa))
      (flet ((digit (j) (let ((c (char-code (schar s j)))) (and (<= 48 c 57) (- c 48)))))
	(when (and (< i n) (member (schar s i) '(#\+ #\-)))
	  (when (char= (schar s i) #\-) (setq sign -1))
	  (incf i))
	(loop while (< i n)
	      do (let ((d (digit i)))
		   (unless d (return))
		   (when (> digits 17) (return-from parse-plain-decimal nil))
		   (setq mantissa (+ (* mantissa 10) d)) (incf digits) (incf i)))
	(when (and (< i n) (char= (schar s i) #\.))
	  (setq inexact t)
	  (incf i)
	  (loop while (< i n)
		do (let ((d (digit i)))
		     (unless d (return))
		     (when (> digits 17) (return-from parse-plain-decimal nil))
		     (setq mantissa (+ (* mantissa 10) d)) (incf digits) (decf scale) (incf i))))
	(when (zerop digits) (return-from parse-plain-decimal nil))
	(when (and (< i n) (char-equal (schar s i) #\e))
	  (setq inexact t)
	  (incf i)
	  (let ((esign 1) (e 0) (edigits 0))
	    (declare (fixnum esign e edigits))
	    (when (and (< i n) (member (schar s i) '(#\+ #\-)))
	      (when (char= (schar s i) #\-) (setq esign -1))
	      (incf i))
	    (loop while (< i n)
		  do (let ((d (digit i)))
		       (unless d (return))
		       (when (> edigits 4) (return-from parse-plain-decimal nil))
		       (setq e (+ (* e 10) d)) (incf edigits) (incf i)))
	    (when (zerop edigits) (return-from parse-plain-decimal nil))
	    (incf scale (* esign e))))
	(cond ((< i n) nil)
	      ((not inexact) (* sign mantissa))
	      ((zerop mantissa) (if (= sign -1) -0d0 0d0))
	      ((and (< mantissa (expt 2 53)) (<= -22 scale 22))
	       (let ((m (float mantissa 1d0)))
		 (* sign (if (minusp scale)
			     (/ m (the double-float (svref +exact-powers-of-ten+ (- scale))))
			     (* m (the double-float (svref +exact-powers-of-ten+ scale)))))))
	      (t nil))))))

(defun parse-scheme-number (string &optional (radix 10))
  "The number STRING denotes, or NIL (STRING->NUMBER)."
  ;; Number syntax is ASCII: CL's DIGIT-CHAR-P would take Unicode's
  ;; other digits (٦, ...), which are no number's
  (when (find-if (lambda (c) (>= (char-code c) 128)) string)
    (return-from parse-scheme-number nil))
  (let ((start 0) (end (length string)) (exactness nil) (radix radix) (radix-prefix nil))
    (loop while (and (< (1+ start) end) (char= (char string start) #\#))
	  do (case (char-downcase (char string (1+ start)))
	       ((#\x #\b #\o #\d)
		;; one radix prefix at most
		(when radix-prefix (return-from parse-scheme-number nil))
		(setq radix-prefix t
		      radix (ecase (char-downcase (char string (1+ start)))
			      (#\x 16) (#\b 2) (#\o 8) (#\d 10))))
	       ;; Chez Scheme's #32r: radix 32
	       ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
		(let* ((r (position-if-not #'digit-char-p string :start (1+ start)))
		       (n (and r (char-equal (char string r) #\r)
			       (parse-integer string :start (1+ start) :end r))))
		  (when (or radix-prefix (null n) (not (<= 2 n 36)))
		    (return-from parse-scheme-number nil))
		  (setq radix-prefix t radix n)
		  (setq start (- r 1))))
	       (#\e (if exactness (return-from parse-scheme-number nil) (setq exactness :exact)))
	       (#\i (if exactness (return-from parse-scheme-number nil) (setq exactness :inexact)))
	       (t (return-from parse-scheme-number nil)))
	     (incf start 2))
    (when (find #\_ string :start start)
      (setq string (remove-digit-underscores string start radix))
      (unless string (return-from parse-scheme-number nil))
      (setq end (length string)))
    (let ((*exact-decimals* (eq exactness :exact)))
      (ignore-errors (parse-complex string start end radix exactness)))))

(defun remove-digit-underscores (string start radix)
  "SRFI 169: STRING without its underscores, each of which must be
between two digits of RADIX; else NIL."
  (loop for i from start below (length string)
	when (and (char= (char string i) #\_)
		  (not (and (> i start) (< (1+ i) (length string))
			    (digit-char-p (char string (1- i)) radix)
			    (digit-char-p (char string (1+ i)) radix))))
	  do (return-from remove-digit-underscores nil))
  (remove #\_ string :start start))

;;; ------------------------------------------------------------------
;;; Printing (NUMBER->STRING and the writer)

(defvar *chez-flonum-string* nil
  "A function of a flonum, a radix and whether an exponent has its sign,
that writes the flonum as Chez does (src/chez/host.lisp sets it): 1e10.")

(defun format-real (x radix)
  (cond ((rationalp x)
	 (let ((s (let ((*print-base* radix) (*print-radix* nil)) (princ-to-string x))))
	   ;; Chez Scheme's digits past 9 are capitals: (number->string 255 16) is "FF"
	   (if *chez-reader* s (string-downcase s))))
	((nan-p x) "+nan.0")
	((infinite-p x) (if (> x 0) "+inf.0" "-inf.0"))
	((and *chez-reader* *chez-flonum-string* (floatp x)) (funcall *chez-flonum-string* x radix nil))
	(t (let ((*read-default-float-format* 'double-float))
	     (let ((s (prin1-to-string (coerce x 'double-float))))
	       ;; CL writes 1.0e10 as "1.0e10", 1.0e-5 as "1.0e-5" and
	       ;; 123.0 as "123.0", all valid Scheme.
	       s)))))

(defun format-scheme-number (x &optional (radix 10))
  (if (complexp x)
      (let ((re (realpart x)) (im (imagpart x)))
	(format nil "~A~A~Ai"
		(if (and (rationalp re) (zerop re)) "" (format-real re radix))
		;; -0.0's sign is its own: 2.0-0.0i, not 2.0+-0.0i
		(if (or (nan-p im) (infinite-p im) (if (floatp im) (minusp (float-sign im)) (minusp im))) "" "+")
		(format-real im radix)))
      (format-real x radix)))
