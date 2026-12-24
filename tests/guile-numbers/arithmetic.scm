;;; Arithmetic on every kind of real, alone, beside another and in
;;; expressions the compiler makes twice, for flonums and for anything
;;; (src/cptypes.lisp).  arithmetic.out is what Guile 3.0.9 prints.
(define (try th) (catch #t th (lambda (k . r) k)))
(define-syntax t (syntax-rules () ((_ e) (try (lambda () e)))))
(define v (vector 0 0.0 -0.0 1 -1 1.5 -2.5 1/2 'a +inf.0 +nan.0 1e-310 most-negative-fixnum (expt 10 30) 4 2.25))
(define (one x) (list (t (abs x)) (t (sqrt x)) (t (exact->inexact x)) (t (1+ x)) (t (1- x)) (t (positive? x)) (t (negative? x)) (t (zero? x)) (t (- x))))
(define (two x y) (list (t (- x y)) (t (/ x y)) (t (< x y)) (t (>= x y)) (t (= x y)) (t (+ (* 2.0 x) (* x y))) (t (< (- (* x x) (* 1.5 y)) 3.0))
  (t (let* ((a (* x 1.5)) (b (- a y)) (c (/ b 2.0))) (+ (* a b) (abs c))))))
(do ((i 0 (+ i 1))) ((= i (vector-length v)))
  (write (one (vector-ref v i))) (newline)
  (do ((j 0 (+ j 1))) ((= j (vector-length v))) (write (two (vector-ref v i) (vector-ref v j))) (newline)))
(define (loop z c n) (let lp ((zr z) (zi 0.0) (n n)) (let ((a (* zr zr)) (b (* zi zi))) (if (or (= n 0) (> (+ a b) 16.0)) (list zr zi n) (lp (+ (- a b) c) (* 2 zr zi) (- n 1))))))
(write (list (loop 0.1 0.2 10) (loop 1 1/4 10) (loop 3 2.0 5) (loop 0 0 3)))
(newline)
