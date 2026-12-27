;;; Procedures of a file that the optimizer copies for flonums and complex
;;; numbers, called with those and with others, from here and through the
;;; module (src/cptypes.lisp); tests made of or and and, with Emacs Lisp's
;;; nil among them; case on many keys.  kinds.out is what Guile prints.
(define (try th) (catch #t th (lambda (k . r) k)))
(define-syntax t (syntax-rules () ((_ e) (try (lambda () e)))))
(define-syntax show (syntax-rules () ((_ e ...) (begin (write (list (t e) ...)) (newline)))))
(define (fib n) (if (< n 2.) n (+ (fib (- n 1.)) (fib (- n 2.)))))
(define (twice x) (fib (* 2 x)))
(define (id x) x)
(show (fib 10.) (fib 10) (fib 11/2) (fib 'a) (twice 4) (twice 4.) (twice "x") (map fib '(1 2 3. 4)))
(show ((module-ref (current-module) 'fib) 9.) ((module-ref (current-module) 'fib) 9) (apply fib '(8.)))
;; complex numbers, from a procedure with no argument at the top
(define (steps z0 step z)
  (let ((z0 (+ z0 (* z step))))
    (let loop ((z z0) (c 0))
      (if (= c 20) c
          (let ((a (real-part z)) (b (imag-part z)))
            (if (> (+ (* a a) (* b b)) 16.) c (loop (+ (* z z) z0) (+ c 1))))))))
(define (row y n) (let lp ((x 0) (acc '())) (if (= x n) (reverse acc) (lp (+ x 1) (cons (steps -1.0-0.5i 0.05 (make-rectangular (exact->inexact x) (exact->inexact y))) acc)))))
(define (rows) (list (row 0 12) (row 3 12)))
(show (rows) (row 1 5) (steps 0 0 0) (steps 1 1 1) (steps 1.5 1 2) (steps 'a 0. 0.) (steps -1.0-0.5i 0.05 2))
(show (make-rectangular 1 2) (make-rectangular 1 0) (make-rectangular 1. 0) (make-rectangular 1. 0.) (make-rectangular 'a 1.) (make-rectangular 1. 1+i))
(show (real-part 1+2i) (imag-part 1+2i) (real-part 3) (imag-part 3) (imag-part 3.) (magnitude 3+4i) (magnitude -5) (real-part 'a) (magnitude "x"))
(show (floor 2.5) (round 2.5) (round 7/2) (truncate -2.5) (ceiling 1/2) (floor 'a) (even? 4) (odd? 4) (even? 4.) (even? 1.5) (exact? 1/2) (exact? 'a) (real? 1+i) (rational? +inf.0) (exact-integer? 1.))
(show (char->integer #\a) (char->integer 1) (char-upcase #\ß) (char-downcase #\Σ) (char-upcase 1) (vector) (vector 1 2) (vector-length (make-vector 3)) (make-vector 2 'x) (make-vector -1))
;; tests
(define (kind x) (cond ((or (number? x) (string? x)) 'a) ((or (memq x '(b c)) (assq x '((d . 1)))) 'b) ((and (pair? x) (or (null? (cdr x)) (cadr x))) 'c) (else 'd)))
(show (map kind (list 1 "s" 'b 'd '(1) '(1 #f) '(1 2) (list 1 #nil) #nil #f '())))
(define (any a b) (or a b))
(define (test a b) (if (or a b) 'yes 'no))
(define (test3 a b c) (if (let ((x a)) (if x x (begin (set! x b) (or x c)))) 'yes 'no))
(show (any #nil 1) (any 1 2) (any #f #nil) (test #nil #f) (test #f #nil) (test #nil 2) (test '() #f) (test3 #nil #nil #f) (test3 #f #f 3) (test3 #f #nil #nil))
(define (letter c) (case c ((#\a #\b #\c #\d #\e #\f #\g #\h #\i #\j #\k #\l #\m #\n) 'low) ((#\1 #\2) 'digit) ((1 2 3 4 5 6 7 8 9 10 11 12 13 14) 'n) ((x y) 'sym) (else 'other)))
(show (map letter (list #\a #\n #\z #\1 14 15 'x 'z 1. "a" #nil '())))
(show (memv 3 '(1 2 3 4 5 6 7 8 9 10 11 12 13 14)) (memv 'q '(1 2 3 4 5 6 7 8 9 10 11 12 13 14)) (memv 1.5 '(1 1.5 2)) (memq 'c '(a b c d)) (memv 1 (cons 0 #nil)) (assv 2.5 '((1 . a) (2.5 . b))))
;; before its definition
(define (later x) (+ x late))
(show (later 1))
(define late 41)
(show (later 1))
