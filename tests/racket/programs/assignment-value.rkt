#lang racket/base
;; An assignment's value is #<void>, wherever the variable is kept: one
;; that a continuation may see is in a box (DSSL2's fields).
(define (test a f)
  (define x #f)
  (define-syntax-rule (value e) (let-values ([(v) (let () e)]) v))
  (define (one v) (value (set! x (f v))))
  (define (two v) (if (f v) (set! x (f v)) (set! x 3)))
  (list (one 1) (two 2) x))
(test 1 values)
(test 1 (lambda (x) (call/cc (lambda (k) (k x)))))
