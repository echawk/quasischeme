(define-library (rl)
  (import (scheme base))
  (export fib2 tick)
  (begin
    (define n 0)
    (define (tick) (set! n (+ n 1)) n)
    (define (fib2 n) (if (< n 2) n (+ (fib2 (- n 1)) (fib2 (- n 2)))))))
