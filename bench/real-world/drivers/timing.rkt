#lang racket/base
;; (mark! 'load), (mark! 'run): milliseconds since the last mark, on standard error
(provide mark!)
(define t0 (current-inexact-milliseconds))
(define (mark! what)
  (eprintf "@@ ~a ~a\n" what (- (current-inexact-milliseconds) t0))
  (set! t0 (current-inexact-milliseconds)))
