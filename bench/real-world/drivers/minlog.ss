;; Minlog, a proof assistant: load it, then check the example files named.
(define t0 (current-time (quote time-monotonic)))
(define (mark! what)
  (let ([d (time-difference (current-time (quote time-monotonic)) t0)])
    (fprintf (current-error-port) "@@ ~a ~a\n" what
      (exact->inexact (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1000000)))))
  (set! t0 (current-time (quote time-monotonic))))
(define examples (command-line-arguments))
(load "init.scm")
(mark! 'load)
(for-each load examples)
(mark! 'run)
