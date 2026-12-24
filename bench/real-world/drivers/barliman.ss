;; Barliman's relational interpreter for a subset of Scheme: whether a
;; proof checker, run backwards, finds the proofs (its test-proofo.scm).
(define t0 (current-time (quote time-monotonic)))
(define (mark! what)
  (let ([d (time-difference (current-time (quote time-monotonic)) t0)])
    (fprintf (current-error-port) "@@ ~a ~a\n" what
      (exact->inexact (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1000000)))))
  (set! t0 (current-time (quote time-monotonic))))
(load "chez-load-interp.scm")
(mark! 'load)
(load "test-proofo.scm")
(mark! 'run)
