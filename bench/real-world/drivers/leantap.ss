;; alphaleanTAP: a theorem prover for first-order logic on nominal miniKanren,
;; proving Pelletier's problems (its own test.scm).
(define t0 (current-time (quote time-monotonic)))
(define (mark! what)
  (let ([d (time-difference (current-time (quote time-monotonic)) t0)])
    (fprintf (current-error-port) "@@ ~a ~a\n" what
      (exact->inexact (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1000000)))))
  (set! t0 (current-time (quote time-monotonic))))
(load "test.scm")
(mark! 'run)
