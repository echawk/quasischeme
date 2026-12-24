;; faster-miniKanren's own tests: quines, type inference and program synthesis
;; by relational interpreters.
(define t0 (current-time (quote time-monotonic)))
(define (mark! what)
  (let ([d (time-difference (current-time (quote time-monotonic)) t0)])
    (fprintf (current-error-port) "@@ ~a ~a\n" what
      (exact->inexact (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1000000)))))
  (set! t0 (current-time (quote time-monotonic))))
(load "mk-vicare.scm")
(load "mk.scm")
(mark! 'load)
(load "test-all.scm")
(mark! 'run)
