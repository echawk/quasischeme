;; A chess engine: the best first move, by alpha-beta to depth 5, at the start and
;; in a middle game.  (Its table of positions is hashed with random numbers, seeded
;; by the time; the moves chosen don't depend on them.)
(define t0 (current-time (quote time-monotonic)))
(define (mark! what)
  (let ([d (time-difference (current-time (quote time-monotonic)) t0)])
    (fprintf (current-error-port) "@@ ~a ~a\n" what
      (exact->inexact (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1000000)))))
  (set! t0 (current-time (quote time-monotonic))))
(load "chess-engine.ss")
(mark! 'load)
(define (go s depth)
  (call-with-values
    (lambda () (choose-best-move depth (get-possible-moves s) s #f))
    (lambda (best . rest) (printf "~a\n" (move->algebraic (car (cadr best)))))))
(go (get-starting-board-state) 5)
(go (fen->state "r1bq3r/ppp2kpp/2n5/2b1p3/8/P1P2N2/1PP2PPP/R1BQK2R w KQ - 0 9") 5)
(mark! 'run)
