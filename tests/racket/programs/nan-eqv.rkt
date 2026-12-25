#lang racket/base
;; every NaN is eqv? to every other, whatever its sign bit
(define a (/ 0. 0.))
(define b +nan.0)
(define c (- a))
(define e (make-hash (list (cons a 1))))
(define v (make-hasheqv (list (cons a 2))))
(writeln (list (eqv? a b) (eqv? a c) (eqv? b c) (equal? (list a) (list c)) (equal? (vector b) (vector c))
               (length (memv a (list 1 b))) (length (member c (list 1 b))) (pair? (assv c (list (list a))))
               (case a [(+nan.0) 'yes] [else 'no]) (case c [(1 2.5 +nan.0) 'yes] [else 'no])))
(writeln (list (hash-ref e b 0) (hash-ref e c 0) (hash-ref v b 0) (hash-ref v c 0)
               (hash-ref (hash (list a) 3) (list c) 0) (hash-ref (hasheqv a 4) c 0)
               (eqv? 0. -0.) (eqv? a 1.) (= a a)))
