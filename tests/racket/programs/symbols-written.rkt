#lang racket/base
;; Racket's bars round a symbol: only where it would read as something else
(define l (list '|10pt| '|2htdp/image| '#%module-begin '|1+| '|+1a| '|1e| '|1/2x| '|1/2| '|-| '|...| '|.| '|1e3| '|#foo| '|#f| 'a.b
                '|1i| '|1d3| '|1#| '|#%| '|#| '|+inf.0| '|+inf.x| '|1_000| '|1.2.3| '|--1| '|1-| '|+i| '|-i5| '|1e+| '|1x3| '|.5a| '|.5|
                '|1t3| '|at3| '|+5e| '|| '|a b| '|(| '|a;b| 'λ 'Abc '|{| '|a#b| '|'a| (string->symbol "1|2") (string->symbol "a\\b|c")))
(for ([x l]) (write x) (newline))
(print l) (newline)
(for ([x l]) (unless (eq? x (read (open-input-string (format "~s" x)))) (printf "~a reads as another\n" x)))
