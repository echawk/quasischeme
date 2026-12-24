;; dataframe: a made-up field survey of 20,000 rows, changed, filtered,
;; sorted, grouped, joined and reshaped.  Run after its own tests.
(import (chezscheme) (dataframe))
(define t0 (real-time))
(define (mark! what)
  (fprintf (console-error-port) "@@ ~a ~a\n" what (- (real-time) t0))
  (set! t0 (real-time)))
(define rows 20000)
(define (column f) (map f (iota rows)))
(define seed 42)
(define (rnd n) (set! seed (modulo (+ (* seed 1103515245) 12345) 2147483648)) (modulo (quotient seed 65536) n))
(define-syntax columns
  (syntax-rules () [(_ (name values) ...) (make-dataframe (list (make-series 'name values) ...))]))
(define survey
  (columns
    (site (column (lambda (i) (string->symbol (format "s~a" (rnd 40))))))
    (year (column (lambda (i) (+ 1990 (rnd 30)))))
    (adults (column (lambda (i) (rnd 500))))
    (young (column (lambda (i) (rnd 900))))))
(define sites
  (columns
    (site (map (lambda (i) (string->symbol (format "s~a" i))) (iota 40)))
    (area (map (lambda (i) (+ 10 (* 3 i))) (iota 40)))))
(define (total df name) (apply + ($ df name)))
(define result
  (-> survey
      (dataframe-modify* (all (adults young) (+ adults young)))
      (dataframe-filter* (adults) (> adults 50))
      (dataframe-left-join sites '(site))
      (dataframe-aggregate* (site year) (all (all) (apply + all)) (area (area) (car area)))
      (dataframe-modify* (density (all area) (/ all area)))
      (dataframe-sort* (> density) (< year))))
(printf "~a ~a\n" (dataframe-dim result) (total result 'density))
(dataframe-display (dataframe-head result 12))
(define wide (dataframe-stack survey '(adults young) 'stage 'count))
(printf "~a ~a\n" (dataframe-dim wide) (total wide 'count))
(printf "~a\n" (length (dataframe-split wide 'site 'stage)))
(mark! 'run)
