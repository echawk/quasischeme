#lang racket/base
;; Run Racket modules' own tests: each argument is a file, or FILE:SUBMODULE,
;; or FILE!PROCEDURE, which is called, or +DIRECTORY, one of collections.
(require "timing.rkt")
(define-values (roots tests)
  (for/fold ([roots '()] [tests '()] #:result (values (reverse roots) (reverse tests)))
            ([a (current-command-line-arguments)])
    (if (regexp-match? #rx"^[+]" a)
        (values (cons (path->complete-path (substring a 1)) roots) tests)
        (values roots (cons a tests)))))
(current-library-collection-paths (append (current-library-collection-paths) roots))
(define runs
  (for/list ([a tests])
    (define m (regexp-match #rx"^(.*)([:!])([a-z-]+)$" a))
    (define file (path->complete-path (if m (cadr m) a)))
    (cond [(not m) (cons file #f)]
          [(equal? (caddr m) ":") (cons `(submod ,file ,(string->symbol (cadddr m))) #f)]
          [else (cons file (string->symbol (cadddr m)))])))
(for ([r runs]) (dynamic-require (car r) (void)))
(mark! 'load)
(for ([r runs])
  (define v (dynamic-require (car r) (cdr r)))
  (when (cdr r) (v)))
(mark! 'run)
