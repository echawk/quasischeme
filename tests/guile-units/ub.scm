;; a macro that calls a procedure of the file as it expands: Guile's
;; compile-file needs eval-when for it, primitive-load doesn't
(define-module (ub) #:export (table) #:use-module (ua))
(define (squares n) (map (lambda (i) (* i i)) (iota n)))
(define-syntax table-of (lambda (x) (syntax-case x () ((_ n) #`(quote #,(datum->syntax x (squares (syntax->datum #'n))))))))
(define table (table-of 5))
