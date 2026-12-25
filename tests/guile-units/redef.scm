;; A script whose definitions change as it runs: compiled form by form.
(define (f) 1)
(define (g) (f))
(display (g))
(eval '(define (f) 2) (current-module))
(display (g))
(module-define! (current-module) 'f (lambda () 3))
(display (g))
(newline)
