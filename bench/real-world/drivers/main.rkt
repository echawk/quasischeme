#lang racket/base
;; Run a Racket script with its arguments, timed apart from loading it, and
;; then print the files it wrote, those after "--".
(require "timing.rkt" racket/port racket/list)
(define args (vector->list (current-command-line-arguments)))
(define-values (command files) (splitf-at args (lambda (a) (not (equal? a "--")))))
(define script (path->complete-path (car command)))
(dynamic-require script (void))
(mark! 'load)
(parameterize ([current-command-line-arguments (list->vector (cdr command))])
  (dynamic-require script #f))
(mark! 'run)
(for ([f (if (null? files) '() (cdr files))])
  (call-with-input-file f (lambda (in) (copy-port in (current-output-port)))))
