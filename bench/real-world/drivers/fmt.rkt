#lang racket/base
;; fmt, a formatter of Racket code: its own benchmark files, each checked
;; against the output kept beside it.  Arguments: a directory of
;; collections, then the files.
(require "timing.rkt" racket/file)
(define args (vector->list (current-command-line-arguments)))
(current-library-collection-paths
 (append (current-library-collection-paths) (list (path->complete-path (car args)))))
(define program-format (dynamic-require 'fmt 'program-format))
(mark! 'load)
(for ([f (cdr args)])
  (define out (program-format (file->string f)))
  (printf "~a: ~a characters, ~a\n" f (string-length out)
          (if (equal? (string-append out "\n") (file->string (string-append f ".out"))) "as expected" "DIFFERENT")))
(mark! 'run)
