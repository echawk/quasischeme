#lang racket/base
;; Rhombus, a language with a conventional syntax on Racket's macros: test
;; files of its own, each a module of checks, which prints what fails.
;; Arguments: a directory of collections, then names of tests.
(require "timing.rkt" racket/string)
(define args (vector->list (current-command-line-arguments)))
(define root (path->complete-path (car args)))
(current-library-collection-paths
 (append (current-library-collection-paths)
         (for/list ([d '("rhombus-lib" "enforest-lib" "shrubbery-lib" "roots")]) (build-path root d))))
(dynamic-require 'rhombus #f)
(dynamic-require '(submod rhombus configure-runtime) #f)
(mark! 'load)
(for ([t (cdr args)])
  (define out (open-output-string))
  (define file (build-path root "rhombus/rhombus/tests" (string-append t ".rhm")))
  (define result
    (with-handlers ([exn:fail? (lambda (x) (car (string-split (exn-message x) "\n")))])
      (parameterize ([current-output-port out] [current-error-port out])
        (dynamic-require file #f)
        (when (module-declared? `(submod ,file test) #t) (dynamic-require `(submod ,file test) #f)))
      "done"))
  (printf "~a: ~a ~s\n" t result (get-output-string out)))
(mark! 'run)
