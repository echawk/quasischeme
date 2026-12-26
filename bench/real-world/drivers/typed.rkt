#lang racket/base
;; Typed Racket checks and expands modules of the math library, whose
;; compiled dependencies it finds: arrays, matrices, special functions.
(require "timing.rkt" syntax/modread (only-in file/sha1 sha1))
(define dir
  (let-values ([(base name dir?) (split-path (collection-file-path "base.rkt" "math"))]) base))
(define files
  '("private/array/typed-array-fold.rkt" "private/array/typed-array-transform.rkt"
    "private/array/typed-array-indexing.rkt" "private/matrix/matrix-solve.rkt"
    "private/functions/gamma.rkt" "private/functions/lambert.rkt"
    "private/statistics/statistics-utils.rkt"))
(dynamic-require 'typed/racket/base #f)
(define ns (make-base-namespace))
(define (module-of file)
  (define path (build-path dir file))
  (call-with-input-file path
    (lambda (in)
      (port-count-lines! in)
      (with-module-reading-parameterization (lambda () (read-syntax path in))))))
(mark! 'load)
(define (count x) (if (pair? x) (+ 1 (count (car x)) (count (cdr x))) 0))
(for ([file files])
  (define path (build-path dir file))
  (define-values (base name dir?) (split-path path))
  (define e
    (parameterize ([current-namespace ns]
                   [current-load-relative-directory base]
                   [current-module-declare-name (make-resolved-module-path path)])
      (expand (namespace-syntax-introduce (module-of file)))))
  (printf "~a ~a\n" file (count (syntax->datum e))))
(mark! 'run)
