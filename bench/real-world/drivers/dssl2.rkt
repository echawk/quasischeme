#lang racket/base
;; DSSL2, a language like Python for a course on data structures: its test
;; programs, each a module in #lang dssl2.
(require "timing.rkt" racket/runtime-path file/glob racket/path racket/port racket/string)
(define root (path->complete-path "roots"))
(current-library-collection-paths (append (current-library-collection-paths) (list root)))
(define dssl-print (dynamic-require 'dssl2/private/printer 'dssl-print))
(mark! 'load)
(define failed 0)
(define tests (sort (map path->string (glob "roots/dssl2/test/dssl2/*.rkt")) string<?))
(for ([f tests]
      #:unless (regexp-match? #rx"-slow|csv.rkt$" f)) ; csv needs DrRacket's teachpacks
  (define fails? (regexp-match? #rx"-fail(-[a-z]+)*[.]rkt$" f))
  (define out (open-output-string))
  (define result
    (with-handlers ([exn:fail? (lambda (x) (if fails? "fails, as it should" (exn-message x)))])
      (parameterize ([global-port-print-handler dssl-print]
                     [current-directory (find-system-path 'temp-dir)]
                     [current-output-port out])
        (dynamic-require (string->path f) #f)
        (if fails? "should have failed" "passed"))))
  (unless (member result '("passed" "fails, as it should")) (set! failed (+ failed 1)))
  (printf "~a: ~a ~s\n" (file-name-from-path f) result (get-output-string out)))
(printf "~a failed\n" failed)
(mark! 'run)
