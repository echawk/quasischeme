;; Every solution of a reader of Essentials of Programming Languages: the
;; book's interpreters, checkers and CPS converters, in #lang eopl and
;; racket, and what they print; their tests are rackunit's.
#lang racket/base
(require racket/file racket/path racket/string racket/port "timing.rkt")
(define files
  (sort (for/list ([f (in-directory "solutions")] #:when (path-has-extension? f #".rkt")) (path->string f))
        string<?))
(current-namespace (make-base-empty-namespace)) ; one for all, so that racket is loaded once
(define only (current-command-line-arguments))
(define failed 0)
(for ([f files] #:when (or (zero? (vector-length only)) (string-contains? f (vector-ref only 0))))
  (define out (open-output-string))
  (define result
    (with-handlers ([(lambda (x) #t)
                     (lambda (x) (set! failed (+ failed 1))
                       (car (string-split (if (exn? x) (exn-message x) (format "~s" x)) "\n")))])
      (parameterize ([current-output-port out] [current-error-port out])
        (dynamic-require (path->complete-path f) #f)
        (when (module-declared? `(submod ,(path->complete-path f) test) #t)
          (dynamic-require `(submod ,(path->complete-path f) test) #f)))
      "ok"))
  (define text (get-output-string out))
  (printf "~a: ~a, ~a characters printed\n" f result (string-length text))
  (unless (string=? text "") (displayln (substring text 0 (min 300 (string-length text))))))
(printf "~a files, ~a failed\n" (length files) failed)
(mark! 'run)
