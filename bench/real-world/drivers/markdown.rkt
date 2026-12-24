#lang racket/base
;; Markdown: parse the test suite's documents (../MarkdownTest_1.0.3/*.text
;; and the package's own test/*.md) and print each as an xexpr's hash and HTML's
;; size, several times.  Arguments: rounds, then collection roots.
(require "timing.rkt" racket/file racket/list racket/path racket/string)
(define args (vector->list (current-command-line-arguments)))
(define rounds (string->number (car args)))
(current-library-collection-paths
 (append (current-library-collection-paths) (map path->complete-path (cdr args))))
(define here (current-directory))
(define parse-markdown (dynamic-require (build-path here "markdown/parse.rkt") 'parse-markdown))
(define display-xexpr (dynamic-require (build-path here "markdown/display-xexpr.rkt") 'display-xexpr))
(mark! 'load)
(define files
  (sort (for*/list ([d '("markdown/MarkdownTest_1.0.3" "markdown/test")]
                    [f (directory-list (build-path here d) #:build? #t)]
                    #:when (regexp-match? #rx"[.](text|md)$" (path->string f)))
          f)
        path<?))
(define (html text)
  (define o (open-output-string))
  (parameterize ([current-output-port o])
    (for ([x (parse-markdown text 'sample)]) (display-xexpr x)))
  (get-output-string o))
(for ([i rounds])
  (for ([f files])
    (define h (html (file->string f)))
    (when (= i 0)
      (printf "~a ~a ~a\n" (file-name-from-path f) (string-length h)
              (for/fold ([a 0]) ([c h]) (modulo (+ (* a 31) (char->integer c)) 1000003))))))
(mark! 'run)
