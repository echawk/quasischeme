;; Scribble typesets its own manual, 15,700 lines of it, as Markdown.
#lang racket/base
(require scribble/render (prefix-in markdown: scribble/markdown-render) racket/file racket/string racket/port file/sha1 "timing.rkt")
(current-directory "scribble-doc/scribblings/scribble")
(define doc (dynamic-require (path->complete-path "scribble.scrbl") 'doc))
(mark! 'load)
(define dest (make-temporary-directory))
;; what refers to manuals that aren't here is warned about
(parameterize ([current-error-port (open-output-nowhere)])
  (render (list doc) (list "manual") #:render-mixin markdown:render-mixin #:dest-dir dest #:quiet? #t))
(define text (file->string (build-path dest "manual.md")))
(delete-directory/files dest)
(mark! 'run)
;; sorted: the index's entries of one name are in a hash table's order
(define lines (sort (string-split text "\n") string<?))
(printf "~a characters, ~a\n" (string-length text) (sha1 (open-input-string (string-join lines "\n"))))
(for ([line lines] [i 4000] #:when (zero? (modulo i 100))) (displayln line))
