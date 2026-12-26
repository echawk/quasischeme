#lang racket/base
;; [:alpha:] and the like in a pregexp's class
(define all (list->string (for/list ([i 200]) (integer->char i))))
(for ([c '("alpha" "upper" "lower" "digit" "xdigit" "alnum" "word" "blank" "space" "graph" "print" "cntrl" "ascii")])
  (define rx (pregexp (string-append "[[:" c ":]]")))
  (define not-rx (pregexp (string-append "[^[:" c ":]]")))
  (printf "~a ~s ~a\n" c (apply string-append (regexp-match* rx all)) (length (regexp-match* not-rx all))))
(writeln (list (regexp-match #px"^[[:space:]]*" "  a") (regexp-match #px"[[:alpha:]_0-9]+" "--a_1 b") (regexp-match #px"[]x[:digit:]]+" "a]1x")
               (regexp-match #px"\\[[[:alpha:]]\\]" "[a]") (regexp-match #px#"[[:upper:]]+" #"abCD") (regexp-match #rx"[[:alpha:]]" "h]") (regexp-match #px"[a:b]+" "a:b[")))
(define p (open-input-string "  @foo{blah}"))
(writeln (list (regexp-match? #px"^[[:space:]]*" p) (file-position p)))
