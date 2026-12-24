;; Haunt: build a blog of 240 posts, in SXML, HTML and Texinfo, with
;; its feeds.  What it wrote is printed as sizes and checksums; dates are fixed.
(use-modules (haunt site) (haunt reader) (haunt reader texinfo)
             (haunt builder blog) (haunt builder atom) (haunt builder rss)
             (ice-9 format) (ice-9 ftw) (ice-9 textual-ports) (srfi srfi-1) (srfi srfi-19))
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
          (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(define words '("river" "stone" "lantern" "market" "winter" "orchard" "ledger" "copper" "bridge" "harbour"))
(define (text n k)
  (string-join (map (lambda (i) (list-ref words (modulo (+ (* i i) (* n 7)) 10))) (iota k)) " "))
(define (header n)
  (format #f "title: Post ~a: ~a\ndate: 2024-~2,'0d-~2,'0d 12:00\ntags: ~a, ~a\nsummary: About ~a\n---\n"
          n (text n 3) (+ 1 (modulo n 12)) (+ 1 (modulo n 28)) (list-ref words (modulo n 10))
          (list-ref words (modulo (* 3 n) 10)) (text n 2)))
(define (write-post n)
  (call-with-values
      (lambda ()
        (case (modulo n 3)
          ((0) (values "html" (format #f "<p>~a <b>~a</b> &amp; more</p><ul>~a</ul>" (text n 60) (text n 4)
                                      (string-concatenate (map (lambda (i) (format #f "<li>~a</li>" (text i 5))) (iota 12))))))
          ((1) (values "texi" (format #f "@section ~a\n~a @code{~a}.\n\n@itemize\n~a@end itemize\n" (text n 3) (text n 60) (text n 1)
                                      (string-concatenate (map (lambda (i) (format #f "@item ~a\n" (text i 5))) (iota 12))))))
          (else (values "sxml" (format #f "(use-modules (haunt utils))\n`((title . \"Post ~a\") (date . ,(string->date* \"2024-~2,'0d-~2,'0d 12:00\")) (tags \"stone\" \"river\") (summary . \"x\") (content (p ~s (em ~s)) (ul ~{(li ~s)~})))"
                                       n (+ 1 (modulo n 12)) (+ 1 (modulo n 28)) (text n 60) (text n 4)
                                       (map (lambda (i) (text i 5)) (iota 12)))))))
    (lambda (extension body)
      (call-with-output-file (format #f "posts/p~3,'0d.~a" n extension)
        (lambda (p)
          (when (member extension '("html" "texi")) (display (header n) p))
          (display body p))))))
(define (clean dir) (when (file-exists? dir) (system* "rm" "-rf" dir)) (mkdir dir))
(clean "posts") (clean "site")
(for-each write-post (iota 240))
(define blog-site
  (site #:title "A blog" #:domain "example.com"
        #:default-metadata '((author . "Eva Luator") (email . "eva@example.com"))
        #:readers (list texinfo-reader sxml-reader html-reader)
        #:builders (list (blog) (atom-feed) (atom-feeds-by-tag) (rss-feed))))
(mark! 'load)
(define report (call-with-output-string (lambda (p) (with-output-to-port p (lambda () (build-site blog-site))))))
(mark! 'run)
(define (checksum s)
  (string-fold (lambda (c h) (modulo (+ (* h 31) (char->integer c)) 1000000007)) 7 s))
(define files '())
(ftw "site" (lambda (name st flag) (when (eq? flag 'regular) (set! files (cons name files))) #t))
(for-each
 (lambda (f)
   (let ((s (call-with-input-file f get-string-all)))
     ;; feeds hold the time they were made
     (if (or (string-suffix? ".xml" f)) (format #t "~a\n" f) (format #t "~a ~a ~a\n" f (string-length s) (checksum s)))))
 (sort files string<?))
