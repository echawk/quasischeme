#lang racket/base
(define (show x) (printf "~s\n" x))
(current-directory "/usr") (current-directory "lib") (show (current-directory))
(parameterize ([current-directory ".."]) (show (current-directory)))
(parameterize ([current-directory "x/../y//z"]) (show (current-directory)))
(parameterize ([current-directory "none"]) (show (current-directory)))
(show (with-handlers ([void exn-message]) (current-directory 5)))
(show (with-handlers ([void exn-message]) (current-directory "")))
(show (path->complete-path "foo"))
