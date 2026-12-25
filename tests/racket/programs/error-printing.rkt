#lang racket/base
(global-port-print-handler (let ([o (global-port-print-handler)]) (lambda (v p [d 0]) (write-string "~" p) (o v p d))))
(with-handlers ([exn:fail? (lambda (x) (displayln (exn-message x)))]) (raise-argument-error 'foo "bar?" '(5 "x")))
