#lang racket/base
;; error messages go through the program's adjusters and printers
(error-value->string-handler (lambda (v len) (format "<~s>" v)))
(current-error-message-adjuster
 (lambda (mode)
   (case mode
     [(contract) (lambda (str realm) (values (string-append "C:" str) realm))]
     [(message) (lambda (who wr msg mr)
                  (values (and who (string->symbol (format "W:~a" who))) wr (string-append "M:" msg) mr))]
     [else #f])))
(define-syntax-rule (try e ...)
  (begin (with-handlers ([exn:fail? (lambda (x) (displayln (exn-message x)))]) e) ...))
(define (id x) x)
(struct P (x))
(try (hash-count (id 5)) (car (id 5)) (vector-ref (id 5) 0) (+ 1 (id 'a)) (P-x (id 5)) ((id 5) 1)
     (raise-argument-error 'foo "bar?" 5) (error 'foo "x ~a" 5) (hash-keys (id 5)))
;; and values as the program prints them
(current-error-message-adjuster (lambda (mode) #f))
(error-value->string-handler (dynamic-wind void (lambda () (lambda (v len) (let ([o (open-output-string)]) (print v o) (get-output-string o)))) void))
(global-port-print-handler
 (let ([old (global-port-print-handler)]) (lambda (v p [depth 0]) (write-string "~" p) (old v p depth))))
(try (raise-argument-error 'foo "bar?" '(5 "x")) (hash-count (id 5)))
