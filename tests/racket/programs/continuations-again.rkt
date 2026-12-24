#lang racket/base
;; continuations delimited by a module's prompt: entered again, under
;; the same prompt and another, through a dynamic-wind and an inner prompt
(define k1 #f) (define n 0) (define log '())
(define (note x) (set! log (cons x log)))
(define tag (make-continuation-prompt-tag 't))
(define (depth i) (if (zero? i) (call/cc (lambda (k) (set! k1 k) 0)) (+ 1 (depth (- i 1)))))
(let ([r (dynamic-wind (lambda () (note 'in)) (lambda () (depth 50)) (lambda () (note 'out)))])
  (set! n (+ n 1))
  (printf "~a ~a\n" n r)
  (if (< n 4) (k1 n) (void)))
(printf "~a\n" (reverse log))
(set! log '())
;; an inner prompt with another tag, rebuilt, then captured to again
(define k2 #f) (define k3 #f) (define m 0)
(let ([r (list 'r (call-with-continuation-prompt
           (lambda ()
             (+ 1000 (let ([a (call/cc (lambda (k) (unless k2 (set! k2 k)) 1))])
               (let ([b (call/cc (lambda (k) (set! k3 k) 10) tag)])
                 (+ a b)))))
           tag))])
  (set! m (+ m 1))
  (printf "~a ~a\n" m r)
  (cond [(= m 1) (k2 2)] [(= m 2) (k2 3)] [else (void)]))
(call-with-continuation-prompt (lambda () (printf "other prompt: ~a\n" (k3 77))) tag)
;; composable, called twice
(define kc #f)
(printf "~a\n" (call-with-continuation-prompt
  (lambda () (* 2 (call-with-composable-continuation (lambda (k) (set! kc k) 5) tag))) tag))
(printf "~a ~a\n" (kc 7) (+ 1 (kc (kc 1))))
(printf "~a ~a ~a\n" (continuation? kc) (continuation? k1) (continuation? car))
;; a generator over a tree, by re-entry each way
(define (tree->generator tree)
  (define return #f)
  (define (resume v) (let loop ([t tree]) (cond [(null? t) 'skip] [(pair? t) (loop (car t)) (loop (cdr t))]
     [else (call/cc (lambda (rest) (set! resume rest) (return t)))])) (return '()))
  (lambda () (call/cc (lambda (r) (set! return r) (resume 0)))))
(define g (tree->generator '((1 2) (3 (4)) 5)))
(let loop ([v (g)]) (unless (null? v) (printf "~a " v) (loop (g))))
(newline)
