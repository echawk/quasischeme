#lang racket/base
;; What the hash operations say of a wrong first argument
(for ([f (list (lambda () (hash-set! "oops" 0 1)) (lambda () (hash-set! (hash) 0 1)) (lambda () (hash-ref "oops" 0)) (lambda () (hash-remove! "oops" 0)) (lambda () (hash-set "oops" 0 1)) (lambda () (hash-set (make-hash) 0 1)) (lambda () (hash-remove "oops" 1)) (lambda () (hash-clear! (hash))) (lambda () (hash-clear 1)) (lambda () (hash-update! 1 2 3)) (lambda () (hash-count 1)) (lambda () (hash-iterate-next 1 1)))])
  (println (with-handlers ([exn:fail? exn-message]) (f))))
