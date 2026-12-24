;; The hash tables bench/suites.py's programs use, for Hawk: SRFI 69's,
;; which come with it.
(define-library (rnrs hashtables)
  (import (scheme base) (srfi 69))
  (export make-eq-hashtable make-hashtable equal-hash hashtable-ref hashtable-set!
          hashtable-update! hashtable-entries)
  (begin
    (define (make-eq-hashtable) (make-hash-table eq?))
    (define (equal-hash x) (hash x))
    (define (make-hashtable hash equal . size) (make-hash-table equal hash))
    (define (hashtable-ref t k d) (hash-table-ref/default t k d))
    (define (hashtable-set! t k v) (hash-table-set! t k v))
    (define (hashtable-update! t k f d) (hash-table-update!/default t k f d))
    (define (hashtable-entries t)
      (let ((l (hash-table->alist t)))
        (values (list->vector (map car l)) (list->vector (map cdr l)))))))
