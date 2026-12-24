#!r6rs
;; Harlan, a compiler from an array language to C++ and OpenCL: compile
;; the programs of its test directory named (by the arguments) to C++, and
;; print the size and a hash of each.  The names it makes up (x_123) count
;; as one, and the C++ isn't compiled.
(import (rnrs) (only (chezscheme) printf real-time console-error-port fprintf command-line-arguments
                     reset-handler parameterize)
        (harlan compile-opts) (harlan driver) (harlan backend print-c) (harlan compiler)
        (util system))
(define t0 (real-time))
(define (mark! what)
  (fprintf (console-error-port) "@@ ~a ~a\n" what (- (real-time) t0))
  (set! t0 (real-time)))
(HARLAND ".")
(parse-args '("-L" "lib/harlan" "-R" "rt"))
(define (digits-out s)			; without the numbers of made-up names
  (let loop ([l (string->list s)] [after #f] [acc '()])
    (cond [(null? l) (reverse acc)]
          [(and after (char-numeric? (car l))) (loop (cdr l) #t acc)]
          [else (loop (cdr l) (char=? (car l) #\_) (cons (car l) acc))])))
(define (hash l)
  (fold-left (lambda (h c) (mod (+ (* h 31) (char->integer c)) 1000000007)) 0 l))
(for-each
  (lambda (file)
    (guard (c [else (printf "~a doesn't compile\n" file)])
      (let-values ([(input spec) (read-source file)])
        (let ([code (digits-out (harlan-format-c (compile-harlan input)))])
          (printf "~a ~a ~a\n" file (length code) (hash code))))))
  (cdr (command-line)))
(mark! 'run)
