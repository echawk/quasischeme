;; Schism, a Scheme-to-WebAssembly compiler, compiling itself 20 times.
(import (except (chezscheme) compile-library) (schism compiler))
(define t0 (current-time 'time-monotonic))
(define (mark! what)
  (let ([d (time-difference (current-time 'time-monotonic) t0)])
    (fprintf (current-error-port) "@@ ~a ~a\n" what
      (exact->inexact (+ (* 1000 (time-second d)) (/ (time-nanosecond d) 1000000)))))
  (set! t0 (current-time 'time-monotonic)))
(define (compile-it)
  (with-output-to-string
    (lambda ()
      (parameterize ([current-input-port (open-input-file "schism/compiler.ss")])
        (compile-stdin->stdout)))))
(define s #f)
(do ([i 0 (+ i 1)]) ((= i 20)) (set! s (compile-it)))
(mark! 'run)
;; Each section's size, and a checksum of all but the functions' types and
;; code: their order is the one map calls its procedure in, which R6RS leaves
;; open (Chez's takes a list of four in the order 3 4 1 2).
(define (checksum i end)
  (let loop ([i i] [h 7])
    (if (= i end) h (loop (+ i 1) (mod (+ (* h 31) (char->integer (string-ref s i))) 1000000007)))))
(define (number i k)                    ; LEB128
  (let loop ([i i] [shift 0] [n 0])
    (let* ([b (char->integer (string-ref s i))] [n (+ n (bitwise-arithmetic-shift-left (bitwise-and b 127) shift))])
      (if (< b 128) (k n (+ i 1)) (loop (+ i 1) (+ shift 7) n)))))
(let loop ([i 8])
  (when (< i (string-length s))
    (let ([id (char->integer (string-ref s i))])
      (number (+ i 1)
        (lambda (size start)
          (if (memv id '(3 10))
              (printf "section ~a: ~a functions\n" id (number start (lambda (n i) n)))
              (printf "section ~a: ~a bytes, ~a\n" id size (checksum start (+ start size))))
          (loop (+ start size)))))))
