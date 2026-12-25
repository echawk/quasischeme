;;; GuileScript: its examples, compiled to JavaScript, 300 times.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules ((language guilescript compile) #:prefix gs:))

(define examples (cdr (command-line)))

(mark! 'load)
(do ((i 1 (+ i 1))) ((= i 300))
  (for-each gs:compile-file examples))
(for-each (lambda (file) (display (gs:compile-file file)) (newline)) examples)
(mark! 'run)
