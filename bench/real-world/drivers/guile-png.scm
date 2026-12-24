;;; Guile-PNG: decode a picture, process it, draw on it and encode it,
;;; three times.  The driver prints each step's sizes and a checksum.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules (oop goops) (rnrs bytevectors) (ice-9 binary-ports)
	     (png) (png image) (png graphics) (png image-processing)
	     (smc core log))

(smc-log-init! "null" '())

(define (sum bv)
  (let loop ((i 0) (a 1) (b 0))
    (if (= i (bytevector-length bv))
	(+ a (* 65536 b))
	(let ((a (modulo (+ a (bytevector-u8-ref bv i)) 65521)))
	  (loop (+ i 1) a (modulo (+ b a) 65521))))))

(define (report what image)
  (let ((bytes (png-image-data image)))
    (format #t "~a: ~a x ~a, ~a bytes, ~a~%" what (png-image-width image)
	    (png-image-height image) (bytevector-length bytes) (sum bytes))))

(define (picture name)
  (call-with-input-file (string-append "tests/" name ".png")
    (lambda (port) (png->scm port)) #:binary #t))

(define (round)
  (report "grayscale" (png-image-grayscale (picture "meditate")))
  (report "inverted" (png-image-invert-colors (picture "meditate")))
  (report "solarized" (png-image-solarize (picture "meditate") 5))
  (report "blurred" (png-image-blur (picture "example-ellipse")))
  (report "rotated" (png-image-rotate-180 (picture "example-rainbow"))))

(mark! 'load)
(round) (round) (round)
(mark! 'run)
