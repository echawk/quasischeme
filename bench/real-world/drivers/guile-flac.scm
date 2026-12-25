;;; Guile-FLAC: decode a tune (tune.py's, encoded by flac), and compare it
;;; with what was encoded.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules (gflac decode) (ice-9 binary-ports) (rnrs bytevectors))

(define (file-bytes name)
  (call-with-input-file name get-bytevector-all #:binary #t))

(define decoded (string-append (or (getenv "TMPDIR") "/tmp") "/decoded.wav"))

(mark! 'load)
(decode-command (list "decode" "-f" "-s" "-o" decoded "tune.flac"))
(mark! 'run)
(format #t "~a bytes, ~a~%" (stat:size (stat decoded))
	(if (bytevector=? (file-bytes decoded) (file-bytes "tune.wav")) "as encoded" "not as encoded"))
