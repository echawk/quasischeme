;;; Artanis: its test files named, one after another.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
;; sessions kept in Redis need guile-redis: without it the module that
;; imports it fails to load the first time it's asked for, and not after
(false-if-exception (resolve-interface '(artanis third-party redis)))
(use-modules (artanis artanis) (test-suite lib))
(mark! 'load)
(for-each (lambda (name)
	    (catch 'quit
	      (lambda () (load (in-vicinity (getcwd) (string-append "test-suite/tests/" name ".test"))))
	      (lambda _ #f)))
	  (cdr (command-line)))
(mark! 'run)
