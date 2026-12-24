;; Guile: load the files named, timed apart from starting up.  With -m MODULE
;; first, that module is loaded before ("load"), then the files run ("run").
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
          (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(let loop ((args (cdr (command-line))))
  (cond ((and (pair? args) (string=? (car args) "-m"))
         (resolve-interface (call-with-input-string (cadr args) read))
         (loop (cddr args)))
        (else
         (mark! 'load)
         ;; a test file may end by leaving with its status
         (catch 'quit
           (lambda ()
             (for-each (lambda (f) (load (if (absolute-file-name? f) f (in-vicinity (getcwd) f)))) args))
           (lambda _ #f))
         (mark! 'run))))
