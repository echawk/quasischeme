;;; MesCC compiles GNU Mes: each of the C sources of the Mes interpreter,
;;; and what the assembly comes to.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules (mescc) (ice-9 rdelim) (ice-9 textual-ports) (srfi srfi-1))

(define mes (cadr (command-line)))
(define files
  '("builtins" "core" "display" "eval-apply" "gc" "globals" "hash" "lib" "m2" "math" "mes"
    "module" "posix" "reader" "stack" "string" "struct" "symbol" "vector"))

(setenv "%arch" "x86_64")
(setenv "%kernel" "linux")
(setenv "%prefix" mes)
(setenv "%includedir" (string-append mes "/include"))
(setenv "%libdir" (string-append mes "/lib"))
(setenv "%numbered_arch" "false")
(setenv "%version" "0.24.2")

(mark! 'load)

(define (hash-of text)
  (string-fold (lambda (c h) (modulo (+ (* h 31) (char->integer c)) 1000000007)) 7 text))

(for-each
 (lambda (file)
   (let ((out (string-append file ".s")))
     (mescc:main (list "mescc" "-S" "-D" "HAVE_CONFIG_H=1" "-I" (string-append mes "/include")
		       "-o" out (string-append mes "/src/" file ".c")))
     (let ((text (call-with-input-file out get-string-all)))
       (format #t "~a: ~a lines, ~a~%" file (string-count text #\newline) (hash-of text)))))
 files)
(mark! 'run)
