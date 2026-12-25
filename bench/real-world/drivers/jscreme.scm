;;; JScreme: compile itself to JavaScript, as its Makefile does, 20 times.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules (ice-9 textual-ports))
(define (load-here name) (load (in-vicinity (getcwd) name)))

(load-here "utils.scm")
(load-here "jscreme.scm")		; which compiles it once
(mark! 'load)
(define toplevels
  '((load "primitives.scm") (load "compiler.scm") (load "reader.scm") (load "toplevel.scm")
    (load "eval.scm") (load "toplevel-compile.scm") (load "repl.scm") (load "tests.scm")))
(define js "")
(do ((i 0 (+ i 1))) ((= i 20))
  (set! js (compile-toplevels toplevels)))
(mark! 'run)
(display js)
