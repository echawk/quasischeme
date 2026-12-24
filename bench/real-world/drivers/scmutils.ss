;; Scmutils (Structure and Interpretation of Classical Mechanics' algebra):
;; its own transcripts, tests/test-1.ss, -2 and -numerics, each form evaluated in turn and its
;; simplified value printed, and a derivation of the pendulum's and the
;; Kepler problem's equations of motion.  Imports of (fbe gnuplot) are left out.
(import (chezscheme))
(let ()			; one form: the interaction environment changes under it
(define t0 (real-time))
(define (mark! what)
  (fprintf (console-error-port) "@@ ~a ~a\n" what (- (real-time) t0))
  (set! t0 (real-time)))
(define loaded (for-each (lambda (library) (eval `(import ,library)))
  '((except (mit core) assert) (mit curry) (scmutils base) (scmutils generic)
    (except (scmutils mechanics) Lie-derivative) (scmutils calculus))))
(define simplify (eval 'scmutils/simplify))
(define (show x)
  (guard (c [#t (write x)]) (write (simplify x)))
  (newline))
(define loaded-too (mark! 'load))
(define (run form)
  (unless (and (pair? form) (eq? (car form) 'import))
    (guard (c [#t (display "error: ")
                  (display-condition c) (newline)])
      (let ([v (eval form)])
        (unless (or (eq? v (void)) (and (pair? form) (memq (car form) '(define define-coordinates))))
          (show v))))))
(for-each
  (lambda (file)
    (printf ";; ~a\n" file)
    (call-with-input-file file
      (lambda (p) (let loop () (let ([x (read p)]) (unless (eof-object? x) (run x) (loop)))))))
  (command-line-arguments))
(display ";; motion\n")
(for-each run
  '((define L-pendulum
      (lambda (m l g)
        (lambda (local)
          (let ([theta (coordinate local)] [thetadot (velocity local)])
            (+ (* 1/2 m (square (* l thetadot))) (* m g l (cos theta)))))))
    (((Lagrange-equations (L-pendulum 'm 'l 'g)) (literal-function 'theta)) 't)
    (define L-central-polar
      (lambda (m V)
        (lambda (local)
          (let ([q (coordinate local)] [qdot (velocity local)])
            (let ([r (ref q 0)] [phi (ref q 1)] [rdot (ref qdot 0)] [phidot (ref qdot 1)])
              (- (* 1/2 m (+ (square rdot) (square (* r phidot)))) (V r)))))))
    (((Lagrange-equations (L-central-polar 'm (literal-function 'V)))
      (up (literal-function 'r) (literal-function 'phi))) 't)))
(mark! 'run))
