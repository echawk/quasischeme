;; scheme-to-c: its tests, each compiled to C, and by gcc, and run.
(import (chezscheme) (only (tests) run-tests))
(define t0 (real-time))
(run-tests)
(fprintf (console-error-port) "@@ run ~a\n" (- (real-time) t0))
