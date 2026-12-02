;;;; Exercise the report shorthands through the public Common Lisp APIs.

(require :asdf)
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup)
    (load setup)))

(pushnew (truename (merge-pathnames "../" (uiop:pathname-directory-pathname *load-truename*)))
         asdf:*central-registry* :test #'equal)

(dolist (case '(("r7rs" "(import (scheme base))
                        (define knob (make-parameter 43))
                        (+ (parameterize ((knob 7)) (knob)) (knob))"
                 50 "(import (scheme base)) (car 0)")
                ("r6rs" "(import (rnrs))
                        (let-values (((a b) (values 23 24))) (+ a b))"
                 47 "(import (rnrs)) (car 0)")
                ("r5rs" "(let ((outer 40))
                           (call-with-current-continuation (lambda (k) (k (+ outer 1)))))"
                 41 "(car 0)")))
  (destructuring-bind (system source expected invalid) case
    (asdf:load-system system)
    (multiple-value-bind (eval-symbol visibility) (find-symbol "EVAL" (string-upcase system))
      (assert (eq visibility :external) () "~A does not export EVAL" system)
      (assert (eql expected (funcall eval-symbol source)) ()
              "Unexpected result from ~A:EVAL" system)
      (assert (handler-case (progn (funcall eval-symbol invalid) nil)
                (error () t)) ()
              "~A:EVAL did not signal an error for (car 0)" system))))

(assert (eql 1 (uiop:symbol-call "R7RS" "EVAL"
                                 "(import (scheme base))
                                  (guard (condition (#t 1)) (apply + '(1 . 2)))")))

;; The Chez primitives loaded by the reports also need a working MOP.
#+(or sbcl ccl ecl abcl)
(let ((wrapper (uiop:symbol-call "QUASISCHEME-R6RS" "MAKE-WRAPPER"
                                 "report smoke" #'1+ #b10 :payload t)))
  (assert (eql 2 (funcall wrapper 1)))
  (assert (eq :payload (uiop:symbol-call "QUASISCHEME-R6RS" "WRAPPER-DATA" wrapper)))
  (assert (handler-case (progn (funcall wrapper) nil)
            (error () t))))

(format t "Report API: 3 of 3 tests passed.~%")
