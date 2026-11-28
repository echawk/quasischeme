;;;; Focused host load and portable runtime regressions (QSM-0.14).

(require :asdf)
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (truename "./") asdf:*central-registry*)
(asdf:load-system :quasischeme/rts)

(let ((a (qs:make-gensym-with-unique-name "host" "QSM-0.14")))
  (assert (eq a (qs:make-gensym-with-unique-name "ignored" "QSM-0.14"))))

(let ((positive (qs::integer-division #'truncate (expt 10 400) 1d0))
      (negative (qs::integer-division #'truncate (- (expt 10 400)) 1d0)))
  (assert (and (qs::infinite-p positive) (plusp positive)))
  (assert (and (qs::infinite-p negative) (minusp negative))))

(assert (handler-case (progn (qs:make-gensym-with-unique-name 123 "bad") nil)
          (error () t)))
(asdf:load-system :quasischeme/r5rs)
(assert (= 3 (qs:scheme-eval
              (list (qs:intern-scheme-symbol "+") 1 2)
              qs:scheme-user-environment)))
(format t "HOST-RUNTIME: PASS~%")
