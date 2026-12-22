; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-COVERAGE -*-

;;;; Which of the Lisp sources' expressions and branches a test runner
;;;; executes, by SBCL's sb-cover: a report to read, not a gate
;;;; (docs/harness/baseline.md, "Coverage").
;;;;
;;;; Usage, from anywhere, with the cache environment of AGENTS.md:
;;;;   sbcl --dynamic-space-size 4GB --control-stack-size 500MB --script \
;;;;     scripts/coverage.lisp tests/run-continuation-tests.lisp OUTPUT-DIRECTORY
;;;;
;;;; Compiles :quasischeme/api anew with coverage marks, under
;;;; OUTPUT-DIRECTORY so that no other build loads the slow fasls, then
;;;; loads the runner; when it exits, writes sb-cover's pages to
;;;; OUTPUT-DIRECTORY/cover-index.html and prints a table by file.  Code
;;;; compiled at run time (the Scheme programs) isn't marked.

(require :asdf)
(require :sb-cover)
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

;;; apart from what the runner defines in CL-USER
(defpackage :quasischeme-coverage (:use :common-lisp))
(in-package :quasischeme-coverage)

(defvar *root*
  (let ((here (make-pathname :name nil :type nil :defaults (or *load-truename* *load-pathname*))))
    (truename (merge-pathnames (make-pathname :directory '(:relative :up)) here))))
(pushnew *root* asdf:*central-registry* :test #'equal)

(defvar *arguments* (uiop:command-line-arguments))
(unless (and (= (length *arguments*) 2) (probe-file (first *arguments*)))
  (format *error-output* "usage: scripts/coverage.lisp RUNNER OUTPUT-DIRECTORY~%")
  (uiop:quit 2))
(defvar *output* (uiop:ensure-directory-pathname (merge-pathnames (second *arguments*) (uiop:getcwd))))

(defun source-p (file)
  "Is FILE one of the project's own, rather than a generated one that's
gone (the translation of psyntax's image)?"
  (and (uiop:subpathp (pathname file) (merge-pathnames "src/" *root*)) (probe-file file)))

(defun percentage (count)
  (if (zerop (sb-cover::all-of count))
      "-"
      (format nil "~,1F%" (/ (* 100 (sb-cover::ok-of count)) (sb-cover::all-of count)))))

(defun print-row (name expressions branches)
  (format t "~40A ~7D of ~7D ~7@A ~7D of ~7D ~7@A~%" name
	  (sb-cover::ok-of expressions) (sb-cover::all-of expressions) (percentage expressions)
	  (sb-cover::ok-of branches) (sb-cover::all-of branches) (percentage branches)))

(defun write-report ()
  (sb-cover:report *output* :if-matches #'source-p :external-format :utf-8)
  (let ((expressions (sb-cover::make-sample-count :expression))
	(branches (sb-cover::make-sample-count :branch))
	(files (sort (loop for file being the hash-keys of (sb-cover::code-coverage-hashtable)
			   when (source-p file) collect file)
		     #'string<)))
    (format t "~&~%~40A ~26@A ~26@A~%" "Coverage" "expressions" "branches")
    (dolist (file files)
      (let ((counts (list :expression (sb-cover::make-sample-count :expression)
			  :branch (sb-cover::make-sample-count :branch))))
	(sb-cover::get-records file counts)
	(loop for (kind total) in `((:expression ,expressions) (:branch ,branches))
	      for count = (getf counts kind)
	      do (incf (sb-cover::ok-of total) (sb-cover::ok-of count))
		 (incf (sb-cover::all-of total) (sb-cover::all-of count)))
	(print-row (enough-namestring file *root*) (getf counts :expression) (getf counts :branch))))
    (print-row (format nil "~D files" (length files)) expressions branches)
    (format t "Coverage report: ~A~%" (namestring (merge-pathnames "cover-index.html" *output*)))
    (finish-output)))

;;; The libraries' fasls are the usual ones; the project's go under
;;; OUTPUT-DIRECTORY.
(asdf:initialize-output-translations
 `(:output-translations (,(uiop:wilden *root*) ,(uiop:wilden (merge-pathnames "fasls/" *output*)))
			 :inherit-configuration))

(handler-bind ((warning #'muffle-warning)
	       (sb-ext:compiler-note #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)))
    ;; what quasischeme/api needs of other projects, without marks
    (dolist (system '("float-features" "trivial-garbage" "cffi" "cl-unicode" "trivial-gray-streams"
		      "bordeaux-threads" "trivial-cltl2" "sb-posix"))
      (asdf:load-system system))
    (proclaim '(optimize (sb-cover:store-coverage-data 3)))
    (asdf:load-system :quasischeme/api)
    (proclaim '(optimize (sb-cover:store-coverage-data 0)))))

;;; the runners exit when they're done, or fall off their ends
(push #'write-report sb-ext:*exit-hooks*)
(let ((runner (truename (first *arguments*)))
      (*package* (find-package :common-lisp-user)))
  (setf (rest sb-ext:*posix-argv*) '())
  (load runner))
