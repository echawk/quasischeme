; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-

;;;; Count the compiler's warnings in a full build of QuasiScheme, for the
;;;; ratchet in scripts/check.sh (docs/harness/baseline.md).
;;;;
;;;; The runners muffle warnings, and a warm ASDF cache compiles nothing,
;;;; so neither shows a new one.  This loads the libraries the project
;;;; depends on first, quietly, then recompiles every file of the
;;;; project's own systems (:FORCE, so a warm cache makes no difference)
;;;; and records each WARNING that SBCL would report.  What the sources
;;;; muffle themselves isn't seen.  SBCL only: the counts are of its
;;;; compiler's diagnostics.
;;;;
;;;; Usage:  sbcl --dynamic-space-size 4GB --control-stack-size 500MB --script scripts/warnings.lisp
;;;;
;;;; Output: a line for each warning, a tally for each file, and last
;;;;   Compiler warnings: W warnings, S style-warnings [sbcl-2.6.10-x86-64-linux]
;;;; whose bracketed key names the baseline's entry.

(require :asdf)
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(defvar *root*
  (let ((here (make-pathname :name nil :type nil :defaults (or *load-truename* *load-pathname*))))
    (truename (merge-pathnames (make-pathname :directory '(:relative :up)) here))))
(dolist (directory '("" "contrib/cli/"))
  (pushnew (merge-pathnames directory *root*) asdf:*central-registry* :test #'equal))

;;; bin/quasischeme's systems, and the two of quasischeme.asd it leaves out
(defvar *systems* '("quasischeme-cli" "quasischeme/asdf" "quasischeme/bootstrap"))

(defun own-system-p (system)
  (let ((directory (asdf:system-source-directory system)))
    (and directory (uiop:subpathp directory *root*))))

(defun systems-below (names)
  "The project's own systems that NAMES need, themselves included, and the
other systems those depend on directly."
  (let ((own '()) (others '()))
    (labels ((walk (name)
	       (let ((system (asdf:find-system name)))
		 (cond ((not (own-system-p system))
			(pushnew (asdf:component-name system) others :test #'equal))
		       ((not (member (asdf:component-name system) own :test #'equal))
			(push (asdf:component-name system) own)
			(mapc #'walk (asdf:system-depends-on system)))))))
      (mapc #'walk names))
    (values (nreverse own) (nreverse others))))

;;; the component ASDF is at work on, which a warning is put down to when
;;; the compiler doesn't name a source file: one signaled as a fasl
;;; loads, or in the translation of psyntax's image
(defvar *component* nil)
(defvar *sources* '() "The components' files.")
(defmethod asdf:perform :around (operation component)
  (declare (ignore operation))
  (let ((*component* component))
    (pushnew (asdf:component-pathname component) *sources* :test #'equal)
    (call-next-method)))

(defstruct note kind file line form text)
(defvar *notes* '())

(defun line-at (file position)
  "The line of FILE that the top-level form read from POSITION starts on."
  (with-open-file (in file :external-format :utf-8)
    (let ((line 1))
      (flet ((next ()
	       (let ((c (read-char in nil)))
		 (when (eql c #\Newline) (incf line))
		 c)))
	(dotimes (i position) (next))
	;; the reader stopped after the form before this one
	(loop for c = (peek-char nil in nil)
	      while (member c '(#\Space #\Tab #\Page #\Return #\Newline #\;))
	      do (if (eql c #\;)
		     (loop until (member (next) '(#\Newline nil)))
		     (next))))
      line)))

(defun one-line (text &optional (limit 200))
  (let ((words (remove "" (uiop:split-string text :separator '(#\Space #\Tab #\Newline)) :test #'equal)))
    (let ((line (format nil "~{~A~^ ~}" words)))
      (if (> (length line) limit) (concatenate 'string (subseq line 0 limit) " ...") line))))

(defun note-warning (condition)
  "Record CONDITION, unless SBCL would say nothing of it (a definition
that replaces its own file's earlier one), and muffle it: ASDF would
stop at a file that has a full WARNING."
  (unless (typep condition sb-ext:*muffled-warnings*)
    (let* ((context (and (boundp 'sb-c::*compiler-error-context*)
			 (ignore-errors (sb-c::find-error-context nil))))
	   (named (and context (sb-c::compiler-error-context-file-name context)))
	   (source (find named *sources* :test #'equal))
	   (file (or source (and *component* (asdf:component-pathname *component*)))))
      (push (make-note :kind (if (typep condition 'style-warning) :style-warning :warning)
		       :file (if file
				 (uiop:unix-namestring (uiop:enough-pathname file *root*))
				 "(generated code)")
		       :line (and source
				  (ignore-errors
				   (line-at source (sb-c::compiler-error-context-file-position context))))
		       :form (and context
				  (one-line (format nil "~{~A~^ ~}"
						    (first (sb-c::compiler-error-context-context context)))
					    60))
		       :text (one-line (or (ignore-errors (princ-to-string condition))
					   (string (type-of condition)))))
	    *notes*)))
  (muffle-warning condition))

(defun platform-key ()
  "The release (without a build's suffix, as in 2.6.10.debian), the
processor and the system: what the compiler's diagnostics depend on."
  (let ((version (lisp-implementation-version)))
    (string-downcase
     (format nil "sbcl-~{~A~^.~}-~A-~A"
	     (loop for part in (uiop:split-string version :separator ".-")
		   repeat 3 while (every #'digit-char-p part) collect part)
	     (machine-type) (software-type)))))

(multiple-value-bind (own others) (systems-below *systems*)
  (let ((*standard-output* (make-broadcast-stream))
	;; "quasischeme" has no files, and to force it would reload
	;; quasischeme.asd, after which ASDF compiles its other systems again
	(files (remove-if-not (lambda (name) (asdf:component-children (asdf:find-system name))) own)))
    (handler-bind ((warning #'muffle-warning))
      (mapc #'asdf:load-system others))
    ;; an undefined name reported at every use, not at three and then as
    ;; "2 more uses"
    (setq sb-ext:*undefined-warning-limit* nil)
    (handler-bind ((warning #'note-warning)
		   (sb-ext:compiler-note #'muffle-warning))
      ;; one compilation unit, so that a function that a later system
      ;; defines isn't undefined
      (with-compilation-unit ()
	(dolist (system *systems*)
	  ;; those a system before this one needed are compiled already
	  (let ((new (intersection files (systems-below (list system)) :test #'equal)))
	    ;; not loaded: loading the command's own file boots Guile, where
	    ;; there is one, which isn't this project's code
	    (asdf:compile-system system :force new)
	    (setq files (set-difference files new :test #'equal))))))))

(defun count-kind (kind notes) (count kind notes :key #'note-kind))

(let ((notes (stable-sort (reverse *notes*) #'string< :key #'note-file)))
  (dolist (note notes)
    (format t "~(~A~) ~A~@[:~D~]~@[ in ~A~]: ~A~%" (note-kind note) (note-file note)
	    (note-line note) (note-form note) (note-text note)))
  (loop while notes
	do (let* ((file (note-file (first notes)))
		  (here (loop while (and notes (equal (note-file (first notes)) file))
			      collect (pop notes))))
	     (format t "~A: ~D warnings, ~D style-warnings~%" file
		     (count-kind :warning here) (count-kind :style-warning here)))))
(format t "Compiler warnings: ~D warnings, ~D style-warnings [~A]~%"
	(count-kind :warning *notes*) (count-kind :style-warning *notes*) (platform-key))
