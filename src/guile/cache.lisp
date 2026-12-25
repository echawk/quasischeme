; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-

;;;; Compiled files: the Guile mode's .go files.  The first time a file is
;;;; loaded, each of its forms is expanded, translated to Lisp, evaluated
;;;; and kept; once the whole file has loaded, the kept Lisp forms are
;;;; compiled with COMPILE-FILE into a fasl under the cache directory
;;;; (~/.cache/quasischeme/guile/).  Loading the file again loads the
;;;; fasl: nothing is read, expanded or compiled.  This is what Guile
;;;; does with its compiled .go files, and as there, a form is compiled
;;;; with the macros the forms before it defined.
;;;;
;;;; A fasl is keyed by the file's name and date, the Quasischeme it was
;;;; compiled by (GUILE-SIGNATURE) and the continuation mode.  The
;;;; literals in compiled code -- modules, syntax objects, sites, photons --
;;;; have load forms here; a file whose code holds anything else isn't
;;;; cached.  QUASISCHEME_GUILE_CACHE=0 turns the cache off.

(in-package "QUASISCHEME-GUILE")

(defvar *guile-cache* t "True to load and write compiled files.")

;;; Guile mode's own files, which the code the other modes keep doesn't
;;; depend on: a change to one leaves Racket's compiled collections be.
(defvar *guile-files* (qsx::compute-build-signature '("src/guile/*.*")))

(defun guile-signature ()
  (format nil "~A-~A" (qsx::build-signature) *guile-files*))
(defvar *file-units* t
  "Whether a file's definitions are compiled together.")

(defun file-units-p ()
  (and *file-units* (not (equal (uiop:getenv "QUASISCHEME_GUILE_UNITS") "0"))))

(defvar *cache-ready* nil "Set once Guile has booted: boot-9 itself isn't cached.")
(defvar *trace-cache* nil)

(defun guile-cache-p ()
  (and *guile-cache* *cache-ready*
       (not (member (uiop:getenv "QUASISCHEME_GUILE_CACHE") '("0" "no" "off") :test #'equalp))))

(defun writable-directory-p (dir)
  (ignore-errors
   (ensure-directories-exist dir)
   (let ((probe (merge-pathnames (format nil ".write-~36R" (random (expt 36 8) (make-random-state t))) dir)))
     (with-open-file (out probe :direction :output :if-exists :supersede) (write-char #\x out))
     (delete-file probe)
     t)))

(defvar *cache-parents* '() "(env . xdg) -> the cache's directory, for GUILE-CACHE-PARENT.")

(defun guile-cache-parent ()
  "Where the cache goes: QUASISCHEME_GUILE_CACHE_DIRECTORY, else the XDG
cache directory, else, if a program has pointed that at a directory it
can't write (LilyPond's is its installation's), ~/.cache/."
  (let* ((env (uiop:getenv "QUASISCHEME_GUILE_CACHE_DIRECTORY"))
	 (xdg (uiop:xdg-cache-home "quasischeme" "guile/"))
	 (key (cons env xdg)))
    (cdr (or (assoc key *cache-parents* :test #'equal)
	     (car (push (cons key (cond ((and env (plusp (length env))) (uiop:ensure-directory-pathname env))
					((writable-directory-p xdg) xdg)
					(t (merge-pathnames ".cache/quasischeme/guile/" (user-homedir-pathname)))))
			*cache-parents*))))))

(defun guile-cache-directory ()
  "This build's generation of the cache (qsx::CACHE-GENERATION): the old
ones are pruned."
  (qsx::cache-generation (guile-cache-parent) (guile-signature)))

(defvar *load-digest* 0
  "A digest of the script and the files given to load so far (names and
dates): the code of the next one can depend on macros they define.")

(defun cache-fasl (file &optional kind)
  "The fasl of FILE, KIND being *CACHEABLE-LOAD*.  A file given to load is
compiled for the module it is loaded into, after the files loaded before."
  (let ((true (probe-file file)))
    (and true
	 (let* ((name (namestring true)) (date (file-write-date true))
		(key (qsx::fnv-1a (format nil "~A ~A ~A ~A ~A~@[ ~A~]" name date
					  (guile-signature) qsx::*full-continuations* (file-units-p)
					  (and (eq kind :load)
					       (format nil "~D ~S" *load-digest*
						       (and (module-p* *current-module*)
							    (mapcar #'princ-to-string (module-slot *current-module* +module-name+)))))))))
	   (when (member kind '(:load :script))
	     (setq *load-digest* (qsx::fnv-1a (format nil "~D ~A ~A" *load-digest* name date))))
	   (merge-pathnames (format nil "~36R.fasl" key) (guile-cache-directory))))))

;;; ------------------------------------------------------------------
;;; Load forms for the literals of compiled code

(defun cached-module (name)
  (or (resolve-module* name)
      (error "compiled Guile code refers to module ~S, which isn't there" name)))

(defmethod make-load-form ((s grecord) &optional environment)
  (struct-load-form s environment))

(defmethod make-load-form ((s gstruct) &optional environment)
  (struct-load-form s environment))

(defun struct-load-form (s environment)
  (declare (ignore environment))
  ;; only a module registered under its name can be found again by it:
  ;; an anonymous one's name is a gensym (" g123"), new in each session
  (let ((name (and (module-p* s) (module-slot s +module-name+))))
    (if (and (consp name) (every #'symbolp name)
	     (notany (lambda (part) (let ((n (qs:scheme-symbol-name part))) (and (plusp (length n)) (char= (char n 0) #\Space))))
		     name)
	     (eq s (ignore-errors
		    (funcall (root-value "resolve-module") name qs:false qs:false :ensure qs:false))))
	`(cached-module ',name)
	(error "~S can't be in a compiled Guile file" s))))

(defmethod make-load-form ((s syntax-object) &optional environment)
  (make-load-form-saving-slots s :environment environment))

(defmethod make-load-form ((s site) &optional environment)
  (declare (ignore environment))
  `(make-site ',(site-module s) ',(site-name s) ',(site-public s) ',(site-kind s)))

(qsx::register-named-photon "nil" *elisp-nil*)
(qsx::register-named-photon "unbound" +unbound+)

;;; ------------------------------------------------------------------
;;; Evaluating a file's forms, keeping their code

(defun translate-top-level (core)
  ;; Guile's code checks a stack limit (call-with-stack-overflow-handler)
  (let ((qsx::*frameless-stack-checks* t))
    (qsx::translate-top-level core)))

(defun run-cached (thunk) (qsx::run-top-level thunk))

(defun eval-translated (forms)
  (let ((values '())
	(sb-ext:*evaluator-mode* :compile))
    (dolist (f forms)
      (setq values (multiple-value-list
		    (handler-bind ((warning #'muffle-warning))
		      (if qsx::*full-continuations*
			  (qsx::call-with-full-policy
			   (lambda () (qsx::call-with-continuation-base (lambda () (qsx::eval-compiled-or-interpreted f)))))
			  (qsx::eval-compiled-or-interpreted f))))))
    (values-list values)))

(defun tree-il->core (tree)
  (let* ((*lexicals* (make-hash-table :test 'eq))
	 (*compile-module* *current-module*)
	 (core (compile-tree-il tree)))
    (if (> (qsx::tree-size core) qsx::*letrec-definitions-limit*)
	(flatten-top-level-lets core)
	core)))

;;; A file being loaded and cached is compiled form by form: each
;;; top-level form's Lisp code goes through COMPILE-FILE into a chunk
;;; fasl, which is then loaded to run it, and when the whole file has
;;; loaded the chunks, concatenated, are its fasl.  So the code is
;;; compiled once, and nothing of it is held until the file is done:
;;; Guix's package modules load each other in a cycle of some 400, all of
;;; them loading at once, and keeping each one's code for its fasl (as
;;; this did) or compiling it in memory as well took more than 11 GB.  A
;;; form that can't be compiled to a file (a literal with no load form)
;;; runs in memory, and the file isn't cached.

(defstruct (incremental-cache (:constructor make-incremental-cache (source)))
  source
  (dir nil)				; the chunks' directory, made at the first
  (fasls '())				; the chunks, newest first
  (count 0)
  (last-form nil)			; is the form being evaluated the file's last?
  (complete nil)			; the last form has its chunk
  (failed nil))				; NIL, or why the file can't be cached

(defun note-last-form (cache last-p)
  "The form of CACHE's file that is evaluated next is its last, or not."
  (setf (incremental-cache-last-form cache) last-p))

(defun cache-complete-p (cache)
  "Has every form of the file its chunk, whether or not they all returned?"
  (incremental-cache-complete cache))

(defun chunk-directory (cache)
  (or (incremental-cache-dir cache)
      (setf (incremental-cache-dir cache)
	    (let ((dir (uiop:ensure-directory-pathname
			(merge-pathnames (format nil "chunks-~36R" (random (expt 36 8) (make-random-state t)))
					 (guile-cache-directory)))))
	      (ensure-directories-exist dir)
	      dir))))

(defun compile-chunk (forms cache)
  "FORMS compiled into a chunk fasl of CACHE: its path, or NIL if they
can't be."
  (when (> (reduce #'+ forms :key #'qsx::tree-size) *cache-size-limit*)
    (return-from compile-chunk nil))
  (let* ((n (incf (incremental-cache-count cache)))
	 (dir (chunk-directory cache))
	 (lisp (merge-pathnames (format nil "c~D.lisp" n) dir))
	 (fasl (merge-pathnames (format nil "c~D.fasl" n) dir)))
    (handler-case
	(progn
	  (with-open-file (out lisp :direction :output :if-exists :supersede)
	    (format out "(cl:in-package \"SCHEME\")~%")
	    (dotimes (i (length forms))
	      (format out "(quasischeme-guile::~A ~D)~%"
		      (if (= i (1- (length forms))) "cached-last-form" "cached-form") i)))
	  (let ((*cache-forms* (coerce forms 'simple-vector)))
	    (declare (special *cache-forms*))	; defined below
	    (handler-bind ((warning #'muffle-warning))
	      (with-standard-io-syntax
		(let ((*package* (find-package "SCHEME"))
		      (*error-output* (make-broadcast-stream))
		      (*standard-output* (make-broadcast-stream)))
		  (multiple-value-bind (output warnings-p failure-p)
		      (qsx::call-with-full-policy (lambda () (compile-cache-file lisp fasl :collect nil)))
		    (declare (ignore warnings-p))
		    (when (or failure-p (null output)) (error "compiling failed")))))))
	  (ignore-errors (delete-file lisp))
	  fasl)
      (error (e)
	(when *trace-cache* (format *trace-output* "~&;; not cached ~A: ~A~%" (incremental-cache-source cache) e))
	(ignore-errors (delete-file lisp))
	nil))))

(defvar *chunk-values* nil "The values of the last form a chunk ran.")

(defmacro cached-last-form (n)
  "As CACHED-FORM, keeping the form's values for EVAL-KEEPING."
  `(setq *chunk-values* (multiple-value-list (run-cached (lambda () ,(svref *cache-forms* n))))))

(defun expand-to-compile (x)
  "X, a form read from a file, expanded as Guile's compile-file does: a
define-syntax is then code (it is also made a macro as it is expanded)."
  (cond ((node-type x) x)
	((eq (current-transformer) #'pre-expand) (pre-expand x))
	(t (funcall (current-transformer) x (ssym "c") (list (ssym "compile") (ssym "load"))))))

(defun eval-keeping (x kept)
  "Evaluate X, a form read from a file being compiled and cached, KEPT
being its INCREMENTAL-CACHE: from a chunk fasl, unless it can't be."
  (eval-core-keeping (tree-il->core (expand-to-compile x)) kept))

(defun translate-unit (core module)
  "A UNIT-CORE's Lisp forms (units.lisp), the first of which checks what
the others assume of other files' procedures."
  (let* ((*unit-module* module) (*settled* (list :settled))
	 (forms (translate-top-level core)))
    (if (cdr *settled*)
	(append (translate-top-level (list (core "%guile-check-settled") (quoted (cdr *settled*)))) forms)
	forms)))

(defun eval-core-keeping (core kept &optional unit-module)
  "Evaluate core form CORE, of a file being compiled and cached, as
EVAL-KEEPING does.  UNIT-MODULE: it's a UNIT-CORE, of that module."
  (let* ((forms (if unit-module (translate-unit core unit-module) (translate-top-level core)))
	 (fasl (and (not (incremental-cache-failed kept)) (compile-chunk forms kept))))
    (if (null fasl)
	(progn (setf (incremental-cache-failed kept) t)
	       (eval-translated forms))
	(progn (push fasl (incremental-cache-fasls kept))
	       (when (incremental-cache-last-form kept) (setf (incremental-cache-complete kept) t))
	       (let ((*chunk-values* (list *unspecified*)))
		 (handler-bind ((warning #'muffle-warning))
		   (load fasl))
		 (values-list *chunk-values*))))))

(defun finish-incremental-cache (cache fasl)
  "The chunks of CACHE as the file's FASL, if all its forms made one;
and the chunks gone."
  (unwind-protect
       (when (and fasl (not (incremental-cache-failed cache)) (incremental-cache-fasls cache))
	 (let ((temp (make-pathname :name (format nil "~A-~36R" (pathname-name fasl) (random (expt 36 8) (make-random-state t)))
				    :defaults fasl)))
	   (with-open-file (out temp :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
	     (dolist (chunk (reverse (incremental-cache-fasls cache)))
	       (write-sequence (qsx::read-file-bytes chunk) out)))
	   (uiop:rename-file-overwriting-target temp fasl)
	   (when *trace-cache* (format *trace-output* "~&;; cached ~A~%" (incremental-cache-source cache)))))
    (when (incremental-cache-dir cache)
      (ignore-errors (uiop:delete-directory-tree (incremental-cache-dir cache) :validate t)))))

;;; ------------------------------------------------------------------
;;; Writing and loading fasls

(defvar *cache-forms* #() "The forms COMPILE-FILE is compiling, for CACHED-FORM.")

(defmacro cached-form (n)
  "The Nth form being compiled, with its literals as they are."
  `(run-cached (lambda () ,(svref *cache-forms* n))))

(defparameter *cache-size-limit* 1500000
  "The most code, in conses, a file's forms may have to be cached: SBCL's
COMPILE-FILE of more (Guix's (guix build syscalls), 2M) can exhaust an
8 GB heap, where compiling the same forms one at a time as they load
doesn't.  A bigger file is compiled each time it is loaded.")

(defun write-cached-file (fasl source forms)
  (when (> (reduce #'+ forms :key #'qsx::tree-size) *cache-size-limit*)
    (when *trace-cache* (format *trace-output* "~&;; not cached ~A: too big~%" source))
    (return-from write-cached-file nil))
  (let* ((temp (format nil "~A-~36R" (pathname-name fasl) (random (expt 36 8) (make-random-state t))))
	 (lisp (make-pathname :name temp :type "lisp" :defaults fasl))
	 (temp-fasl (make-pathname :name temp :type "fasl" :defaults fasl)))
    (unwind-protect
	 (handler-case
	     (progn
	       (ensure-directories-exist lisp)
	       (with-open-file (out lisp :direction :output :if-exists :supersede)
		 (format out ";;; ~A, compiled by Quasischeme's Guile mode~%" source)
		 (format out "(cl:in-package \"SCHEME\")~%")
		 (dotimes (i (length forms)) (format out "(quasischeme-guile::cached-form ~D)~%" i)))
	       (let ((*cache-forms* (coerce forms 'simple-vector)))
		 (handler-bind ((warning #'muffle-warning))
		   (with-standard-io-syntax
		     (let ((*package* (find-package "SCHEME"))
			   (*error-output* (make-broadcast-stream))
			   (*standard-output* (make-broadcast-stream)))
		       (multiple-value-bind (output warnings-p failure-p)
			   (qsx::call-with-full-policy
			    (lambda () (compile-cache-file lisp temp-fasl)))
			 (declare (ignore warnings-p))
			 (when (or failure-p (null output))
			   (error "compiling ~A failed" source))))))
		 (uiop:rename-file-overwriting-target temp-fasl fasl)
		 (when *trace-cache*
		   (format *trace-output* "~&;; cached ~A~@[ (heap ~D MB after a full GC)~]~%" source
			   #+sbcl (floor (sb-kernel:dynamic-usage) 1048576) #-sbcl nil))))
	   (error (e)
	     (when *trace-cache* (format *trace-output* "~&;; not cached ~A: ~A~%" source e))))
      (ignore-errors (delete-file lisp))
      (ignore-errors (when (probe-file temp-fasl) (delete-file temp-fasl))))))

(defun compile-cache-file (lisp fasl &key (collect t))
  "COMPILE-FILE's values for LISP.  A form whose code is too big for SBCL
(a branch past its reach, on arm64) is compiled again with
QSX::*COMPACT-FRAMES*.  COLLECT: a full GC after (not for one form's
chunk: a full GC per form makes loading Guix's package modules take
hours)."
  (flet ((try ()
	   (multiple-value-prog1
	       (with-compilation-unit (:override t)
		 (handler-case (compile-file lisp :output-file fasl :verbose nil :print nil)
		   (error () (values nil t t))))
	     ;; compiling a big file leaves much garbage in older
	     ;; generations, which a rebuild of the whole cache in one
	     ;; process would otherwise run out of heap with
	     #+sbcl (when collect (sb-ext:gc :full t)))))
    (multiple-value-bind (output warnings-p failure-p) (try)
      (if (and output (not failure-p))
	  (values output warnings-p failure-p)
	  (let ((qsx::*compact-frames* t)) (try))))))

(defun load-cached (filename fasl)
  "Load FILENAME's FASL if it is there, and what it assumes of other files'
procedures still holds (%guile-check-settled): true if so."
  (when (probe-file fasl)
    (when *trace-cache* (format *trace-output* "~&;; from the cache ~A~%" filename))
    (catch 'stale-code
      (handler-bind ((warning #'muffle-warning))
	(load fasl))
      t)))
