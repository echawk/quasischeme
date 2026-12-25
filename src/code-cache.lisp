; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; The compiled code of files loaded at Chez's top level (QSM-6.9), and of
;;;; programs run from files (QSM-6.15).
;;;;
;;;; A file given to load, or run by --script, is expanded each time, its
;;;; forms one by one as Chez does, and run; what is kept is the machine
;;;; code of each core form it was expanded to.  An entry's key is that
;;;; form itself (CODE-KEY): its bound variables numbered, and with it all
;;;; that the back end knows of its globals.  So there is nothing to go
;;;; stale: a changed macro, or another file loaded first, makes other core
;;;; forms, which are compiled as if there were no cache, and a changed
;;;; procedure alone is compiled again in a changed file.
;;;;
;;;; As in memory, a procedure is compiled when it's first called
;;;; (LAZY-PROCEDURES-P): then its code is looked up, and if it isn't here,
;;;; compiled into a small fasl, by COMPILE-FILE in place of COMPILE,
;;;; loaded, and added to this process's fasl for the file.  Loading is
;;;; nothing beside compiling, and COMPILE-FILE takes little more than
;;;; COMPILE.
;;;;
;;;; An R7RS or R6RS program is expanded to one core form, which is kept the
;;;; same way; but see EVAL-BIG-PROGRAM.
;;;;
;;;; A file's directory is <library cache>/<build>/code-<file>/, and each
;;;; process that compiles something new adds one fasl to it.
;;;; QUASISCHEME_LIBRARY_CACHE=0 turns this off too.  SBCL only: its fasls
;;;; can be put one after another.

(in-package "QUASISCHEME-PSYNTAX")

(defstruct (code-file (:constructor make-code-file (directory)))
  directory				; its fasls'
  (entries (make-hash-table :test 'equal)) ; key -> the function
  (fasl nil)				; this process's
  (temporary nil)			; and one entry's, as it's compiled
  (added 0)				; how many entries it has
  (closed nil))				; true if none can be added

(defvar *code-file* nil
  "The CODE-FILE of the file being loaded, whose core forms' compiled code
is kept there, or NIL.")

(defvar *code-files* (qs::make-shared-hash-table :test 'equal)
  "Directory -> its CODE-FILE, once this process has loaded it.")

(defvar *code-stub* nil
  "The Lisp file COMPILE-FILE is given for every entry, or NIL: what it
holds is a macro that expands to the entry.")

(defparameter *code-fasls-limit* 16
  "A file's directory with more fasls than this starts again: it holds the
code of versions of the file that are gone.")

(defparameter *code-entries-limit* 5000
  "The most entries a process adds to a file's.")

(defvar *named-programs*)		; below

(defun forget-code-files ()
  (clrhash *code-files*)
  (clrhash *named-programs*)
  (setq *code-stub* nil))

#+sbcl (pushnew 'forget-code-files sb-ext:*init-hooks*)

(defun code-settings ()
  "What the code depends on besides the build: the switches in the
environment."
  #-sbcl ""
  #+sbcl
  (format nil "~{~A~^ ~}"
	  (sort (remove-if-not (lambda (v)
				 (and (eql (mismatch "QUASISCHEME_" v) 12)
				      (not (search "DIRECTORY=" v)) (not (search "QUASISCHEME_HOME=" v))))
			       (sb-ext:posix-environ))
		#'string<)))

(defvar *loading-code* nil "The CODE-FILE whose fasl is being loaded.")

(defun register-code (key function)
  "Called by an entry as its fasl loads."
  (setf (gethash key (code-file-entries *loading-code*)) function))

(defun code-file-for (path)
  "PATH's CODE-FILE, its fasls loaded, or NIL if nothing is to be kept."
  #-sbcl (progn path nil)
  #+sbcl
  (and (library-cache-p) (not *compile-file-truename*) (eq (evaluator) :compile)
       (ignore-errors
	(let* ((name (namestring (truename path)))
	       (key (format nil "code-~36R" (fnv-1a (format nil "~A ~A" name (code-settings)))))
	       (directory (merge-pathnames (make-pathname :directory (list :relative key)) (library-generation))))
	  (or (gethash (namestring directory) *code-files*)
	      (let ((file (make-code-file directory)) (fasls (directory (merge-pathnames "*.fasl" directory))))
		(cond ((> (length fasls) *code-fasls-limit*)
		       (dolist (f fasls) (ignore-errors (delete-file f))))
		      (t (dolist (f fasls)
			   ;; one that another process is still writing ends
			   ;; early: what came before is loaded
			   (let ((*loading-code* file))
			     (ignore-errors (handler-bind ((warning #'muffle-warning)) (load f)))))))
		(setf (gethash (namestring directory) *code-files*) file)))))))

;;; ------------------------------------------------------------------
;;; Keys

(defun global-code-facts (name)
  "What compiling a reference to the global NAME looks at besides its name."
  (let* ((location (location name)) (facts 0))
    (loop for property in '(library-location safe-procedure never-captures inline-primitive library-inline)
	  for bit from 0
	  do (when (get location property) (setq facts (logior facts (ash 1 bit)))))
    (if (compiler-macro-function location) (logior facts 32) facts)))

(defun code-key (form)
  "A string that says all that the compiled code of core FORM depends on,
or NIL if it can't be kept: it has a variable of this process's alone, or
a constant that isn't plain data."
  (let ((numbers (make-hash-table :test 'eq))
	(h1 #xcbf29ce484222325) (h2 #x9ae16a3b2f90404f))
    (declare (type (unsigned-byte 64) h1 h2))
    (labels ((named (x name) (and (symbolp x) (string= (symbol-name x) name)))
	     (fail () (return-from code-key nil))
	     (code (n)
	       (declare (type (unsigned-byte 32) n))
	       (setq h1 (ldb (byte 64 0) (* (logxor h1 n) #x100000001b3))
		     h2 (ldb (byte 64 0) (* (logxor (ldb (byte 64 0) (+ h2 (ash h2 -29))) n) #x9ddfea08eb382d69))))
	     (text (s)
	       (code (length s))
	       (loop for c across s do (code (char-code c))))
	     (bind (v)
	       (unless (and (symbolp v) v) (fail))
	       (setf (gethash v numbers) (hash-table-count numbers))
	       (code 1))
	     (formals (f)
	       (loop while (consp f) do (bind (pop f)))
	       (if (null f) (code 2) (progn (code 3) (bind f))))
	     (body (forms)
	       (loop while (consp forms) do (code 4) (walk (pop forms)))
	       (when forms (fail))
	       (code 5))
	     (constant (x)
	       (cond ((consp x)
		      (code 6)
		      (loop do (constant (pop x)) while (consp x) do (code 6))
		      (code 7)
		      (constant x))
		     ((null x) (code 8))
		     ((keywordp x) (code 9) (text (symbol-name x)))
		     ((symbolp x)
		      (cond ((gethash x numbers) (code 10) (code (gethash x numbers)))
			    ((or (null (symbol-package x)) (session-gensym-p x)) (fail))
			    (t (code 11) (text (symbol-name x)) (text (package-name (symbol-package x))))))
		     ((or (integerp x) (typep x 'ratio) (characterp x))
		      (code 12) (text (format nil "~A ~36R" (type-of x) (if (characterp x) (char-code x) x))))
		     ((typep x 'double-float)
		      (code 13)
		      (text (format nil "~36R" (float-features:double-float-bits x))))
		     ((and (stringp x) (typep x 'simple-string) (not (immutable-constant-p x)))
		      (code 14) (text (if (typep x 'simple-base-string) "b" "c")) (text x))
		     ((and (simple-vector-p x) (not (immutable-constant-p x)))
		      (code 15) (code (length x)) (loop for y across x do (constant y)))
		     ((or (eq x qs:unspecific) (eq x qs:eof-object))
		      (code (if (eq x qs:unspecific) 16 17)))
		     (t (fail))))
	     (walk (x)
	       (cond ((symbolp x)
		      (let ((n (gethash x numbers)))
			(cond (n (code 20) (code n))
			      ((or (null x) (null (symbol-package x)) (session-gensym-p x)) (fail))
			      (t (code 21) (text (symbol-name x)) (code (global-code-facts x))))))
		     ((atom x) (code 22) (constant x))
		     ((not (symbolp (car x))) (code 23) (body x))
		     ((named (car x) "QUOTE") (code 24) (constant (cadr x)))
		     ((named (car x) "PRIMITIVE") (code 25) (text (symbol-name (cadr x))))
		     ((named (car x) "LAMBDA") (code 26) (formals (cadr x)) (body (cddr x)))
		     ((named (car x) "CASE-LAMBDA")
		      (code 27)
		      (dolist (clause (cdr x)) (code 28) (formals (car clause)) (body (cdr clause)))
		      (code 29))
		     ((or (named (car x) "LETREC") (named (car x) "LETREC*"))
		      (code 30) (text (symbol-name (car x)))
		      (dolist (b (cadr x)) (bind (car b)))
		      (dolist (b (cadr x)) (walk (cadr b)))
		      (body (cddr x)))
		     ((or (named (car x) "IF") (named (car x) "BEGIN") (named (car x) "SET!") (named (car x) "DEFINE"))
		      (code 31) (text (symbol-name (car x))) (body (cdr x)))
		     ;; a call
		     (t (code 23) (body x)))))
      (walk form)
      (when (and *full-continuations* *top-level-self-calls* (lambda-form-p form))
	;; what GUARD-TOP-LEVEL-SELF-CALLS asks of the globals' values
	(let ((self (unassigned-called-location form)))
	  (when self (code 40) (text (symbol-name self)))))
      (format nil "~:[e~;f~]~:[~;c~]~36R.~36R" *full-continuations* *closed-program* h1 h2))))

(defun immutable-constant-p (x)
  "Whether X, a string or vector, is marked immutable, as Chez's reader
marks a literal: loaded from a fasl it wouldn't be."
  #+sbcl (logtest (ash sb-vm:+vector-shareable-nonstd+ 8) (sb-kernel:get-header-data x))
  #-sbcl (progn x nil))

;;; ------------------------------------------------------------------
;;; Entries

(defun source-named (symbol name)
  "SYMBOL, a variable's quoted in the code for a message, with its source
name."
  (unless (get symbol :source-name) (setf (get symbol :source-name) name))
  symbol)

(defun with-source-names (lisp)
  (map-quotations (lambda (q)
		    (let ((x (second q)))
		      (if (and (symbolp x) x (get x :source-name))
			  `(load-time-value (source-named ',x ,(get x :source-name)) t)
			  q)))
		  lisp))

(defun compile-code (key lisp file)
  "LISP, the translation of the form of KEY, compiled into a fasl, which is
loaded, and added to FILE's: the function of the procedure's own identity
(WITH-IDENTITY) that evaluates it; NIL if that can't be done."
  (unless (or (code-file-temporary file) (code-file-closed file))
    (handler-case (prepare-code-file file)
      (error () (setf (code-file-closed file) t))))
  (handler-case
      (let ((*library-code* `(register-code ,key (lambda (%procedure)
						   (declare (ignorable %procedure))
						   ,(with-source-names lisp))))
	    (temporary (code-file-temporary file)))
	(when (let ((*pack-resumptions* t)) (compile-library-code *code-stub* temporary (tree-size lisp)))
	  (let ((*loading-code* file))
	    (handler-bind ((warning #'muffle-warning)) (load temporary)))
	  (let ((function (gethash key (code-file-entries file))))
	    (add-code-fasl temporary (code-file-fasl file))
	    (when (>= (incf (code-file-added file)) *code-entries-limit*)
	      (setf (code-file-closed file) t))
	    (delete-file temporary)
	    function)))
    (error () nil)))

(defparameter *code-directories-limit* 1000
  "How many files' code to keep.")

(defun forget-old-code (&optional (limit *code-directories-limit*))
  "If more than LIMIT files' code is kept, delete that of half as many: those
nothing was compiled for the longest."
  (let ((directories (remove-if-not (lambda (d) (eql (mismatch "code-" (car (last (pathname-directory d)))) 5))
				    (uiop:subdirectories (library-generation)))))
    (when (> (length directories) limit)
      (loop for (nil . d) in (sort (mapcar (lambda (d) (cons (or (ignore-errors (file-write-date d)) 0) d)) directories)
				   #'< :key #'car)
	    repeat (ceiling limit 2)
	    do (ignore-errors (uiop:delete-directory-tree d :validate t :if-does-not-exist :ignore))))))

(defun prepare-code-file (file)
  "Name FILE's fasls of this process, and see to its directory and the
stub.  The name of the one entry's."
  (let ((stub (merge-pathnames "code-stub.lisp" (library-generation)))
	(name (format nil "~36R" (random (expt 36 10) (make-random-state t)))))
    (unless (uiop:directory-exists-p (code-file-directory file))
      (forget-old-code))
    (ensure-directories-exist (code-file-directory file))
    (unless (and *code-stub* (probe-file *code-stub*))
      (unless (probe-file stub)
	(with-open-file (out stub :direction :output :if-exists :supersede)
	  (format out "(cl:in-package \"SCHEME\")~%(quasischeme-psyntax::library-code)~%")))
      (setq *code-stub* stub))
    (setf ;; its directory can be written
	  (code-file-fasl file) (merge-pathnames (format nil "~A.fasl" name) (code-file-directory file))
	  (code-file-temporary file) (merge-pathnames (format nil "~A.tmp" name) (code-file-directory file)))))

(defun add-code-fasl (entry fasl)
  "Add the fasl ENTRY to the end of FASL."
  (with-open-file (in entry :element-type '(unsigned-byte 8))
    (with-open-file (out fasl :element-type '(unsigned-byte 8)
			      :direction :output :if-exists :append :if-does-not-exist :create)
      (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
	(read-sequence bytes in)
	(write-sequence bytes out)))))

(defun call-with-kept-code (form file procedure translate &optional (key (code-key form)))
  "The values of core FORM's Lisp, which TRANSLATE, a function, makes: by
its compiled code in FILE, a CODE-FILE, if it's there; or compiled and put
there.  PROCEDURE is the one FORM, a lambda expression, is compiled for, or
NIL.  TRANSLATE returns NIL for a form that it evaluates itself, and the
values as a list.  KEY is FORM's key."
  (let* ((function (and key (gethash key (code-file-entries file)))))
    (if function
	(funcall (the function function) procedure)
	(multiple-value-bind (lisp values) (funcall translate)
	  (cond ((null lisp) (values-list values))
		((and key (not (code-file-closed file)) (<= (tree-size lisp) *eval-constraint-propagation-limit*)
		      (setq function (compile-code key (if procedure (with-identity lisp '%procedure) lisp) file)))
		 (funcall (the function function) procedure))
		(t (eval-compiled-or-interpreted (if procedure (with-identity lisp `',procedure) lisp))))))))
;;; ------------------------------------------------------------------
;;; Big programs

;;; A program too big for one compilation is many forms: its definitions
;;; are made top-level ones (HOIST-DEFINITIONS), and each procedure is
;;; compiled when it's first called.  Their names are gensyms, new in each
;;; run, which no key could hold.  So the program's variables are first
;;; given names that say which program they're of, and their number in it.

(defvar *named-programs* (qs::make-shared-hash-table :test 'equal)
  "The keys of the programs this process has given such names: once, as two
runs of a program have two sets of variables.")

(defun with-program-names (form key)
  "Core FORM, a program's, with each session's gensym that it binds named
by KEY and a number."
  (let ((names (make-hash-table :test 'eq)))
    (labels ((named (x name) (and (symbolp x) (string= (symbol-name x) name)))
	     (bind (v)
	       (when (and (symbolp v) v (symbol-package v) (session-gensym-p v) (not (gethash v names)))
		 (let ((new (intern (format nil "p$~A$~D" key (hash-table-count names)) "SCHEME")))
		   (setf (symbol-plist new) (copy-list (symbol-plist v)) (gethash v names) new))))
	     (formals (f) (loop while (consp f) do (bind (pop f))) (bind f))
	     (binders (x)
	       (cond ((or (atom x) (named (car x) "QUOTE")))
		     ((named (car x) "LAMBDA") (formals (cadr x)) (mapc #'binders (cddr x)))
		     ((named (car x) "CASE-LAMBDA")
		      (dolist (c (cdr x)) (formals (car c)) (mapc #'binders (cdr c))))
		     ((or (named (car x) "LETREC") (named (car x) "LETREC*"))
		      (dolist (b (cadr x)) (bind (car b)))
		      (dolist (b (cadr x)) (binders (cadr b)))
		      (mapc #'binders (cddr x)))
		     (t (loop for e on x while (consp e) do (binders (car e))))))
	     (rename (x)
	       (cond ((symbolp x) (values (gethash x names x)))
		     ((or (atom x) (named (car x) "QUOTE")) x)
		     (t (cons (rename (car x)) (rename (cdr x)))))))
      (binders form)
      (rename form))))

(defun code-pieces (forms)
  "What's to be known of FORMS, a big program's, transformed, to evaluate
them again without them: for each, (operator name . key) of a procedure's
definition, (operator name constant) of a constant's, or the key of another
form.  NIL if one can't be kept."
  (loop for form in forms
	for definition = (direct-definition-p form)
	for constant = (and definition (string= (symbol-name (car (third form))) "QUOTE"))
	for key = (or (code-key (if definition (third form) form)) (return nil))
	collect (cond (constant (list (first form) (second form) (second (third form))))
		      (definition (list* (first form) (second form) key))
		      (t key))))

(defun eval-big-program (form file)
  "HOST-EVAL-1, with full continuations, of core FORM, a program of many
forms once its definitions are hoisted, the compiled code of whose pieces is kept in FILE.  So is what
the pieces are (CODE-PIECES): another run transforms the program only if it
calls a procedure that none has called."
  (let* ((key (code-key form)) (pieces-key (format nil "~A-pieces" key)))
    (when (or (null key) (gethash key *named-programs*))
      (return-from eval-big-program (host-eval-1 form)))
    (setf (gethash key *named-programs*) t)
    (let ((form (with-program-names form key)) (host *host*) (closed *closed-program*) (forms nil))
      (labels ((transformed ()
		 (or forms
		     (let* ((*host* host) (*full-continuations* t) (*closed-program* closed)
			    (new (transform-top-level form)))
		       (setq forms (if (begin-form-p new) (cdr new) (list new))))))
	       (evaluate ()
		 (let* ((kept (gethash pieces-key (code-file-entries file)))
			(pieces (if kept (funcall (the function kept) nil) (code-pieces (transformed)))))
		   (when (and pieces (not kept) (not (code-file-closed file)))
		     (compile-code pieces-key `',pieces file))
		   (setq *closed-program* nil)
		   (eval-top-level-forms
		    (if pieces
			(loop for p in pieces for i from 0
			      collect (let ((get (let ((i i)) (lambda () (nth i (transformed))))))
					(cond ((stringp p) (make-piece :key p :form get :file file))
					      ((stringp (cddr p))
					       (make-piece :operator (first p) :name (second p) :key (cddr p)
							   :form (lambda () (third (funcall get))) :file file))
					      (t (make-piece :operator (first p) :name (second p)
							     :constant (third p))))))
			(transformed))))))
	(call-with-full-policy (lambda () (call-with-continuation-base #'evaluate)))))))
