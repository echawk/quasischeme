; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; Compiled libraries: a cache of expanded, compiled library files
;;;;
;;;; Importing a library from source means expanding it with psyntax,
;;;; translating the result to Lisp and compiling that with COMPILE,
;;;; which takes most of the time.  After a library is expanded from a
;;;; file, its visit and invoke code are translated and compiled with
;;;; COMPILE-FILE into a fasl under *LIBRARY-CACHE-DIRECTORY*, along with
;;;; what psyntax's INSTALL-LIBRARY needs: its id, name, version, the
;;;; specs of the libraries it was expanded against, and its export
;;;; substitution and environment (plain data: psyntax's labels and marks
;;;; are interned gensyms, and its records are vectors).
;;;;
;;;; Before psyntax expands a library from source, LOAD-COMPILED-LIBRARY
;;;; looks for a fasl keyed by the library's form (after include and
;;;; cond-expand) and by BUILD-SIGNATURE.  It installs the library from
;;;; the fasl only if every library it was expanded against now has the
;;;; same id: a dependency that was expanded again has a new id, so its
;;;; dependents are expanded again too (and recompiled).
;;;;
;;;; Library ids are gensyms.  Those of psyntax's image and of the R7RS
;;;; standard libraries (expanded at boot with WITH-BOOT-GENSYMS) are the
;;;; same in every session; those of libraries loaded from the cache are
;;;; the ones they were compiled with.  A library expanded in this
;;;; session whose id is neither (a REPL definition, say) has dependents
;;;; that can't be cached, so they aren't written.

(in-package "QUASISCHEME-PSYNTAX")

(defvar *library-cache* t
  "True to load and write compiled libraries, unless the environment
variable QUASISCHEME_LIBRARY_CACHE is 0, no or off.")

(defvar *library-cache-directory* nil
  "Where compiled libraries are written; if NIL, the directory named by
the environment variable QUASISCHEME_LIBRARY_CACHE_DIRECTORY, else
quasischeme/libraries/ in the XDG cache directory (~/.cache).")

;;; The environment is consulted when the cache is used, not when this
;;; file is loaded: a saved image (the command line's) reads it at run
;;; time.

(defun library-cache-p ()
  (and *library-cache*
       (not (member (uiop:getenv "QUASISCHEME_LIBRARY_CACHE") '("0" "no" "off")
		    :test #'equalp))))

(defun library-cache-directory ()
  (or *library-cache-directory*
      (let ((dir (uiop:getenv "QUASISCHEME_LIBRARY_CACHE_DIRECTORY")))
	(and dir (plusp (length dir)) (uiop:ensure-directory-pathname dir)))
      (uiop:xdg-cache-home "quasischeme" "libraries/")))

(defvar *pending-libraries* '()
  "(name key text form) for each library being looked for: LOCATE-LIBRARY
returns its form rather than reading it again, and the library is
written to the cache once it has been expanded.")

(defvar *cached-ids* (make-hash-table :test 'eq)
  "Ids of libraries this session expanded and wrote to the cache.")

(defvar *compiled-library* nil
  "Set by a compiled library's fasl as it loads.")

;;; ------------------------------------------------------------------
;;; Keys

(defun fnv-1a (string &optional (hash #xcbf29ce484222325))
  (declare (type (unsigned-byte 64) hash))
  (loop for c across string
	do (setq hash (ldb (byte 64 0) (* (logxor hash (char-code c)) #x100000001b3))))
  hash)

(defun compute-build-signature ()
  "A digest of what compiled code depends on: the Lisp, and the files
Quasischeme is built from (their names and dates)."
  (let ((root (asdf:system-source-directory :quasischeme)))
    (format nil "~36R"
	    (fnv-1a
	     (with-output-to-string (s)
	       (format s "~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
	       (dolist (pattern '("src/*.lisp" "src/*.qso" "src/*.sls" "src/r6rs/*.lisp" "src/r7rs/*.*"
				  "src/compat/*.*" "src/chez/*.*" "src/guile/*.*" "src/interop/*.*"
				  "vendor/psyntax/psyntax-quasischeme.pp"))
		 (dolist (file (sort (mapcar #'namestring (directory (merge-pathnames pattern root)))
				     #'string<))
		   (format s "~A ~A~%" file (file-write-date file)))))))))

;;; Computed as this file loads, so that a saved image keeps the
;;; signature of what it was built from.
(defvar *build-signature* (compute-build-signature))

(defun build-signature ()
  "*BUILD-SIGNATURE*, and the optimization level (src/cp0.lisp), which
compiled code depends on too."
  (let ((level (optimize-level)))
    (if (= level 2) *build-signature* (format nil "~A-O~D" *build-signature* level))))

;;; ------------------------------------------------------------------
;;; Gensyms in constants (GENSYM-CONSTANT, src/core.lisp)

(defun gensym-p (x)
  "Is X a gensym of Scheme's (#{name unique}, Chez's (gensym)), not a
variable of the code's?"
  (and (symbolp x) x (null (symbol-package x)) (not (get x 'scheme-lexical))))

(defun map-constant (function x memo &optional (p #'gensym-p))
  "A copy of constant X, which may share parts or be cyclic, with each
gensym in it (or each atom that satisfies P) replaced by FUNCTION's value
of it.  MEMO, an EQ table, has the copies made so far."
  (labels ((walk (x)
	     (cond ((and (atom x) (funcall p x)) (funcall function x))
		   ((symbolp x) x)
		   ((gethash x memo))
		   ((consp x)
		    (let ((head (list nil)))
		      (loop with tail = head
			    do (setf (gethash x memo) tail
				     (car tail) (walk (car x)))
			       (let ((next (cdr x)))
				 (cond ((and (consp next) (not (gethash next memo)))
					(setf tail (setf (cdr tail) (list nil))
					      x next))
				       (t (setf (cdr tail) (walk next))
					  (return)))))
		      head))
		   ((simple-vector-p x)
		    (let ((new (make-array (length x))))
		      (setf (gethash x memo) new)
		      (dotimes (i (length x) new) (setf (svref new i) (walk (svref x i))))))
		   ((and (typep x 'qs-r6rs::record) (not (qs-r6rs::rtd-p x)))
		    (let* ((n (qs-r6rs::record-field-count x))
			   (new (qs-r6rs::allocate-record (qs-r6rs::record-rtd x) n)))
		      (setf (gethash x memo) new)
		      (dotimes (i n new)
			(setf (qs-r6rs::record-field new i) (walk (qs-r6rs::record-field x i))))))
		   ((qs::annotation-p x)
		    (let ((new (copy-structure x)))
		      (setf (gethash x memo) new
			    (qs::annotation-expression new) (walk (qs::annotation-expression x))
			    (qs::annotation-stripped new) (walk (qs::annotation-stripped x)))
		      new))
		   ((qs::box-p x)
		    (let ((new (qs::make-box nil)))
		      (setf (gethash x memo) new
			    (qs::box-contents new) (walk (qs::box-contents x)))
		      new))
		   (t x))))
    (walk x)))

(defun map-quotations (function form)
  "FORM, Lisp code, with FUNCTION's value of each (quote x) in it."
  (labels ((walk (x)
	     (cond ((atom x) x)
		   ((and (eq (car x) 'quote) (consp (cdr x)) (null (cddr x))) (funcall function x))
		   (t (loop with changed = nil and result = '()
			    for tail = x then (cdr tail)
			    while (consp tail)
			    do (let ((new (walk (car tail))))
				 (unless (eq new (car tail)) (setq changed t))
				 (push new result))
			    finally (return (if changed (nreconc result tail) x)))))))
    (walk form)))

(defun gensyms-in-constants-p (form)
  "Has Lisp code FORM a gensym in a quotation?"
  (let ((memo (make-hash-table :test 'eq)))
    (map-quotations (lambda (q)
		      (map-constant (lambda (g) (declare (ignore g)) (return-from gensyms-in-constants-p t))
				    (second q) memo)
		      q)
		    form)
    nil))

(defun dumpable-gensyms (form)
  "FORM, Lisp code for COMPILE-FILE, with its quoted gensyms made
constants that load as the same gensyms in every process."
  (if (not (gensyms-in-constants-p form))
      form
      (let ((memo (make-hash-table :test 'eq)))
	(map-quotations
	 (lambda (q)
	   (if (gensym-p (second q))
	       ;; not a GENSYM-CONSTANT, which the compiler would take for
	       ;; the structure it is until loaded
	       `(load-time-value ,(qs::gensym-load-form (second q)) t)
	       `',(map-constant (lambda (g)
				  (qs::gensym-constant (qs:scheme-symbol-name g) (qs::gensym-unique-name g)))
				(second q) memo)))
	 form))))

(defun form-text (form)
  "FORM printed readably, without its source annotations, or NIL if it
can't be (it holds a Lisp object, such as the (cl <package>) bridge's
functions).  A gensym written #{name unique} is, with its unique name."
  (handler-case
      (with-standard-io-syntax
	(let ((*package* (find-package "SCHEME"))
	      (*print-circle* t)
	      (*print-readably* t))
	  (prin1-to-string
	   (printable-constants
	    (map-constant (lambda (g)
			    (let ((unique (get g 'qs::gensym-unique-name)))
			      (if unique (qs::gensym-constant (qs:scheme-symbol-name g) unique) g)))
			  (strip-annotations form) (make-hash-table :test 'eq))))))
    (error () nil)))

(defun library-key (text)
  (format nil "~36R" (fnv-1a text (fnv-1a (format nil "~A ~A" (build-signature)
						  (if *full-continuations* "full" "escape"))))))

;;; Generations.  Every key holds the build signature, so each rebuild
;;; of Quasischeme from changed sources made a new set of compiled files
;;; and orphaned the old, and the caches only grew (to gigabytes).  Each
;;; cache now keeps a signature's files in a directory of their own, and
;;; the first use in a process removes all but the most recently used
;;; other one: two builds can share a machine (a checkout and a stash,
;;; say) without wiping each other's.

(defvar *pruned-generations* '()
  "The cache directories this process has pruned.")

(defvar *generations* (qs::make-shared-hash-table :test 'equal)
  "(parent . signature) -> the generation directory, once made.")

(defun cache-generation (parent signature)
  "PARENT/<SIGNATURE's hash>/, made and marked used; on the first call for
PARENT in this process, PARENT's other generations, but the most
recently used one, are deleted."
  (let ((key (cons (namestring parent) signature)))
    (or (gethash key *generations*)
	(setf (gethash key *generations*) (cache-generation-1 parent signature)))))

#+sbcl (pushnew (lambda () (clrhash *generations*) (setq *pruned-generations* '())) sb-ext:*init-hooks*)

(defun cache-generation-1 (parent signature)
  (let* ((parent (uiop:ensure-directory-pathname parent))
	 (dir (uiop:merge-pathnames* (format nil "~36R/" (fnv-1a signature)) parent))
	 (stamp (merge-pathnames ".used" dir))
	 (used (ignore-errors (file-write-date stamp))))
    ;; marked and pruned at most hourly: pruning lists the generation (a
    ;; few thousand files for Racket's), a tenth of starting racket
    (unless (and used (< (- (get-universal-time) used) 3600))
      (ensure-directories-exist stamp)
      (ignore-errors (with-open-file (out stamp :direction :output :if-exists :supersede)
		       (write-line signature out)))
      (unless (member (namestring parent) *pruned-generations* :test #'string=)
	(push (namestring parent) *pruned-generations*)
	(ignore-errors (prune-generations parent dir))))
    dir))

(defun prune-generations (parent current)
  (let* ((others (remove (namestring current)
			 (remove-if-not (lambda (d) (probe-file (merge-pathnames ".used" d)))
					(uiop:subdirectories parent))
			 :key #'namestring :test #'string=))
	 (by-use (sort others #'> :key (lambda (d) (or (ignore-errors (file-write-date (merge-pathnames ".used" d))) 0)))))
    (dolist (old (cdr by-use))
      (uiop:delete-directory-tree old :validate t :if-does-not-exist :ignore))
    ;; a load killed partway leaves its chunks (src/guile/cache.lisp)
    (dolist (dir (append (uiop:subdirectories parent) (uiop:subdirectories current)))
      (when (and (uiop:string-prefix-p "chunks-" (car (last (pathname-directory dir))))
		 (< (or (ignore-errors (file-write-date dir)) 0) (- (get-universal-time) 3600)))
	(uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(defun library-generation ()
  (cache-generation (library-cache-directory) (build-signature)))

(defun library-fasl (key)
  (merge-pathnames (make-pathname :name key :type "fasl") (library-generation)))

;;; What the printer has no syntax for: NaNs, and the unique objects a
;;; constant may be ((void), folded, the end of file)

(defstruct (printed-constant (:constructor printed-constant (value))) value)

(defparameter *constant-photons*
  '(qs:unspecific qs:eof-object qs:unassigned qs::bwp-object)
  "The variables of the unique objects a library's code may quote.")

(defmethod print-object ((x printed-constant) stream)
  (let ((value (printed-constant-value x)))
    (if (typep value 'double-float)
	(format stream "#.(~S ~D)" 'float-features:bits-double-float (float-features:double-float-bits value))
	(format stream "#.~S" (find value *constant-photons* :key #'symbol-value)))))

(defun printable-constants (form)
  "FORM, Lisp code to print and read back, with its NaNs and unique
objects made objects that print as code that makes, or finds, them."
  (flet ((map-constants (function)
	   (map-constant function form (make-hash-table :test 'eq)
			 (lambda (x)
			   (or (and (typep x 'double-float) (qs:nan-p x))
			       (and (qs::photon-p x) (find x *constant-photons* :key #'symbol-value) t))))))
    (if (block found (map-constants (lambda (x) (declare (ignore x)) (return-from found t))) nil)
	(map-constants #'printed-constant)
	form)))

;;; ------------------------------------------------------------------
;;; Which ids are the same from session to session

(defun session-gensym-p (symbol)
  (let ((name (symbol-name symbol)))
    (and (> (length name) (length *gensym-prefix*))
	 (string= *gensym-prefix* name :end2 (length *gensym-prefix*)))))

(defun stable-id-p (id)
  (or (not (session-gensym-p id)) (gethash id *cached-ids*)))

(defmacro with-boot-gensyms (&body body)
  "Run BODY with gensyms named the same in every session: for libraries
that are always expanded at boot, so that their ids, labels and
locations are the ones compiled libraries were expanded against."
  `(let ((*gensym-prefix* "g$boot$") (*gensym-count* 0))
     ,@body))

;;; ------------------------------------------------------------------
;;; Loading

(defvar *compiled-libraries* :none
  "While a fasl of several compiled libraries loads (an ASDF component's,
src/asdf.lisp): the list they're collected on.")

(defun register-compiled-library (text &rest install-arguments)
  "Called by a compiled library's fasl."
  (setq *compiled-library* (cons text install-arguments))
  (unless (eq *compiled-libraries* :none)
    (push *compiled-library* *compiled-libraries*)))

(defun compile-library-form (form)
  "Expand and install library FORM (resolved: includes read), writing it
to the compiled-library cache as LOAD-COMPILED-LIBRARY would: the fasl
it's in, or NIL if it can't be cached (its expansion holds Lisp
objects, or it was expanded against a library of this session only)."
  (let* ((name (cadr form))
	 (text (form-text form))
	 (key (and text (library-key text))))
    (when key
      (push (list name key text form) *pending-libraries*))
    (eval-library form)
    (when key
      (setf *pending-libraries* (remove name *pending-libraries* :key #'car :test #'equal))
      (let ((fasl (library-fasl key)))
	(and (probe-file fasl) fasl)))))

(defvar *library-properties* (make-hash-table :test 'eq)
  "Id of a library compiled with properties (define-property) -> them, as
psyntax's library-properties lists them.")

(defun note-library-properties (id properties)
  (setf (gethash id *library-properties*) properties))

(defun install-with-properties (arguments)
  "Install the compiled library psyntax's INSTALL-LIBRARY takes ARGUMENTS
for, and its properties, whose values its visit code gives."
  (apply (entry "psyntax:install-library") (append arguments (list t)))
  (let ((properties (gethash (first arguments) *library-properties*)))
    (when properties
      (funcall (entry "psyntax:install-properties!") (second arguments) properties))))

(defun install-compiled-libraries (compiled)
  "Install each of COMPILED, as REGISTER-COMPILED-LIBRARY records them,
if every library each was expanded against is still the one it was;
true if they all were installed."
  (when (every (lambda (c) (dependencies-current-p (cdr c))) compiled)
    (dolist (c compiled t)
      (mark-library-locations (nth 7 (cdr c)))		; its env
      (install-with-properties (cdr c)))))

(defun load-compiled-library (name)
  "psyntax's LIBRARY-LOADER: install library NAME from the cache and
return #t, or return #f for psyntax to expand it from source."
  (let ((form (and (library-cache-p) (locate-library name))))
    (when (or (null form) (eq form qs:false))
      (return-from load-compiled-library qs:false))
    (let ((text (form-text form)))
      (unless text (return-from load-compiled-library qs:false))
      (let* ((key (library-key text))
	     (fasl (library-fasl key)))
	(push (list name key text form) *pending-libraries*)
	(if (install-cached-library fasl text)
	    (progn (setf *pending-libraries* (remove name *pending-libraries* :key #'car :test #'equal))
		   t)
	    qs:false)))))

(defun install-cached-library (fasl text)
  "Install the library compiled into FASL, if there is one, it was
compiled from TEXT, and every library it was expanded against is still
the one it was; true if it was installed."
  (handler-case
      (when (probe-file fasl)
        (let ((*compiled-library* nil))
          (handler-bind ((warning #'muffle-warning))
            (load fasl))
          (when (and *compiled-library*
                     (equal (car *compiled-library*) text)
                     (dependencies-current-p (cdr *compiled-library*)))
            (destructuring-bind (id name version imp* vis* inv* subst env visit invoke)
                (cdr *compiled-library*)
              (when (and (functionp visit) (functionp invoke))
                (mark-library-locations env)
                (install-with-properties (list id name version imp* vis* inv* subst env visit invoke))
                t)))))
    ;; Expansion on a miss writes a replacement. Leaving the old file
    ;; in place until then also preserves a concurrent writer's result.
    (error () nil)))

;;; A library file whose library a macro makes at its top level, as Chez
;;; allows (src/chez/chez.lisp), is cached by its forms' text and the ids
;;; of the libraries its imports named, the macro's among them.

(defun file-library-text (forms imported)
  "The text that keys a library file of FORMS, which import the libraries
named IMPORTED (now installed), or NIL if it can't be cached."
  (let ((ids (mapcar (lambda (name)
		       (car (handler-case (funcall (entry "psyntax:library-spec-by-name") name)
			      (error () nil))))
		     imported)))
    (and (every #'identity ids)
	 (every #'stable-id-p ids)
	 (form-text (list forms ids)))))

(defun call-with-cached-file-library (name text thunk)
  "Install library NAME from the cache entry for TEXT (FILE-LIBRARY-TEXT)
if it is current; else call THUNK, which defines it, and cache what it
defined.  True if it was installed from the cache."
  (if (and text (library-cache-p))
      (let* ((key (library-key text))
	     (fasl (library-fasl key)))
	(or (install-cached-library fasl text)
	    (progn
	      (push (list name key text nil) *pending-libraries*)
	      (unwind-protect (progn (funcall thunk) nil)
		(setf *pending-libraries* (remove name *pending-libraries* :key #'car :test #'equal))))))
      (progn (funcall thunk) nil)))

(defun dependencies-current-p (install-arguments)
  "Whether each library a compiled library was expanded against is
installed (or can be) with the same id."
  (destructuring-bind (id name version imp* vis* inv* &rest more) install-arguments
    (declare (ignore id name version more))
    (every (lambda (spec)
	     (let ((current (handler-case (funcall (entry "psyntax:library-spec-by-name") (cadr spec))
			      (error () nil))))
	       (and current (eq (car current) (car spec)))))
	   (remove-duplicates (append imp* vis* inv*) :key #'car))))

;;; ------------------------------------------------------------------
;;; Writing

;;; The translator records each global it sees defined as a procedure,
;;; and compiles later calls to it as calls to a Lisp function; it then
;;; compiles another definition of it as an assignment.  So a library's
;;; code is translated once, here, and that translation serves both the
;;; fasl and this session: the library is installed again with thunks
;;; from the fasl (or, if it couldn't be written, thunks that evaluate
;;; the same translation).

(defun library-expanded (id name version imp* vis* inv* subst env visit-thunk invoke-thunk)
  "psyntax's LIBRARY-EXPANDED-HOOK: write library NAME to the cache if
it was being looked for (it came from a file) and everything it was
expanded against is the same from session to session."
  (mark-library-locations env)
  (let ((pending (assoc name *pending-libraries* :test #'equal)))
    (when pending
      (setf *pending-libraries* (remove pending *pending-libraries*))
      (when (and (library-cache-p)
		 (every (lambda (spec) (stable-id-p (car spec))) (append imp* vis* inv*)))
	(destructuring-bind (key text form) (cdr pending)
	  (declare (ignore form))
	  (let* ((data (list id name version imp* vis* inv* subst env))
		 (visit-core (definitions (funcall visit-thunk)))
		 (visit (thunk-form visit-core))
		 (*noted-safe-locations* '())
		 (*noted-library-inlines* '())
		 (invoke-core (funcall invoke-thunk))
		 (invoke (progn (find-captureless-locations invoke-core)
				(thunk-form invoke-core)))
		 (compiled (write-compiled-library key text data visit invoke *noted-safe-locations*
						   *noted-captureless-locations* *noted-library-inlines*)))
	    (if compiled
		(setf (gethash id *cached-ids*) t)
		;; evaluated as psyntax would, whatever SBCL can't compile
		;; interpreted
		(setq compiled (list* text (append data (list (lambda () (host-eval-1 visit-core))
							      (lambda () (host-eval-1 invoke-core)))))))
	    (apply (entry "psyntax:install-library") (append (cdr compiled) (list t)))))))
    qs:unspecific))

(defun definitions (visit-code)
  "VISIT-CODE, a sequence of global assignments of macro transformers,
with the assignments made definitions: psyntax gives the locations
their values directly, and the translator warns of assignments to
undefined variables."
  (cond ((and (consp visit-code) (keyword-p (car visit-code) "BEGIN"))
	 (cons (car visit-code) (mapcar #'definitions (cdr visit-code))))
	((and (consp visit-code) (keyword-p (car visit-code) "SET!"))
	 (cons (sym "define") (cdr visit-code)))
	(t visit-code)))

(defparameter *thunk-chunk-size* 200
  "The most forms of a compiled library's body compiled as one function.")

(defparameter *thunk-chunk-conses* 20000
  "The most conses of a compiled library's body compiled as one function
(one form may be more): arm64's conditional branches reach 1 MB.")

(defun body-chunks (forms)
  "FORMS in runs of at most *THUNK-CHUNK-SIZE* forms and, but for a run
of one, *THUNK-CHUNK-CONSES* conses."
  (let ((chunks '()) (chunk '()) (n 0) (size 0))
    (dolist (form forms)
      (let ((s (tree-size form)))
	(when (and chunk (or (>= n *thunk-chunk-size*) (> (+ size s) *thunk-chunk-conses*)))
	  (push (nreverse chunk) chunks)
	  (setq chunk '() n 0 size 0))
	(push form chunk)
	(incf n)
	(incf size s)))
    (when chunk (push (nreverse chunk) chunks))
    (nreverse chunks)))

(defun chunked-body (body &optional declarations)
  "BODY, a translated library body: if a long PROGN (in a LOCALLY, maybe),
its forms in chunks, each a function compiled on its own.  SBCL's code
object holds at most 2047 functions, and the body of e's (sys sys) is
2539 of them.  The forms are definitions of globals, closed, so a chunk
is too; each has the LOCALLY's DECLARATIONS."
  (cond ((and (consp body) (eq (car body) 'locally)
	      (let ((forms (member-if-not (lambda (x) (and (consp x) (eq (car x) 'declare))) (cdr body))))
		(and forms (null (cdr forms)))))
	 (let ((decls (remove-if-not (lambda (x) (and (consp x) (eq (car x) 'declare))) (cdr body))))
	   `(locally ,@decls ,(chunked-body (car (last body)) (append declarations decls)))))
	((and (consp body) (eq (car body) 'progn) (cddr body)
	      (or (> (length (cdr body)) *thunk-chunk-size*) (> (tree-size body) *thunk-chunk-conses*)))
	 `(progn
	    ,@(loop for chunk in (body-chunks (cdr body))
		    collect `(funcall (load-time-value (lambda () (locally ,@declarations ,@chunk)) t)))))
	(t body)))

(defun thunk-form (core)
  "A Lisp lambda expression running CORE, a psyntax core form."
  (let* ((form (checked-core core))	; a big body's definitions hoisted
	 (body (chunked-body
		(handler-bind ((warning #'muffle-warning))
		  (translate-core (if *full-continuations* (transform-top-level form) (open-top-level form)) t))))
	 ;; the session that compiles a library defines its meta
	 ;; definitions as it expands, and then its visit code again
	 (body #+sbcl `(handler-bind ((sb-kernel:redefinition-warning #'muffle-warning)) ,body)
	       #-sbcl body))
    (if *full-continuations*
	`(lambda () (call-with-continuation-base (lambda () ,body)))
	`(lambda () ,body))))

(defun write-compiled-library (key text data visit invoke &optional safe-locations captureless inlines)
  "Compile a library into its fasl and load it: what it registers, or
NIL if that didn't work.  SAFE-LOCATIONS are its exports' locations
that hold procedures that can't capture (see FIND-SAFE-LOCATIONS),
CAPTURELESS all its locations, if nothing in it can (NEVER-CAPTURES-P),
and INLINES what importers may use in line (src/cplibrary.lisp)."
  (let* ((fasl (library-fasl key))
	 (temp (format nil "~A-~36R" key (random (expt 36 8) (make-random-state t))))
	 (lisp (make-pathname :name temp :type "lisp" :defaults fasl))
	 (temp-fasl (make-pathname :name temp :type "fasl" :defaults fasl)))
    (prog1
	(handler-case
	    (let ((code (dumpable-gensyms `(progn
			   ,@(and safe-locations `((note-safe-locations ',safe-locations)))
			   ,@(and captureless `((note-captureless-locations ',captureless)))
			   ,@(and inlines `((set-library-inlines ',inlines)))
			   ,@(let ((properties (funcall (entry "psyntax:library-properties") (first data))))
			       (and properties `((note-library-properties ',(first data) ',properties))))
			   (register-compiled-library
			    ',text ,@(mapcar (lambda (x) `',x) data) ,visit ,invoke)))))
	      (ensure-directories-exist lisp)
	      (with-open-file (out lisp :direction :output :if-exists :supersede)
		(with-standard-io-syntax
		  (let ((*package* (find-package "SCHEME"))
			(*print-circle* t)
			(*print-readably* t))
		    (format out ";;; ~A, compiled by Quasischeme.~%" (second data))
		    (print `(in-package "SCHEME") out)
		    (print (printable-constants code) out))))
	      (handler-bind ((warning #'muffle-warning))
		(with-standard-io-syntax
		  (let ((*package* (find-package "SCHEME"))
			;; the compiler's notes on generated code are noise;
			;; a failure still shows as FAILURE-P
			(*error-output* (make-broadcast-stream))
			(*standard-output* (make-broadcast-stream)))
		    (flet ((compiled-p ()
			     (multiple-value-bind (output warnings-p failure-p)
				 ;; with constraint propagation, whatever
				 ;; CALL-WITH-SIZE-POLICY is loading this in: SBCL
				 ;; can fail without it (src/psyntax.lisp)
				 (let (#+sbcl (sb-c::*constraint-propagate* t))
				   (if *full-continuations*
				       (call-with-full-policy (lambda () (compile-file lisp :output-file temp-fasl :verbose nil :print nil)))
				       (compile-file lisp :output-file temp-fasl :verbose nil :print nil)))
			       (declare (ignore warnings-p))
			       (and output (not failure-p)))))
		      (unless (or (call-with-host-compiler-options #'compiled-p)
				  #+sbcl (call-without-jump-tables #'compiled-p))
			(error "compiling ~A failed" lisp))))))
	      (let ((*compiled-library* nil))
		(handler-bind ((warning #'muffle-warning))
		  (load temp-fasl))
		(when *compiled-library*
		  (uiop:rename-file-overwriting-target temp-fasl fasl)
		  *compiled-library*)))
	  (error () nil))
      (ignore-errors (delete-file lisp))
      (ignore-errors (when (probe-file temp-fasl) (delete-file temp-fasl))))))

;;; ------------------------------------------------------------------

(defvar *library-loaders* '()
  "Functions tried, in order, after the compiled-library cache, as
psyntax's LIBRARY-LOADER: each takes a library name, and may install the
library itself and return true (src/chez/chez.lisp: a library file whose
library a macro makes, as Chez allows).")

(defun load-library (name)
  "psyntax's LIBRARY-LOADER: the cache, then *LIBRARY-LOADERS*."
  (let ((loaded (load-compiled-library name)))
    (prog1 (if (and loaded (not (eq loaded qs:false)))
	       loaded
	       (or (some (lambda (loader) (funcall loader name)) *library-loaders*)
		   qs:false))
      (qs::maybe-sweep-symbols))))

(defun install-library-cache-hooks ()
  "Point psyntax's library loader and expansion hook here (in an image
that has them)."
  (when (and (boundp (location (sym "psyntax:library-loader")))
	     (boundp (location (sym "psyntax:library-expanded-hook"))))
    (funcall (host-ref "psyntax:library-loader") #'load-library)
    (funcall (host-ref "psyntax:library-expanded-hook") #'library-expanded)))
