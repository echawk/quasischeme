;;;; What cp0 knows beyond the form: a library's small procedures, inlined
;;;; where another library or the program calls them, and the procedures
;;;; of R6RS record types.
;;;;
;;;; A library's invoke code assigns each of its variables' locations
;;;; once.  From the optimized code NOTE-LIBRARY-INLINES keeps, on the
;;;; location's property list, what an importer can use in place of a
;;;; reference to it:
;;;;
;;;;   (:lambda (lambda (x) (* x x)))   a small procedure that isn't
;;;;				      recursive, its free variables
;;;;				      locations or primitives
;;;;   (:const 10)			      an immediate, or a symbol
;;;;
;;;; and of a record type descriptor, (:rtd fields total), its own fields
;;;; ((mutable? . name) ...) and how many there are with its ancestors'.
;;;; The cache writes them in the library's fasl (*NOTED-LIBRARY-INLINES*).
;;;; An importer compiled against one build of a library isn't loaded with
;;;; another's (its locations' names are in the library's id), so what was
;;;; inlined can't be out of date.  Library variables can't be assigned
;;;; from outside, and one its own library assigns has no such note.  The
;;;; variables of a REPL or a script can be defined again: none either.
;;;;
;;;; define-record-type (R6RS's) defines a type's procedures with
;;;; record-accessor and friends, closures made at run time, each call of
;;;; which was a full call.  EXPOSE-RECORDS replaces those expressions,
;;;; where the type is known, by lambdas over the primitives R7RS's
;;;; define-record-type uses, which are inline for a record of exactly the
;;;; type; cp0 then inlines them at the calls.
;;;;
;;;; QUASISCHEME_LIBRARY_INLINES=0 turns both off.

(in-package "QUASISCHEME-PSYNTAX")

(defvar *library-inlines* :unset
  "Whether to inline across libraries: QUASISCHEME_LIBRARY_INLINES=0 says not.")

#+sbcl (pushnew (lambda () (setq *library-inlines* :unset)) sb-ext:*init-hooks*)

(defun library-inlines-p ()
  (when (eq *library-inlines* :unset)
    (setq *library-inlines* (not (equal (uiop:getenv "QUASISCHEME_LIBRARY_INLINES") "0"))))
  *library-inlines*)

(defparameter *library-inline-limit* 60
  "The biggest procedure, in conses, noted for inlining elsewhere.")

(defvar *noted-library-inlines* :none
  "While a library's invoke code is compiled for the cache, ((location .
note) ...), the notes made.")

(defun library-inline (x)
  "The note on X if it's a library's location that has one."
  (and (symbolp x) x (get x 'library-inline) (library-inlines-p) (get x 'library-inline)))

(defun set-library-inlines (notes)
  "What a library's fasl does with *NOTED-LIBRARY-INLINES*."
  (loop for (location . note) in notes
	do (setf (get location 'library-location) t (get location 'library-inline) note)))

;;; ------------------------------------------------------------------
;;; Making the notes

(defun inlinable-datum-p (x)
  "Whether constant X is the same everywhere: no identity to keep."
  (or (null x) (typep x 'fixnum) (typep x 'double-float) (characterp x) (eq x t) (eq x qs:false)
      (and (symbolp x) (eq (symbol-package x) qs:scheme-package))))

(defun inlinable-body (lambda self locations)
  "LAMBDA, the value of a library's variable SELF, with its library's
variables replaced by their LOCATIONS, or NIL if it can't be used
elsewhere: it's recursive, assigns something, or has a constant with an
identity or a variable without a location."
  (let ((bound '()))
    (labels ((no () (return-from inlinable-body nil))
	     (reference (x)
	       (cond ((member x bound :test #'eq) x)
		     ((eq x self) (no))
		     ((gethash x locations))
		     ((get x 'library-location) x)
		     ((primitive-symbol-p x) x)
		     (t (no))))
	     (walk (e)
	       (cond ((and (symbolp e) e) (reference e))
		     ((atom e) (if (inlinable-datum-p e) e (no)))
		     ((and (symbolp (car e)) (not (member (car e) bound :test #'eq)) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			(:quote (if (or (name-marker-p e) (inlinable-datum-p (cadr e))) e (no)))
			(:primitive e)
			((:if :begin) (cons (car e) (mapcar #'walk (cdr e))))
			(:lambda
			  (let ((vars (formals-list (cadr e))))
			    (setq bound (append vars bound))
			    (list* (car e) (cadr e) (mapcar #'walk (cddr e)))))
			(t (no))))
		     (t (mapcar #'walk e)))))
      (walk lambda))))

(defun note-library-inlines (form)
  "Note what's known of each library location that FORM, cp0's output,
assigns once."
  (when (library-inlines-p)
    (let ((assignments '())				; (location . value)
	  (values (make-hash-table :test 'eq))		; variable -> its init
	  (locations (make-hash-table :test 'eq)))	; variable -> its location
      (labels ((bind (v init) (unless (assigned-p v) (setf (gethash v values) init)))
	       (walk (e)
		 (unless (or (atom e) (quote-p e))
		   (case (cp-keyword (car e))
		     ((:set! :define)
		      (let ((location (cadr e)) (value (caddr e)))
			(cond ((not (get location 'library-location)))
			      ;; (define location '#f) only declares it
			      ((and (eq (cp-keyword (car e)) :define) (quote-p value) (eq (cadr value) qs:false)))
			      (t (push (cons location value) assignments)))
			(walk value)))
		     ((:letrec :letrec*)
		      (loop for (v init) in (cadr e) do (bind v init))
		      (walk-all (cdr e)))
		     (t (when (and (cp-lambda-p (car e)) (proper-list-p (cadr (car e)))
				   (= (length (cadr (car e))) (length (cdr e))))
			  (mapc #'bind (cadr (car e)) (cdr e)))
			(walk-all e)))))
	       (walk-all (l) (loop for x on l while (consp x) do (walk (car x)))))
	(walk form)
	(setq assignments
	      (remove-if (lambda (a) (> (count (car a) assignments :key #'car :test #'eq) 1)) assignments))
	(loop for (location . value) in assignments
	      when (and (symbolp value) (vi value) (not (assigned-p value)))
		do (setf (gethash value locations) location))
	(loop for (location . value) in assignments
	      for variable = (and (symbolp value) value)
	      for init = (if variable (gethash variable values) value)
	      for note = (cond ((null init) nil)
			       ((and (constant-p init) (inlinable-datum-p (constant-value init)))
				(list :const (constant-value init)))
			       ((and (cp-lambda-p init) (<= (tree-size init) *library-inline-limit*))
				(let ((body (inlinable-body init variable locations)))
				  (and body (list :lambda body))))
			       ((record-type-note init)))
	      when note
		do (setf (get location 'library-inline) note)
		   (when (listp *noted-library-inlines*)
		     (push (cons location note) *noted-library-inlines*)))))))

;;; ------------------------------------------------------------------
;;; Using them (cp0's CP-CALL and CP-REF)

(defun imported-procedure (x)
  "A CPB for the procedure X, a free variable, names, if there's a note of it."
  (let ((note (and (symbolp x) (not (vi x)) (library-inline x))))
    (when (eq (first note) :lambda)
      (or (gethash x *imported-procedures*)
	  (setf (gethash x *imported-procedures*)
		(let ((lambda (second note)))
		  ;; its variables known to the walk; every inlining renames
		  ;; them, so that they aren't bound twice
		  (analyze lambda)
		  (make-cpb x :lambda lambda)))))))

(defun imported-constant (x)
  "X's value as a constant expression, if X is a free variable with a note of it."
  (let ((note (and (symbolp x) (not (vi x)) (library-inline x))))
    (and (eq (first note) :const) (cp-quote (second note)))))

;;; ------------------------------------------------------------------
;;; R6RS record types

(defun record-type-note (init &optional (known #'library-inline))
  "(:rtd fields total) if INIT, a call of make-record-type-descriptor, is
known to have these fields: written out, and its parent, if it has one,
known too."
  (when (and (equal (primitive-call-name init) "make-record-type-descriptor") (= (length init) 7))
    (destructuring-bind (name parent uid sealed opaque fields) (cdr init)
      (declare (ignore name uid sealed opaque))
      (let ((parent-note (cond ((false-constant-p parent) '(:rtd () 0))
			       ((symbolp parent) (funcall known parent))))
	    (fields (and (quote-p fields) (simple-vector-p (cadr fields)) (coerce (cadr fields) 'list))))
	(when (and (eq (first parent-note) :rtd)
		   (quote-p (seventh init))
		   (every (lambda (f) (and (consp f) (consp (cdr f)) (null (cddr f)) (symbolp (cadr f)))) fields))
	  (list :rtd
		(mapcar (lambda (f) (cons (string= (qs:scheme-symbol-name (car f)) "mutable") (cadr f))) fields)
		(+ (length fields) (third parent-note))))))))

(defun false-constant-p (e) (and (quote-p e) (eq (cadr e) qs:false)))

(defun expose-records (form)
  "FORM with each call of record-accessor, record-mutator,
record-predicate and record-constructor on a record type it knows
replaced by a lambda.  *VI* is FORM's; the lambdas' variables are new."
  (if (not (and (library-inlines-p) (primitive-symbol-p (sym "r7rs:record-ref"))))
      form
      (let ((types (make-hash-table :test 'eq))
	    (inits (make-hash-table :test 'eq))
	    (lambda-name (sym "lambda")))
	(labels ((known (v) (or (gethash v types) (and (not (vi v)) (library-inline v))))
		 (bind (v init)
		   (unless (assigned-p v)
		     (let ((note (or (record-type-note init #'known) (constructor-note init))))
		       (when note (setf (gethash v types) note)))
		     (when (or (quote-p init) (cp-lambda-p init)) (setf (gethash v inits) init))))
		 (init-of (e) (if (symbolp e) (gethash e inits) e))
		 (constructor-note (e)
		   ;; without a parent's: (:rcd rtd protocol)
		   (when (and (equal (primitive-call-name e) "make-record-constructor-descriptor") (= (length e) 4))
		     (destructuring-bind (rtd parent protocol) (cdr e)
		       (and (symbolp rtd) (vi rtd) (eq (first (known rtd)) :rtd)
			    (init-of parent) (false-constant-p (init-of parent))
			    (let ((p (init-of protocol)))
			      (cond ((null p) nil)
				    ((false-constant-p p) (list :rcd rtd nil))
				    ;; its own maker takes all the fields only
				    ;; without a parent type
				    ((= (length (second (known rtd))) (third (known rtd)))
				     (list :rcd rtd protocol))))))))
		 (variables (n)
		   (loop repeat n
			 collect (let ((v (make-lexical "r")))
				   (setf (gethash v *vi*) (let ((i (make-vi))) (setf (vi-binds i) 1 (vi-kind i) :param) i))
				   v)))
		 (field (rtd index)
		   ;; the field's place among them all, and (mutable? . name)
		   (let ((note (and (symbolp rtd) (known rtd))) (k (constant-value index)))
		     (when (and (eq (first note) :rtd) (integerp k) (< -1 k (length (second note))))
		       (values (+ (- (third note) (length (second note))) k) (nth k (second note))))))
		 (exposed (e)
		   ;; E, its parts walked, or what replaces it
		   (let ((name (primitive-call-name e)))
		     (or (cond ((and (equal name "record-accessor") (= (length e) 3))
				(multiple-value-bind (i field) (field (second e) (third e))
				  (when i
				    (let ((v (variables 1)))
				      `(,lambda-name ,v (,(sym "r7rs:record-ref") ,(car v) ,(second e)
							 ,(cp-quote i) ,(cp-quote (cdr field))))))))
			       ((and (equal name "record-mutator") (= (length e) 3))
				(multiple-value-bind (i field) (field (second e) (third e))
				  (when (and i (car field))
				    (let ((v (variables 2)))
				      `(,lambda-name ,v (,(sym "r7rs:record-set!") ,(car v) ,(second e)
							 ,(cp-quote i) ,(cadr v) ,(cp-quote (cdr field))))))))
			       ((and (equal name "record-predicate") (= (length e) 2)
				     (symbolp (second e)) (eq (first (known (second e))) :rtd))
				(let ((v (variables 1)))
				  `(,lambda-name ,v (,(sym "r7rs:record?") ,(car v) ,(second e)))))
			       ((and (equal name "record-constructor") (= (length e) 2) (symbolp (second e))
				     (eq (first (known (second e))) :rcd))
				(destructuring-bind (rtd protocol) (cdr (known (second e)))
				  (let* ((v (variables (third (known rtd))))
					 (maker `(,lambda-name ,v (,(sym "r7rs:make-record") ,rtd (,(sym "vector") ,@v)))))
				    (if protocol (list protocol maker) maker)))))
			 e)))
		 (walk (e)
		   (cond ((atom e) e)
			 ((quote-p e) e)
			 ((and (cp-lambda-p (car e)) (proper-list-p (cadr (car e)))
			       (= (length (cadr (car e))) (length (cdr e))))
			  ;; a let: its inits first
			  (let ((inits (mapcar #'walk (cdr e))))
			    (mapc #'bind (cadr (car e)) inits)
			    (cons (list* (car (car e)) (cadr (car e)) (mapcar #'walk (cddr (car e)))) inits)))
			 ((and (symbolp (car e)) (not (vi (car e))) (member (cp-keyword (car e)) '(:letrec :letrec*)))
			  (list* (car e)
				 (mapcar (lambda (b) (let ((init (walk (cadr b)))) (bind (car b) init) (list (car b) init)))
					 (cadr e))
				 (mapcar #'walk (cddr e))))
			 ((and (cp-lambda-p e) (consp (cdr e))) (list* (car e) (cadr e) (mapcar #'walk (cddr e))))
			 ((and (symbolp (car e)) (not (vi (car e))) (eq (cp-keyword (car e)) :case-lambda))
			  (cons (car e) (mapcar (lambda (c) (cons (car c) (mapcar #'walk (cdr c)))) (cdr e))))
			 (t (exposed (mapcar #'walk e))))))
	  (walk form)))))
