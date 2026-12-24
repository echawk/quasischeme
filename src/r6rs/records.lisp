; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-R6RS -*-

;;;; (rnrs records procedural (6)) and (rnrs records inspection (6)),
;;;; library report chapter 6.  (rnrs records syntactic (6)) is psyntax's
;;;; DEFINE-RECORD-TYPE, which expands into calls to these.
;;;;
;;;; A record is one object: on SBCL, an instance of RECORD (its type
;;;; descriptor) longer than RECORD's own slots, the fields, the parent
;;;; type's first, in the instance after them (docs/optimizations.md,
;;;; idea 2: before, the fields were a second object, a simple vector).
;;;; Elsewhere a RECORD holds a simple vector of the fields.  RECORD-FIELD
;;;; and (SETF RECORD-FIELD) reach a field by index.  A record type
;;;; descriptor is a record too, whose own fields (Chez mode's, of types
;;;; descending from #!base-rtd) are set after it is made, so it keeps
;;;; them in a vector, RTD-EXTRAS.

(in-package "QUASISCHEME-R6RS")

;;; Defined in conditions.lisp; records signal violations through it.
(declaim (ftype function r6rs-assertion-violation))

#+sbcl
(defstruct (record (:constructor nil) (:copier nil))
  rtd)
#-sbcl
(defstruct (record (:constructor %%make-record (rtd values)))
  rtd values)

;;; A record type descriptor is itself a record, as in Chez Scheme: of
;;; the type *BASE-RTD* (Chez's #!base-rtd), or of a type descending from
;;; it whose fields each descriptor of it has besides (Chez's
;;; $make-record-type, src/chez/host.lisp).
(defvar *base-rtd*)

(defstruct (rtd (:include record (rtd *base-rtd*) #-sbcl (values #()))
		(:constructor %make-rtd))
  (extras #())			; its own fields, if its type descends from *BASE-RTD*
  name parent uid sealed opaque
  fields			; simple-vector of (mutable-p . name), own fields only
  (count 0))			; number of fields including inherited ones

(defstruct (rcd (:constructor %make-rcd (rtd parent protocol)))
  rtd parent protocol)

;;; Fields

#+sbcl
(defmacro record-field-start ()
  "The index of a record's first field in the instance: after RECORD's
slots."
  (sb-kernel:dd-length (sb-kernel:find-defstruct-description 'record)))

#+sbcl (defvar *record-layout* (sb-kernel:find-layout 'record))

#+sbcl
(defmacro set-instance-layout (instance layout)
  "Set INSTANCE's layout: (setf sb-kernel:%instance-layout) in newer SBCLs,
sb-kernel::%set-instance-layout in older ones (2.2.9, Debian's)."
  (let ((old (find-symbol "%SET-INSTANCE-LAYOUT" "SB-KERNEL")))
    (if (and old (fboundp old))
	`(,old ,instance ,layout)
	`(setf (sb-kernel:%instance-layout ,instance) ,layout))))

(declaim (inline allocate-record record-field (setf record-field) record-field-count))

(defun allocate-record (rtd n)
  "A record of type RTD with N fields, each 0 until set."
  #+sbcl (let ((r (sb-kernel:%make-instance (+ (record-field-start) n))))
	   (set-instance-layout r *record-layout*)
	   (setf (record-rtd r) rtd)
	   r)
  #-sbcl (%%make-record rtd (make-array n :initial-element 0)))

(defun record-field (r i)
  #+sbcl (if (rtd-p r) (svref (rtd-extras r) i) (sb-kernel:%instance-ref r (+ (record-field-start) i)))
  #-sbcl (if (rtd-p r) (svref (rtd-extras r) i) (svref (record-values r) i)))

(defun (setf record-field) (value r i)
  #+sbcl (if (rtd-p r)
	     (setf (svref (rtd-extras r) i) value)
	     (setf (sb-kernel:%instance-ref r (+ (record-field-start) i)) value))
  #-sbcl (if (rtd-p r)
	     (setf (svref (rtd-extras r) i) value)
	     (setf (svref (record-values r) i) value)))

(defun record-field-count (r)
  (cond ((rtd-p r) (length (rtd-extras r)))
	#+sbcl (t (- (sb-kernel:%instance-length r) (record-field-start)))
	#-sbcl (t (length (record-values r)))))

(defmacro init-record-field (r i value)
  "Set field I of R, a record ALLOCATE-RECORD just made (not a type
descriptor)."
  #+sbcl `(setf (sb-kernel:%instance-ref ,r (+ (record-field-start) ,i)) ,value)
  #-sbcl `(setf (record-field ,r ,i) ,value))

(defun %make-record (rtd values)
  "A record of type RTD whose fields are VALUES, a sequence."
  (let ((r (allocate-record rtd (length values))))
    (if (listp values)
	(loop for x in values for i from 0 do (setf (record-field r i) x))
	(loop for x across values for i from 0 do (setf (record-field r i) x)))
    r))

#+sbcl
(defun record-values (r)
  "A new simple vector of R's fields."
  (let ((v (make-array (record-field-count r))))
    (dotimes (i (length v) v) (setf (svref v i) (record-field r i)))))

(defun scheme-name (x) (if (symbolp x) (qs:scheme-symbol-name x) x))

;; readably, as forms that make them again: see "Constants" below
(defmethod print-object ((r rtd) stream)
  (if (and *print-readably* (rtd-uid r))
      (format stream "#.~S" (rtd-load-form r))
      (print-unreadable-object (r stream) (format stream "Record-type ~A" (scheme-name (rtd-name r))))))
(defmethod print-object ((r rcd) stream)
  (if (and *print-readably* (constant-rcd-p r))
      (format stream "#.~S" (rcd-load-form r))
      (print-unreadable-object (r stream)
	(format stream "Record-constructor ~A" (scheme-name (rtd-name (rcd-rtd r)))))))
(defmethod print-object ((r record) stream)
  (if (and *print-readably* (rtd-uid (record-rtd r)))
      (format stream "#.(~S '~S '~S)" 'revive-record (record-rtd r) (record-values r))
      (print-unreadable-object (r stream) (format stream "Record ~A" (scheme-name (rtd-name (record-rtd r)))))))

(defun check-rtd (who x)
  (unless (rtd-p x) (qs:scheme-error "~A: not a record-type descriptor: ~S" who x)))

(defvar *nongenerative-types* (make-hash-table :test 'eq)
  "uid -> rtd, for nongenerative record types (6.3).")

(unless (boundp '*base-rtd*)
  (let ((base (%make-rtd :rtd nil :name "base-rtd" :uid '$base-rtd :fields #())))
    (setf (record-rtd base) base
	  (gethash '$base-rtd *nongenerative-types*) base
	  *base-rtd* base)))

(defun field-spec (spec)
  (unless (and (consp spec) (consp (cdr spec)) (symbolp (cadr spec)))
    (qs:scheme-error "make-record-type-descriptor: bad field spec ~S" spec))
  (let ((kind (qs:scheme-symbol-name (car spec))))
    (cons (cond ((string= kind "mutable") t)
		((string= kind "immutable") nil)
		(t (qs:scheme-error "make-record-type-descriptor: bad field spec ~S" spec)))
	  (cadr spec))))

(defun make-rtd-of (name parent uid sealed opaque own)
  (%make-rtd :name name :parent parent :uid uid :sealed sealed
	     :opaque (or opaque (and parent (rtd-opaque parent)))
	     :fields own
	     :count (+ (if parent (rtd-count parent) 0) (length own))))

(defprim "make-record-type-descriptor" (name parent uid sealed opaque fields)
  (let ((parent (if (eq parent qs:false) nil parent))
	(uid (if (eq uid qs:false) nil uid)))
    (when parent
      (check-rtd "make-record-type-descriptor" parent)
      (when (rtd-sealed parent)
	(qs:scheme-error "make-record-type-descriptor: parent ~A is sealed" (rtd-name parent))))
    (let ((existing (and uid (gethash uid *nongenerative-types*))))
      (or existing
	  (let ((rtd (make-rtd-of name parent uid (truthy sealed) (truthy opaque)
				  (map 'simple-vector #'field-spec fields))))
	    (when uid (setf (gethash uid *nongenerative-types*) rtd))
	    rtd)))))

(defprim "record-type-descriptor?" (x) (bool (rtd-p x)))

;;; Constants.  A record of a nongenerative type, its type descriptor and
;;; a constructor descriptor with no protocol can be constants in compiled
;;; code (a cached library's syntax objects are psyntax's records; the
;;; Nanopass framework's macros quote the types they make as they expand).
;;; A descriptor loads, as in Chez, as the type with its uid, made then if
;;; the running Lisp has none.  So that the library cache
;;; (src/library-cache.lisp) can write one in the Lisp source it compiles,
;;; each prints readably (above) as a #. form.

(defvar *record-field-types* (trivial-garbage:make-weak-hash-table :test 'eq :weakness :key)
  "Record-type descriptor -> its own fields' types: names (strings), or
NIL for any value.  Chez's (src/chez/host.lisp).")

(defun nongenerative-rtd (uid)
  (or (gethash uid *nongenerative-types*)
      (error "No record type has the uid ~S." uid)))

(defun loaded-rtd (uid name parent sealed opaque fields types)
  "The record type whose uid is UID, made if there is none."
  (or (gethash uid *nongenerative-types*)
      (let ((rtd (make-rtd-of name parent uid sealed opaque (coerce fields 'simple-vector))))
	(when types (setf (gethash rtd *record-field-types*) types))
	(setf (gethash uid *nongenerative-types*) rtd))))

(defun uid-or-lose (rtd object)
  (or (rtd-uid rtd)
      (error "~S can't be a constant in compiled code: its record type is generative." object)))

(defun rtd-load-form (r)
  (flet ((name (x)
	   (if (and (symbolp x) (null (symbol-package x))) (qs::gensym-load-form x) `',x)))
    (let ((uid (name (uid-or-lose r r))))
      (if (eq (record-rtd r) *base-rtd*)
	  (if (eq r *base-rtd*)
	      `(nongenerative-rtd ,uid)
	      `(loaded-rtd ,uid ,(name (rtd-name r)) ',(rtd-parent r) ,(rtd-sealed r) ,(rtd-opaque r)
			   (list ,@(loop for (mutable-p . field) across (rtd-fields r)
					 collect `(cons ,mutable-p ,(name field))))
			   ',(gethash r *record-field-types*)))
	  ;; a type whose descriptor has fields of its own must be there
	  `(nongenerative-rtd ,uid)))))

(defun constant-rcd-p (rcd)
  (loop for r = rcd then (rcd-parent r)
	while r
	always (and (null (rcd-protocol r)) (rtd-uid (rcd-rtd r)))))

(defun rcd-load-form (r)
  `(%make-rcd ',(rcd-rtd r) ',(rcd-parent r) nil))

(defmethod make-load-form ((r rtd) &optional environment)
  (declare (ignore environment))
  (rtd-load-form r))

(defmethod make-load-form ((r rcd) &optional environment)
  (declare (ignore environment))
  (if (constant-rcd-p r)
      (rcd-load-form r)
      (error "~S can't be a constant in compiled code." r)))

(defmethod make-load-form ((r record) &optional environment)
  (declare (ignore environment))
  (uid-or-lose (record-rtd r) r)
  ;; The fields are set apart from creating the record, which may be
  ;; among them.
  (values `(allocate-record ',(record-rtd r) ,(record-field-count r))
	  `(fill-record ,r ',(record-values r))))

(defun fill-record (r values)
  (loop for x across values for i from 0 do (setf (record-field r i) x)))

(defun revive-record (rtd values)
  (%make-record rtd values))

(defprim "make-record-constructor-descriptor" (rtd parent-rcd protocol)
  (check-rtd "make-record-constructor-descriptor" rtd)
  (let ((parent-rcd (if (eq parent-rcd qs:false) nil parent-rcd))
	(protocol (if (eq protocol qs:false) nil protocol)))
    (when (and parent-rcd (not (rtd-parent rtd)))
      (qs:scheme-error "make-record-constructor-descriptor: ~A has no parent" (rtd-name rtd)))
    (%make-rcd rtd parent-rcd protocol)))

;;; record-constructor (6.3).  A protocol receives a procedure p and
;;; returns the constructor.  For a base type p takes the field values;
;;; for a derived type p takes the parent constructor's arguments and
;;; returns a procedure that takes this type's own field values.  The
;;; record built always has the *most derived* type, FINAL.

(defun parent-rcd-of (rcd)
  (or (rcd-parent rcd)
      (let ((parent (rtd-parent (rcd-rtd rcd))))
	(and parent (%make-rcd parent nil nil)))))

(defun default-protocol (rtd)
  (let ((parent (rtd-parent rtd)))
    (if (null parent)
	#'identity
	(let ((nparent (rtd-count parent)))
	  (lambda (n)
	    (lambda (&rest all)
	      (apply (apply n (subseq all 0 (min nparent (length all))))
		     (nthcdr nparent all))))))))

(defun constructor-maker (rcd final tail)
  "The procedure the protocol of RCD is handed, when building a record of
type FINAL whose fields after RCD's type's are TAIL."
  (let* ((rtd (rcd-rtd rcd))
	 (nown (length (rtd-fields rtd)))
	 (check (lambda (own)
		  (unless (= (length own) nown)
		    (qs:scheme-error "~A constructor: expected ~D field values, got ~D"
				     (rtd-name rtd) nown (length own))))))
    (if (null (rtd-parent rtd))
	(lambda (&rest own)
	  (funcall check own)
	  (%make-record final (append own tail)))
	(let ((parent-rcd (parent-rcd-of rcd)))
	  (lambda (&rest parent-args)
	    (lambda (&rest own)
	      (funcall check own)
	      (apply (build-constructor parent-rcd final (append own tail)) parent-args)))))))

(defun build-constructor (rcd final tail)
  (funcall (or (rcd-protocol rcd) (default-protocol (rcd-rtd rcd)))
	   (constructor-maker rcd final tail)))

(defprim "record-constructor" (rcd)
  (unless (rcd-p rcd) (qs:scheme-error "record-constructor: not a constructor descriptor: ~S" rcd))
  (build-constructor rcd (rcd-rtd rcd) '()))

(defun rtd-descends-p (rtd ancestor)
  (loop for r = rtd then (rtd-parent r)
	while r
	thereis (eq r ancestor)))

;;; Is X a record of type RTD or a subtype?  Inline, with the common case
;;; -- exactly RTD -- first: psyntax's own records (syntax objects, ribs)
;;; are tested this way all through every expansion.
(declaim (inline record-of-type-p))
(defun record-of-type-p (x rtd)
  (and (record-p x)
       (let ((r (record-rtd x))) (or (eq r rtd) (rtd-descends-p r rtd)))))

(defprim "record-predicate" (rtd)
  (check-rtd "record-predicate" rtd)
  (lambda (x) (bool (record-of-type-p x rtd))))

(defun field-index (who rtd k)
  (unless (and (integerp k) (< -1 k (length (rtd-fields rtd))))
    (qs:scheme-error "~A: bad field index ~S for ~A" who k (rtd-name rtd)))
  (+ (- (rtd-count rtd) (length (rtd-fields rtd))) k))

;;; What R7RS's define-record-type (src/r7rs/syntax.sls) defines its
;;; procedures with, so that they are procedures of the program's own,
;;; called directly, rather than closures made by record-accessor and
;;; friends.  WHO names the procedure for errors.

(defprim "r7rs:record-ref" (x rtd i who)
  (unless (record-of-type-p x rtd)
    (r6rs-assertion-violation who "not a record of the right type" x))
  (record-field x i))

(defprim "r7rs:record-set!" (x rtd i value who)
  (unless (record-of-type-p x rtd)
    (r6rs-assertion-violation who "not a record of the right type" x))
  (setf (record-field x i) value)
  qs:unspecific)

(defprim "r7rs:record?" (x rtd) (bool (record-of-type-p x rtd)))

(defprim "r7rs:make-record" (rtd values) (%make-record rtd values))

(defprim "record-accessor" (rtd k)
  (check-rtd "record-accessor" rtd)
  (let ((i (field-index "record-accessor" rtd k))
	(name (cdr (svref (rtd-fields rtd) k))))
    (lambda (x)
      (unless (record-of-type-p x rtd)
	(r6rs-assertion-violation name "not a record of the right type" x))
      (record-field x i))))

(defprim "record-mutator" (rtd k)
  (check-rtd "record-mutator" rtd)
  (let ((i (field-index "record-mutator" rtd k))
	(field (svref (rtd-fields rtd) k)))
    (unless (car field)
      (qs:scheme-error "record-mutator: field ~A of ~A is immutable"
		       (qs:scheme-symbol-name (cdr field)) (rtd-name rtd)))
    (lambda (x v)
      (unless (record-of-type-p x rtd)
	(r6rs-assertion-violation (cdr field) "not a record of the right type" x))
      (setf (record-field x i) v)
      qs:unspecific)))

;;; 6.4 Inspection

;; R6RS's: a record type descriptor is not a record (Chez's is: chez.lisp)
(defprim "record?" (x) (bool (and (record-p x) (not (rtd-p x)) (not (rtd-opaque (record-rtd x))))))
(defprim "record-rtd" (x)
  (unless (and (record-p x) (not (rtd-opaque (record-rtd x))))
    (r6rs-assertion-violation "record-rtd" "not a non-opaque record" x))
  (record-rtd x))
(defprim "record-type-name" (rtd) (check-rtd "record-type-name" rtd) (rtd-name rtd))
(defprim "record-type-parent" (rtd) (check-rtd "record-type-parent" rtd) (or (rtd-parent rtd) qs:false))
(defprim "record-type-uid" (rtd)
  (check-rtd "record-type-uid" rtd)
  (cond ((rtd-uid rtd))
	;; Chez's have one: a gensym (src/chez/host.lisp)
	(qs:*chez-reader* (chez-rtd-uid rtd))
	(t qs:false)))
(defprim "record-type-generative?" (rtd) (check-rtd "record-type-generative?" rtd) (bool (null (rtd-uid rtd))))
(defprim "record-type-sealed?" (rtd) (check-rtd "record-type-sealed?" rtd) (bool (rtd-sealed rtd)))
(defprim "record-type-opaque?" (rtd) (check-rtd "record-type-opaque?" rtd) (bool (rtd-opaque rtd)))
(defprim "record-type-field-names" (rtd)
  (check-rtd "record-type-field-names" rtd)
  (map 'simple-vector #'cdr (rtd-fields rtd)))
(defprim "record-field-mutable?" (rtd k)
  (check-rtd "record-field-mutable?" rtd)
  (field-index "record-field-mutable?" rtd k)
  (bool (car (svref (rtd-fields rtd) k))))

