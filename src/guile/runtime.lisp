; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-

;;;; libguile's data and primitives, in Lisp (docs/guile.md, stage 1).
;;;;
;;;; Guile's Scheme (boot-9, psyntax, ice-9) runs on what libguile, in C,
;;;; provides.  The parts here are the ones that aren't Quasischeme's
;;;; already:
;;;;
;;;;   structs and vtables, which Guile's records, its Tree-IL and its
;;;;     modules are made of; applicable structs (parameters, procedures
;;;;     with setters) are funcallable instances, so they are procedures;
;;;;   variables, the boxes modules hold;
;;;;   Guile's hash tables (one table, any of hashq-/hashv-/hash- on it),
;;;;     whose handles are the pairs the table keeps;
;;;;   fluids, on the R7RS layer's parameter states, with the stack of
;;;;     outer values fluid-ref* reads;
;;;;   syntax objects and macros (make-syntax, make-syntax-transformer);
;;;;   the module system's C half: module-variable and friends, which
;;;;     read boot-9's module records;
;;;;   errors: scm-error, and Lisp errors raised as Guile exceptions.
;;;;
;;;; Every other primitive Guile and Quasischeme have in common (car,
;;;; string-append, ...) is Quasischeme's own procedure: see
;;;; INSTALL-ROOT-BINDINGS in src/guile/boot.lisp.

(in-package "QUASISCHEME-GUILE")

(defvar *guile-primitives* (make-hash-table :test 'equal)
  "Guile's primitives defined here: name -> function.")

(defmacro defguile (name lambda-list &body body)
  "Define Guile primitive NAME (a string)."
  `(setf (gethash ,name *guile-primitives*)
	 (named-lambda-for ,name ,lambda-list ,@body)))

(defmacro named-lambda-for (name lambda-list &body body)
  (declare (ignore name))
  `(lambda ,lambda-list ,@body))

(declaim (inline bool truthy))
;; the booleans' values as constants of the code (they're inline): not
;; reads of the special variables, each with its check that it's bound
(defun bool (x) (if x (load-time-value qs:true t) (load-time-value qs:false t)))
(defun truthy (x) (not (eq x (load-time-value qs:false t))))
;; (truep (bool x)) is x (src/psyntax.lisp, PUSH-TRUEP)
(setf (get 'bool 'qsx::truep-of) t)

(defvar *unspecified* qs:unspecific)

(defvar *fast-maps* '()
  "The maps FAST-MAP-WRAPPER made (the root's, (scheme base)'s, (srfi
srfi-1)'s), which a guarded procedure's %guile-map1 stands for.")

(defvar *fast-for-eachs* '() "The same for FAST-FOR-EACH-WRAPPER's for-each.")

(defun fast-list-procedures (name)
  (if (string= name "map") *fast-maps* *fast-for-eachs*))

(defvar *program-arguments* '() "What Guile's (program-arguments) returns.")

(defun guile-error (key subr message args &optional (rest qs:false))
  "Raise Guile exception KEY as scm-error does."
  (funcall (gethash "scm-error" *guile-primitives*) key subr message args rest))

(defvar *dispatching-primitive* nil
  "The name of the primitive a GOOPS primitive generic is calling: its
wrong-type error is then a Lisp WRONG-TYPE-DISPATCH, so that the
generic's methods are tried instead (src/guile/goops.lisp).")

(define-condition wrong-type-dispatch (error) ())

(defun wrong-type (subr pos obj)
  (when (and *dispatching-primitive* (equal subr *dispatching-primitive*))
    (error 'wrong-type-dispatch))
  (guile-error (ssym "wrong-type-arg") subr "Wrong type argument in position ~A: ~S"
	       (list pos obj) (list obj)))

;;; ------------------------------------------------------------------
;;; Structs and vtables
;;;
;;; A struct is a vtable and a vector of fields.  A vtable is a struct
;;; too, whose first 8 fields are standard-vtable-fields: layout (a
;;; symbol such as pwpwuw), flags, finalizer, printer, name, size,
;;; unboxed fields, reserved; user fields follow.  As in Guile, a
;;; field whose layout letter is h ("hidden") gets no initializer from
;;; make-struct's arguments.

(defconstant +vtable-flag-vtable+ 2)
(defconstant +vtable-flag-applicable-vtable+ 4)
(defconstant +vtable-flag-applicable+ 8)
(defconstant +vtable-flag-setter-vtable+ 16)
(defconstant +vtable-flag-setter+ 32)

(defparameter *standard-vtable-fields* "pwuhuhpwphuhuhuh")
(defconstant +vtable-offset-user+ 8)
(defconstant +vtable-index-layout+ 0)
(defconstant +vtable-index-flags+ 1)
(defconstant +vtable-index-printer+ 3)
(defconstant +vtable-index-name+ 4)
(defconstant +vtable-index-size+ 5)

(defstruct (gstruct (:constructor %make-gstruct (vtable slots)) (:copier nil))
  vtable
  (slots #() :type simple-vector))

(defstruct (vtable (:include gstruct) (:constructor %make-vtable (vtable slots)) (:copier nil))
  (nfields 0 :type fixnum)
  (flags 0 :type fixnum)
  (hidden '() :type list)		; the hidden fields' indices
  (layout-cache nil))			; (layout symbol name . no u field), for INIT-SLOTS


;;; A record (a struct of a plain vtable, all its fields given, as
;;; make-struct/simple and /no-tail make them) is one object: an SBCL
;;; instance of GRECORD's layout whose slot is its vtable, the fields
;;; after it, so that making one is one allocation, not a GSTRUCT and a
;;; slots vector (gcbench's trees in Guile mode).  Other structs, vtables
;;; and GOOPS instances among them, are GSTRUCTs: GOOPS swaps their slots.
(defstruct (grecord (:constructor nil) (:copier nil))
  vtable)

(defconstant +grecord-fields-start+ (+ sb-vm:instance-data-start 1)
  "The index (%INSTANCE-REF) of a record's first field.")

(declaim (inline grecord-field-count grecord-ref (setf grecord-ref)))
(defun grecord-field-count (x)
  (- (sb-kernel:%instance-length x) +grecord-fields-start+))
(defun grecord-ref (x i) (sb-kernel:%instance-ref x (+ i +grecord-fields-start+)))
(defun (setf grecord-ref) (v x i) (setf (sb-kernel:%instance-ref x (+ i +grecord-fields-start+)) v))

(defclass applicable-struct (sb-mop:funcallable-standard-object)
  ((vtable :initarg :vtable :accessor astruct-vtable)
   (slots :initarg :slots :accessor astruct-slots))
  (:metaclass sb-mop:funcallable-standard-class))

(defun refresh-applicable (s)
  "Make applicable struct S call its field 0 (after a change of it): that
procedure is S's own code, not called by it."
  (let ((f (svref (astruct-slots s) 0)))
    (sb-mop:set-funcallable-instance-function
     s (if (functionp f)
	   f
	   ;; nothing to call yet: the error, when it is called
	   (lambda (&rest args)
	     (declare (dynamic-extent args))
	     (apply (the function (svref (astruct-slots s) 0)) args))))))

(defun make-applicable-struct (vtable slots)
  (let ((s (make-instance 'applicable-struct :vtable vtable :slots slots)))
    (refresh-applicable s)
    s))

(declaim (inline struct-p))
(defun struct-p (x) (or (gstruct-p x) (grecord-p x) (typep x 'applicable-struct)))

(defun struct-vtable-of (s)
  (cond ((gstruct-p s) (gstruct-vtable s))
	((grecord-p s) (grecord-vtable s))
	(t (astruct-vtable s))))

(defun struct-slots-of (s)
  "S's fields, a simple vector: a record's a copy (STRUCT-FIELD sets one)."
  (cond ((gstruct-p s) (gstruct-slots s))
	((grecord-p s) (let ((v (make-array (grecord-field-count s))))
			 (dotimes (i (length v) v) (setf (svref v i) (grecord-ref s i)))))
	(t (astruct-slots s))))

(defun struct-field-count (s)
  (cond ((gstruct-p s) (length (gstruct-slots s)))
	((grecord-p s) (grecord-field-count s))
	(t (length (astruct-slots s)))))

(defun struct-field (s i)
  (if (grecord-p s) (grecord-ref s i) (svref (struct-slots-of s) i)))
(defun (setf struct-field) (v s i)
  (cond ((grecord-p s) (setf (grecord-ref s i) v))
	(t (setf (svref (struct-slots-of s) i) v)
	   (when (and (eql i 0) (typep s 'applicable-struct)) (refresh-applicable s))
	   v)))

(defun layout-string (layout)
  (cond ((symbolp layout) (symbol-name layout))	; made by make-struct-layout: kept as written
	((stringp layout) layout)
	(t (wrong-type "make-struct" 1 layout))))

(defun layout-symbol (string)
  ;; Layout symbols are Scheme symbols, with Guile's name
  (ssym string))

(defun parse-layout (layout)
  "Field count and hidden field indices of LAYOUT."
  (let* ((s (qs:scheme-symbol-name (if (stringp layout) (layout-symbol layout) layout)))
	 (n (floor (length s) 2)))
    (values n (loop for i below n
		    when (char= (char s (1+ (* 2 i))) #\h) collect i))))

(defun field-default (layout-string i)
  (if (char= (char layout-string (* 2 i)) #\u) 0 qs:false))

(defun vtable-layout-string (vtable)
  "VTABLE's layout as a string: kept per layout symbol, not made at each
make-struct."
  (let ((symbol (svref (gstruct-slots vtable) 0))
	(cache (vtable-layout-cache vtable)))
    (if (and cache (eq (car cache) symbol))
	(cadr cache)
	(let ((string (qs:scheme-symbol-name symbol)))
	  ;; (symbol string . plain-p)
	  (setf (vtable-layout-cache vtable) (list* symbol string (plain-layout-p string)))
	  string))))

(defun plain-layout-p (layout)
  "Whether LAYOUT (a string) has no unboxed (u) field."
  (loop for i from 0 below (length layout) by 2 never (char= (char layout i) #\u)))

(defun init-slots (vtable inits &optional (who "make-struct"))
  ;; a record's: every field given, none unboxed or hidden
  (when (and (not (logtest (vtable-flags vtable) +vtable-flag-vtable+))
	     (= (length inits) (vtable-nfields vtable)))
    (vtable-layout-string vtable)
    (when (cddr (vtable-layout-cache vtable))
      (let ((v (make-array (vtable-nfields vtable))))
	(loop for x in inits for i of-type fixnum from 0 do (setf (svref v i) x))
	(return-from init-slots v))))
  (let* ((n (vtable-nfields vtable))
	 (hidden (vtable-hidden vtable))
	 (layout (vtable-layout-string vtable))
	 (slots (make-array n)))
    ;; a vtable's hidden fields (flags, size, ...) take no initializer;
    ;; other structs' fields all do, as in Guile 3
    (let ((skip (and (logtest (vtable-flags vtable) +vtable-flag-vtable+) hidden)))
      (dotimes (i n)
	(setf (svref slots i)
	      (if (and inits (not (member i skip)))
		  (let ((x (pop inits)))
		    (when (and (char= (char layout (* 2 i)) #\u) (not (integerp x)))
		      (wrong-type who (+ i 2) x))
		    x)
		  (field-default layout i)))))
    (when inits
      (guile-error (ssym "misc-error") who "too many initializers" '()))
    slots))

(defun inherited-vtable-flags (meta layout)
  "The flags a vtable of LAYOUT gets from its vtable META, as Guile's
scm_i_struct_inherit_vtable_magic computes them."
  (let ((meta-flags (vtable-flags meta))
	(string (qs:scheme-symbol-name layout)))
    (logior (if (and (>= (length string) (length *standard-vtable-fields*))
		     (string= *standard-vtable-fields* string
			      :end2 (length *standard-vtable-fields*)))
		+vtable-flag-vtable+ 0)
	    (if (logtest meta-flags +vtable-flag-applicable-vtable+)
		+vtable-flag-applicable+ 0)
	    (if (logtest meta-flags +vtable-flag-setter-vtable+)
		(logior +vtable-flag-applicable+ +vtable-flag-setter+) 0))))

(defvar *vtables* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Each named vtable (set-struct-vtable-name!, as records are) -> its
GOOPS class, or NIL until GOOPS starts (src/guile/goops.lisp).")

(defun make-vtable-from-slots (meta slots)
  "SLOTS made into a vtable whose vtable is META: its layout parsed,
its flags computed as Guile's scm_i_struct_inherit_vtable_magic does.  A
GOOPS class is made before its layout is known (%init-layout! gives it
one): it has no fields until then."
  (let ((layout (svref slots 0)))
    (when (stringp layout) (setf (svref slots 0) (setq layout (layout-symbol layout))))
    (let ((v (%make-vtable meta slots)))
      (if (and layout (symbolp layout) (not (eq layout qs:false)) (not (keywordp layout)))
	  (multiple-value-bind (n hidden) (parse-layout layout)
	    (let ((flags (logior (let ((f (svref slots +vtable-index-flags+))) (if (integerp f) f 0))
				 (inherited-vtable-flags meta layout))))
	      (setf (vtable-nfields v) n (vtable-hidden v) hidden (vtable-flags v) flags
		    (svref slots +vtable-index-flags+) flags
		    (svref slots +vtable-index-size+) n)))
	  (let ((flags (logand (vtable-flags meta)
			       (logior +vtable-flag-applicable-vtable+ +vtable-flag-setter-vtable+))))
	    (setf (vtable-flags v) (logior (if (logtest flags +vtable-flag-applicable-vtable+) +vtable-flag-applicable+ 0)
					   (if (logtest flags +vtable-flag-setter-vtable+)
					       (logior +vtable-flag-applicable+ +vtable-flag-setter+) 0))
		  (svref slots +vtable-index-flags+) (vtable-flags v))))
      v)))

(defun make-struct* (vtable inits &optional (who "make-struct"))
  (unless (vtable-p vtable) (wrong-type who 1 vtable))
  (let ((slots (init-slots vtable inits who))
	(flags (vtable-flags vtable)))
    (cond ((logtest flags +vtable-flag-vtable+) (make-vtable-from-slots vtable slots))
	  ((logtest flags +vtable-flag-applicable+) (make-applicable-struct vtable slots))
	  (t (%make-gstruct vtable slots)))))

(defun make-root-vtable (flags)
  "A vtable-vtable of standard-vtable-fields, its own vtable when it's
<standard-vtable>."
  (let* ((n (/ (length *standard-vtable-fields*) 2))
	 (slots (make-array n :initial-element 0)))
    (setf (svref slots 0) (layout-symbol *standard-vtable-fields*)
	  (svref slots +vtable-index-printer+) qs:false
	  (svref slots +vtable-index-name+) qs:false)
    (let ((v (%make-vtable nil slots)))
      (multiple-value-bind (n hidden) (parse-layout (svref slots 0))
	(setf (vtable-nfields v) n (vtable-hidden v) hidden
	      (vtable-flags v) (logior +vtable-flag-vtable+ flags)
	      (svref slots +vtable-index-flags+) (vtable-flags v)
	      (svref slots +vtable-index-size+) n))
      v)))

(defvar *standard-vtable*
  (let ((v (make-root-vtable 0))) (setf (gstruct-vtable v) v) v))

(defvar *applicable-struct-vtable*
  (let ((v (make-root-vtable +vtable-flag-applicable-vtable+)))
    (setf (gstruct-vtable v) *standard-vtable*)
    v))

(defvar *applicable-struct-with-setter-vtable*
  (let ((v (make-root-vtable (logior +vtable-flag-applicable-vtable+ +vtable-flag-setter-vtable+))))
    (setf (gstruct-vtable v) *standard-vtable*)
    v))

(defvar *procedure-with-setter-vtable*
  (make-struct* *applicable-struct-with-setter-vtable* (list (layout-symbol "pwpw"))))

(defun check-index (who s i)
  (unless (and (typep i 'fixnum) (< -1 i (struct-field-count s)))
    (guile-error (ssym "out-of-range") who "Value out of range: ~S" (list i) (list i))))

(defguile "struct?" (x) (bool (struct-p x)))
(defguile "struct-vtable?" (x) (bool (vtable-p x)))
(defguile "struct-vtable" (s)
  (unless (struct-p s) (wrong-type "struct-vtable" 1 s))
  (struct-vtable-of s))
(defguile "struct-ref" (s i)
  ;; a record's field in range first: its accessor's call
  (cond ((and (grecord-p s) (typep i 'fixnum) (< -1 i (grecord-field-count s)))
	 (grecord-ref s i))
	((and (gstruct-p s) (typep i 'fixnum) (< -1 i (length (gstruct-slots s))))
	 (svref (gstruct-slots s) i))
	(t
	 (unless (struct-p s) (wrong-type "struct-ref" 1 s))
	 (check-index "struct-ref" s i)
	 (struct-field s i))))

(declaim (inline plain-vtable-p))
(defun plain-vtable-p (vt)
  "Whether VT, a vtable, is known (from its layout's cache) to have no
unboxed or hidden fields."
  (let ((cache (vtable-layout-cache vt)))
    (and cache (cddr cache) (eq (car cache) (svref (gstruct-slots vt) 0)))))
(defun check-unboxed (who s i v)
  "An unboxed field (u) holds a 64-bit word."
  (let ((layout (svref (gstruct-slots (struct-vtable-of s)) +vtable-index-layout+)))
    (when (and (symbolp layout) (not (typep v '(unsigned-byte 64))))
      ;; the symbol's own name, case inverted or not (qs:scheme-symbol-name
      ;; would make a string per call): u or U either way
      (let ((string (symbol-name layout)))
	(when (and (< (* 2 i) (length string)) (char-equal (char string (* 2 i)) #\u))
	  (guile-error (ssym "out-of-range") who "Value out of range: ~S" (list v) (list v)))))))

(defguile "struct-set!" (s i v)
  (if (and (grecord-p s) (typep i 'fixnum) (< -1 i (grecord-field-count s)))
      ;; a record's vtable is plain: no unboxed field to check
      (setf (grecord-ref s i) v)
  (if (and (gstruct-p s) (not (vtable-p s)) (typep i 'fixnum) (< -1 i (length (gstruct-slots s)))
	   (let ((vt (gstruct-vtable s))) (and (vtable-p vt) (plain-vtable-p vt))))
      ;; a record's field: no unboxed field to check, nor flags to keep
      (setf (svref (gstruct-slots s) i) v)
      (progn
	(unless (struct-p s) (wrong-type "struct-set!" 1 s))
	(check-index "struct-set!" s i)
	(check-unboxed "struct-set!" s i v)
	(setf (struct-field s i) v)
	(when (and (vtable-p s) (= i +vtable-index-flags+)) (setf (vtable-flags s) v))
	v))))
(setf (gethash "struct-ref/unboxed" *guile-primitives*) (gethash "struct-ref" *guile-primitives*)
      (gethash "struct-set!/unboxed" *guile-primitives*) (gethash "struct-set!" *guile-primitives*))
;; the initializers' list on the stack: INIT-SLOTS copies them, keeping
;; none of it (a record's constructor calls make-struct/simple or /no-tail)
(defun make-record-struct (vtable inits who)
  "make-struct of VTABLE and INITS, as WHO: a record's (a plain vtable's
fields, all given) made directly, another's by MAKE-STRUCT*."
  (or (and (vtable-p vtable) (plain-vtable-p vtable)
	   ;; not a GOOPS class's instance (512, vtable-flag-goops-class),
	   ;; whose fields change-class swaps
	   (not (logtest (vtable-flags vtable)
			 (logior +vtable-flag-vtable+ +vtable-flag-applicable+ 512)))
	   (let* ((n (vtable-nfields vtable))
		  (x (sb-kernel:%new-instance (load-time-value (sb-kernel:find-layout 'grecord) t)
					      (+ +grecord-fields-start+ n))))
	     (setf (sb-kernel:%instance-ref x sb-vm:instance-data-start) vtable)
	     ;; as many initializers as fields, or MAKE-STRUCT*'s
	     (let ((i 0))
	       (declare (fixnum i))
	       (loop for v in inits
		     do (when (= i n) (return-from make-record-struct (make-struct* vtable inits who)))
			(setf (grecord-ref x i) v)
			(incf i))
	       (and (= i n) x))))
      (make-struct* vtable inits who)))

(defguile "make-struct/no-tail" (vtable &rest inits)
  (declare (dynamic-extent inits))
  (make-record-struct vtable inits "make-struct/no-tail"))
(defguile "make-struct/simple" (vtable &rest inits)
  (declare (dynamic-extent inits))
  (make-record-struct vtable inits "make-struct/simple"))
(defguile "allocate-struct" (vtable n)
  (declare (ignore n))
  (make-struct* vtable '() "allocate-struct"))
(defguile "make-struct-layout" (fields) (layout-symbol (layout-string fields)))
(defguile "make-vtable" (fields &optional (printer qs:false))
  (make-struct* *standard-vtable* (list (layout-symbol (layout-string fields)) printer) "make-vtable"))
(defguile "struct-layout" (s) (svref (gstruct-slots (struct-vtable-of s)) 0))
(defguile "struct-vtable-name" (v) (svref (gstruct-slots v) +vtable-index-name+))
(defguile "set-struct-vtable-name!" (v name)
  (setf (svref (gstruct-slots v) +vtable-index-name+) name)
  (if (goops-ready-p)
      (class-for-vtable v)
      (setf (gethash v *vtables*) nil))
  *unspecified*)

(defun struct-printer (s)
  (let ((printer (svref (gstruct-slots (struct-vtable-of s)) +vtable-index-printer+)))
    (and (functionp printer) printer)))

(defvar *goops-write* nil
  "GOOPS's write generic, once (oop goops) is loaded: GOOPS instances,
classes among them, are printed with it.")

(defvar *goops-display* nil "Likewise display's, which they are displayed with.")

(defun print-struct (s stream &optional display)
  (let ((printer (struct-printer s)))
    (cond (printer (funcall printer s stream))
	  ((and *goops-write*
		(logtest (vtable-flags (struct-vtable-of s)) 512)) ; vtable-flag-goops-class
	   (funcall (if display *goops-display* *goops-write*) s stream))
	  ((vtable-p s)
	   (let ((name (svref (gstruct-slots s) +vtable-index-name+)))
	     (format stream "#<vtable:~A ~A>"
		     (if (symbolp name) (qs:scheme-symbol-name name) "")
		     (qs:scheme-symbol-name (svref (gstruct-slots s) 0)))))
	  (t (let ((name (svref (gstruct-slots (struct-vtable-of s)) +vtable-index-name+)))
	       (format stream "#<~A ~X>"
		       (if (and name (symbolp name) (not (eq name qs:false)))
			   (qs:scheme-symbol-name name) "struct")
		       (logand (sb-kernel:get-lisp-obj-address s) #xffffffffff)))))))

(defmethod print-object ((s gstruct) stream) (print-struct s stream))
(defmethod print-object ((s grecord) stream) (print-struct s stream))
(defmethod print-object ((s applicable-struct) stream) (print-struct s stream))

;;; Procedures with setters

(defguile "make-procedure-with-setter" (procedure setter)
  (make-struct* *procedure-with-setter-vtable* (list procedure setter)))
(defguile "procedure-with-setter?" (x)
  (bool (and (typep x 'applicable-struct)
	     (logtest (vtable-flags (astruct-vtable x)) +vtable-flag-setter+))))
(defguile "setter" (x)
  (if (and (typep x 'applicable-struct)
	   (logtest (vtable-flags (astruct-vtable x)) +vtable-flag-setter+))
      (svref (astruct-slots x) 1)
      (wrong-type "setter" 1 x)))

;;; ------------------------------------------------------------------
;;; Variables

(defvar +unbound+ (qs::make-photon "#<unbound>"))
(sb-ext:define-load-time-global **unbound** +unbound+
  "+UNBOUND+, read by the variable references compiled code inlines as a
global's one load, not a special variable's lookup.")

(defvar *procedure-epoch* 0
  "Counts the changes of top-level variables that held or now hold a
procedure and were asked about it (GVARIABLE-ASKED): what
GVARIABLE-SAFE-P (src/guile/compile.lisp) found of a variable stands while
this hasn't changed.")
(declaim (type fixnum *procedure-epoch*))

(defstruct (gvariable (:constructor make-gvariable (&optional (%value +unbound+))) (:copier nil))
  %value
  ;; (module name . name) if its module's file defines it once and for all
  ;; (units.lisp)
  (fixed nil)
  ;; true once something was found of the value, which other findings may
  ;; rest on
  (asked nil)
  ;; whether the value is a procedure that can't capture a continuation,
  ;; as found for SAFE-FOR in SAFE-EPOCH (GVARIABLE-SAFE-P)
  (safe-for +unbound+)
  (safe-epoch -1 :type fixnum)
  (safe nil)
  ;; true if it stands whatever other variables hold
  (safe-alone nil)
  ;; what a call that finds it safe calls: its F, if it's a guarded W
  ;; (QSX::*FRAMELESS-ENTRIES*), else the procedure
  (safe-f nil)
  (safe-nargs -1 :type fixnum)
  ;; the positions of DOWNWARD-FOR's parameters found downward in
  ;; DOWNWARD-EPOCH, a bit each (SITE-DOWNWARD-P)
  (downward-for +unbound+)
  (downward-epoch -1 :type fixnum)
  (downward 0 :type fixnum)
  ;; what a call passing safe procedures calls for PARAMETRIC-FOR, as
  ;; found in PARAMETRIC-EPOCH (SITE-PARAMETRIC-P): the procedure itself
  ;; if it's safe, else its parametric F, which needs safe procedures in
  ;; PARAMETRIC-MASK's positions and PARAMETRIC-NARGS arguments (-1: any;
  ;; a mask of -1, neither)
  (parametric-for +unbound+)
  (parametric-epoch -1 :type fixnum)
  (parametric-f nil)
  (parametric-mask -1 :type fixnum)
  (parametric-nargs -1 :type fixnum)
  ;; how often a change of it was counted in *PROCEDURE-EPOCH*
  (changes 0 :type fixnum))

(defconstant +restless-changes+ 64
  "A variable whose procedure has changed this often is restless.")

(declaim (inline gvariable-restless-p))
(defun gvariable-restless-p (v)
  "Whether V's procedure keeps changing (a hook, a handler): nothing is
found of it then, so what's found of others can't rest on it, and its
changes needn't make them be found again."
  (>= (gvariable-changes v) +restless-changes+))

(declaim (inline gvariable-value))
(defun gvariable-value (v) (gvariable-%value v))
(defun (setf gvariable-value) (x v)
  (when (let ((old (gvariable-%value v)))
	  (and (not (eq x old))
	       (or (functionp x) (functionp old))
	       ;; one just defined may be what a finding missed
	       (or (gvariable-asked v) (eq old +unbound+))))
    ;; (the change that makes it restless is counted, for what was found before)
    (unless (gvariable-restless-p v)
      (incf (gvariable-changes v))
      (setq *procedure-epoch* (logand (1+ *procedure-epoch*) most-positive-fixnum))))
  (setf (gvariable-%value v) x))

(defmethod print-object ((v gvariable) stream)
  (if (eq (gvariable-value v) +unbound+)
      (format stream "#<variable ~X unbound>" (logand (sb-kernel:get-lisp-obj-address v) #xffffffffff))
      (progn (format stream "#<variable ~X value: " (logand (sb-kernel:get-lisp-obj-address v) #xffffffffff))
	     (guile-write (gvariable-value v) stream)
	     (write-string ">" stream))))

(defguile "make-variable" (value) (make-gvariable value))
(defguile "make-undefined-variable" () (make-gvariable))
(defguile "variable?" (x) (bool (gvariable-p x)))
(defguile "variable-bound?" (v) (bool (not (eq (gvariable-value v) +unbound+))))
(defguile "variable-ref" (v)
  (let ((x (gvariable-value v)))
    (when (eq x +unbound+)
      (guile-error (ssym "unbound-variable") "variable-ref" "Unbound variable: ~S" (list v)))
    x))
(defguile "variable-set!" (v x) (setf (gvariable-value v) x) *unspecified*)
;; What Guile's lowerer leaves of a toplevel definition or reference: the
;; variable is known to be bound.
(defguile "%variable-ref" (v) (gvariable-value v))
(defguile "%variable-set!" (v x) (setf (gvariable-value v) x) *unspecified*)
(defguile "variable-unset!" (v) (setf (gvariable-value v) +unbound+) *unspecified*)

;;; ------------------------------------------------------------------
;;; Hash tables
;;;
;;; A Guile table can be used with hashq-, hashv- and hash- procedures
;;; alike; each table here takes the equivalence of the first of them
;;; used on it (eq? and eqv? are both EQL).  Values are kept in handles,
;;; (key . value) pairs, which hash-get-handle returns and the caller may
;;; change.

(sb-ext:define-hash-table-test qs:scheme-equal-p qs-r6rs::sxhash-scheme)

(defstruct (ghash (:constructor %make-ghash (weakness &optional (initial-size 31))) (:copier nil))
  (table nil)
  (kind nil)				; :eql or :equal once used
  (weakness nil)
  (initial-size 31)
  (buckets nil)			; hashx- entries made with other procedures: hash value -> alist
  (owner nil))			; the thread holding its lock (WITH-GHASH-LOCK)

;;; A table may be used by several threads at once (lparallel's), so each
;;; operation on it holds its lock: its owner, set by compare-and-swap,
;;; recursive (an equal? of the table's keys may use it again), which is
;;; cheaper than SBCL's synchronized tables' mutex and WITHOUT-INTERRUPTS
;;; around each GETHASH.  A weak table is SBCL's synchronized one still:
;;; the collector changes it too.

(defun ghash-acquire (h self)
  (loop for spins of-type fixnum from 0
	until (null (sb-ext:compare-and-swap (ghash-owner h) nil self))
	do (if (< spins 64) (sb-ext:spin-loop-hint) (sb-thread:thread-yield))))

(defmacro with-ghash-lock ((h) &body body)
  (let ((hv (gensym "H")) (self (gensym "SELF")))
    `(let ((,hv ,h))
       (if (or (ghash-weakness ,hv) (eq (ghash-owner ,hv) sb-thread:*current-thread*))
	   (progn ,@body)
	   (let ((,self sb-thread:*current-thread*))
	     (sb-sys:without-interrupts
	       (ghash-acquire ,hv ,self)
	       (unwind-protect (progn ,@body)
		 (sb-thread:barrier (:write))
		 (setf (ghash-owner ,hv) nil))))))))

(defparameter *hash-table-sizes*
  '(31 61 113 223 443 883 1759 3517 7027 14051 28099 56197 112363 224717 449419 898823
    1797641 3595271 7190537 14381041 28762081 57524111 115048217 230096423)
  "Guile's bucket counts: a table has the first that holds its entries.")

(defun ghash-bucket-count (h)
  (let ((n (max (ghash-initial-size h) (if (ghash-table h) (hash-table-count (ghash-table h)) 0))))
    (or (find-if (lambda (size) (>= size n)) *hash-table-sizes*) n)))

(defmethod print-object ((h ghash) stream)
  (format stream "#<hash-table ~(~X~) ~D/~D>" (logand (sb-kernel:get-lisp-obj-address h) #xffffffffff)
	  (if (ghash-table h) (hash-table-count (ghash-table h)) 0)
	  (ghash-bucket-count h)))

(defun make-ghash (&optional weakness (size 31))
  (unless (integerp size) (wrong-type "make-hash-table" 1 size))
  (unless (>= size 0)
    (guile-error (ssym "out-of-range") "make-hash-table" "Value out of range: ~S" (list size) (list size)))
  (%make-ghash weakness (max 1 size)))

(defun ghash-table-for (h kind)
  "H's table, made for KIND (:eql or :equal) if it hasn't one yet."
  (let ((table (ghash-table h)))
    (cond ((null table)
	   (setf (ghash-kind h) kind
		 (ghash-table h) (apply #'make-hash-table
					:test (if (eq kind :eql) 'eql 'qs:scheme-equal-p)
					:synchronized (and (ghash-weakness h) t)
					(and (ghash-weakness h) (list :weakness (ghash-weakness h))))))
	  ((and (eq kind :equal) (eq (ghash-kind h) :eql))
	   ;; used with hash- after hashq-: make it an equal? table
	   (let ((new (make-hash-table :test 'qs:scheme-equal-p :synchronized (and (ghash-weakness h) t))))
	     (maphash (lambda (k v) (setf (gethash k new) v)) table)
	     (setf (ghash-kind h) :equal (ghash-table h) new)))
	  (t table))))

(defun check-table (who h) (unless (ghash-p h) (wrong-type who 1 h)))

(defvar *handle-anchors* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "A value in a weak-value table -> the table's handles (key . value)
that hold it.  The tables map keys to handles, so a weak-value table's
handle lives exactly as long as its value, through this.")

(defun store-handle-value (h handle value)
  "Set HANDLE's value, in H, to VALUE."
  (if (member (ghash-weakness h) '(:value :key-and-value))
      (let ((old (cdr handle)))
	(setf (gethash old *handle-anchors*) (delete handle (gethash old *handle-anchors*) :test #'eq))
	(setf (cdr handle) value)
	(push handle (gethash value *handle-anchors*)))
      (setf (cdr handle) value))
  value)

(defun new-handle (h key value)
  (let ((handle (cons key nil)))
    (setf (cdr handle) value)
    (when (member (ghash-weakness h) '(:value :key-and-value))
      (push handle (gethash value *handle-anchors*)))
    handle))

(defmacro define-hash-procedures (prefix kind &aux (table-key (if (eq kind :eql) '(qs:nan-key key) 'key)))
  (flet ((name (s) (format nil "~A~A" prefix s)))
    `(progn
       (defguile ,(name "-ref") (h key &optional (default qs:false))
	 (check-table ,(name "-ref") h)
	 (let ((handle (with-ghash-lock (h) (gethash ,table-key (ghash-table-for h ,kind)))))
	   (if handle (cdr handle) default)))
       (defguile ,(name "-set!") (h key value)
	 (check-table ,(name "-set!") h)
	 (with-ghash-lock (h)
	   (let* ((table (ghash-table-for h ,kind)) (handle (gethash ,table-key table)))
	     (if handle
		 (store-handle-value h handle value)
		 (setf (gethash ,table-key table) (new-handle h key value)))))
	 value)
       (defguile ,(name "-remove!") (h key)
	 (check-table ,(name "-remove!") h)
	 (with-ghash-lock (h)
	   (let* ((table (ghash-table-for h ,kind)) (handle (gethash ,table-key table)))
	     (remhash ,table-key table)
	     (or handle qs:false))))
       (defguile ,(name "-get-handle") (h key)
	 (check-table ,(name "-get-handle") h)
	 (or (with-ghash-lock (h) (gethash ,table-key (ghash-table-for h ,kind))) qs:false))
       (defguile ,(name "-create-handle!") (h key init)
	 (check-table ,(name "-create-handle!") h)
	 (with-ghash-lock (h)
	   (let ((table (ghash-table-for h ,kind)))
	     (or (gethash ,table-key table) (setf (gethash ,table-key table) (new-handle h key init)))))))))

(define-hash-procedures "hashq" :eql)
(define-hash-procedures "hashv" :eql)
(define-hash-procedures "hash" :equal)

(defguile "make-hash-table" (&optional (n 31)) (make-ghash nil n))
(defguile "make-weak-key-hash-table" (&optional (n 31)) (make-ghash :key n))
(defguile "make-weak-value-hash-table" (&optional (n 31)) (make-ghash :value n))
(defguile "make-doubly-weak-hash-table" (&optional (n 31)) (make-ghash :key-and-value n))
(defguile "hash-table?" (x) (bool (ghash-p x)))
(defguile "weak-key-hash-table?" (x) (bool (and (ghash-p x) (eq (ghash-weakness x) :key))))
(defguile "weak-value-hash-table?" (x) (bool (and (ghash-p x) (eq (ghash-weakness x) :value))))
(defguile "doubly-weak-hash-table?" (x) (bool (and (ghash-p x) (eq (ghash-weakness x) :key-and-value))))

(defun ghash-handles (h)
  (with-ghash-lock (h) (ghash-handles-1 h)))

(defun ghash-handles-1 (h)
  (let ((table (ghash-table h)) (handles '()))
    (when table (maphash (lambda (k handle) (declare (ignore k)) (push handle handles)) table))
    (when (ghash-buckets h)
      (maphash (lambda (n alist) (declare (ignore n)) (setq handles (append alist handles)))
	       (ghash-buckets h)))
    handles))

(defguile "hash-clear!" (h)
  (with-ghash-lock (h)
    (when (ghash-table h) (clrhash (ghash-table h)))
    (when (ghash-buckets h) (clrhash (ghash-buckets h))))
  *unspecified*)
(defguile "hash-count" (pred h)
  (count-if (lambda (handle) (truthy (funcall pred (car handle) (cdr handle)))) (ghash-handles h)))
(defguile "hash-for-each" (proc h)
  (dolist (handle (ghash-handles h)) (funcall proc (car handle) (cdr handle)))
  *unspecified*)
(defguile "hash-for-each-handle" (proc h)
  (dolist (handle (ghash-handles h)) (funcall proc handle))
  *unspecified*)
(defguile "hash-map->list" (proc h)
  (mapcar (lambda (handle) (funcall proc (car handle) (cdr handle))) (ghash-handles h)))
(defguile "hash-fold" (proc init h)
  (let ((acc init))
    (dolist (handle (ghash-handles h) acc)
      (setq acc (funcall proc (car handle) (cdr handle) acc)))))

(defun check-hash-size (who size)
  (unless (and (integerp size) (plusp size))
    (guile-error (ssym "out-of-range") who "Value out of range: ~S" (list size) (list size))))
(defguile "hashq" (key size) (check-hash-size "hashq" size) (mod (sxhash key) size))
(defguile "hashv" (key size) (check-hash-size "hashv" size) (mod (sxhash (qs:nan-key key)) size))
(defun guile-hash (x)
  "An equal?-consistent hash, through structs' and syntax objects'
fields as Guile's hash goes; the first nodes only, so cycles end."
  (let ((budget 64))
    (labels ((walk (x)
	       (if (<= (decf budget) 0)
		   0
		   (typecase x
		     (cons (logand most-positive-fixnum (+ (* 31 (walk (car x))) (walk (cdr x)))))
		     (simple-vector (let ((h 17))
				      (loop for y across x while (plusp budget)
					    do (setq h (logand most-positive-fixnum (+ (* h 31) (walk y)))))
				      h))
		     (syntax-object (logand most-positive-fixnum
					    (+ (* 31 (walk (syntax-object-expression x)))
					       (walk (syntax-object-module x)))))
		     (gstruct (if (vtable-p x)
				  (sxhash x)
				  ;; its type, and its fields but the hidden ones
				  (let* ((vtable (struct-vtable-of x))
					 (hidden (vtable-hidden vtable))
					 (h (sxhash vtable)))
				    (loop for y across (gstruct-slots x) for i from 0
					  while (plusp budget)
					  unless (member i hidden)
					    do (setq h (logand most-positive-fixnum (+ (* h 31) (walk y)))))
				    h)))
		     (grecord (let* ((vtable (grecord-vtable x))
				     (h (sxhash vtable)))
				(loop for i below (grecord-field-count x)
				      while (plusp budget)
				      do (setq h (logand most-positive-fixnum
							 (+ (* h 31) (walk (grecord-ref x i))))))
				h))
		     (t (sxhash (qs:nan-key x)))))))
      (walk x))))
(defguile "hash" (key size) (check-hash-size "hash" size) (mod (guile-hash key) size))

;;; The alist procedures Guile writes in C, which skip an entry that
;;; isn't a pair ("sloppy"), as the -ref, -set! and -remove! ones do
(defun alist-entry (alist key test)
  "The first pair in ALIST whose car is KEY by TEST: other entries, and
an improper tail, are skipped, as Guile's sloppy procedures do."
  (loop for tail = alist then (cdr tail)
	while (consp tail)
	when (and (consp (car tail)) (funcall test (caar tail) key)) return (car tail)))

(macrolet ((alist-procedures (prefix test)
	     (let ((ref (format nil "~A-ref" prefix)) (set (format nil "~A-set!" prefix))
		   (remove (format nil "~A-remove!" prefix)))
	       `(progn
		  (defguile ,ref (alist key)
		    (let ((e (alist-entry alist key #',test)))
		      (if e (cdr e) qs:false)))
		  (defguile ,set (alist key value)
		    (let ((e (alist-entry alist key #',test)))
		      (if e (progn (setf (cdr e) value) alist) (acons key value alist))))
		  (defguile ,remove (alist key)
		    (let ((e (alist-entry alist key #',test)))
		      (if e (delete e alist :count 1 :test #'eq) alist)))))))
  (alist-procedures "assq" eq)
  (alist-procedures "assv" qs:scheme-eqv-p)
  (alist-procedures "assoc" qs:scheme-equal-p))

;;; hashx-: the caller's hash and assoc procedures, over an alist per
;;; bucket kept in an equal? table by hash value

(defun hashx-bucket (h hash key)
  (let ((n (funcall hash key 1009)))
    (values (or (ghash-buckets h)
		(setf (ghash-buckets h) (make-hash-table :test 'eql :synchronized t)))
	    n)))

(defun standard-hashx (hash assoc)
  "The prefix (\"hash\", \"hashq\" or \"hashv\") of the table procedures
HASH and ASSOC are, if they are the standard pair: their entries are then
the table's own, which hash-ref and the rest see too."
  (loop for (h a prefix) in '(("hash" "assoc" "hash") ("hashq" "assq" "hashq") ("hashv" "assv" "hashv"))
	when (and (eq hash (gethash h *guile-primitives*)) (eq assoc (root-value a)))
	  return prefix))

(defun check-handle (who handle)
  (unless (or (consp handle) (eq handle qs:false) (null handle))
    (wrong-type who 2 handle))
  handle)
(defmacro with-standard-hashx ((hash assoc operation) call &body body)
  `(let ((prefix (standard-hashx ,hash ,assoc)))
     (if prefix
	 (apply (gethash (concatenate 'string prefix ,operation) *guile-primitives*) ,call)
	 (progn ,@body))))

(defguile "hashx-ref" (hash assoc h key &optional (default qs:false))
  (with-standard-hashx (hash assoc "-ref") (list h key default)
    (multiple-value-bind (table n) (hashx-bucket h hash key)
      (let ((handle (check-handle "hashx-ref" (funcall assoc key (gethash n table '())))))
	(if (consp handle) (cdr handle) default)))))
(defguile "hashx-get-handle" (hash assoc h key)
  (with-standard-hashx (hash assoc "-get-handle") (list h key)
    (multiple-value-bind (table n) (hashx-bucket h hash key)
      (check-handle "hashx-get-handle" (funcall assoc key (gethash n table '()))))))
(defguile "hashx-set!" (hash assoc h key value)
  (with-standard-hashx (hash assoc "-set!") (list h key value)
    (multiple-value-bind (table n) (hashx-bucket h hash key)
      (let ((handle (check-handle "hashx-set!" (funcall assoc key (gethash n table '())))))
	(if (consp handle)
	    (setf (cdr handle) value)
	    (push (cons key value) (gethash n table '())))))
    value))
(defguile "hashx-create-handle!" (hash assoc h key init)
  (with-standard-hashx (hash assoc "-create-handle!") (list h key init)
    (multiple-value-bind (table n) (hashx-bucket h hash key)
      (let ((handle (check-handle "hashx-create-handle!" (funcall assoc key (gethash n table '())))))
	(if (consp handle)
	    handle
	    (car (push (cons key init) (gethash n table '()))))))))
(defguile "hashx-remove!" (hash assoc h key)
  (with-standard-hashx (hash assoc "-remove!") (list h key)
   (multiple-value-bind (table n) (hashx-bucket h hash key)
    (let ((handle (funcall assoc key (gethash n table '()))))
      (when (consp handle) (setf (gethash n table) (remove handle (gethash n table) :test #'eq)))
      (if (consp handle) handle qs:false)))))

;;; ------------------------------------------------------------------
;;; Fluids
;;;
;;; A fluid is a parameter state of the R7RS layer (src/r7rs/rts.lisp),
;;; so that it is per thread where parameters are, and with-fluid* is
;;; re-established when a continuation captured inside is re-entered.
;;; Its OUTER slot is the stack of values with-fluid* has shadowed,
;;; innermost first, which fluid-ref* reads.

(defstruct (fluid (:include qs-r7rs::parameter-state)
		  (:constructor %make-fluid (global converter))
		  (:copier nil))
  (outer '())
  (default qs:false)
  (special nil)				; a Lisp special variable that holds the value
  (thread-local nil))			; not part of dynamic states

(defmethod print-object ((f fluid) stream)
  (format stream "#<fluid ~(~X~)>" (logand (sb-kernel:get-lisp-obj-address f) #xffffffffff)))

(defvar *fluids* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Every fluid but the thread-local ones, for the snapshots that are
dynamic states.")

(defun make-fluid* (&optional (default qs:false) thread-local)
  (let ((f (%make-fluid default nil)))
    (setf (fluid-default f) default
	  (fluid-thread-local f) thread-local)
    ;; a thread-local fluid's value is a special variable's, per thread
    ;; and outside the parameter tables that dynamic states swap
    (if thread-local
	(let ((symbol (gensym "THREAD-LOCAL-FLUID"))
	      (outer (gensym "THREAD-LOCAL-FLUID-OUTER")))
	  (setf (symbol-value symbol) default
		(symbol-value outer) '()
		(fluid-special f) symbol
		(fluid-outer f) outer))	; the special that holds the outer values
	(setf (gethash f *fluids*) t))
    f))

(declaim (inline fluid-value))
(defun fluid-value (f)
  (if (fluid-special f) (symbol-value (fluid-special f)) (qs-r7rs::parameter-state-value f)))
(defun (setf fluid-value) (v f)
  (if (fluid-special f)
      (setf (symbol-value (fluid-special f)) v)
      (setf (qs-r7rs::parameter-state-value f) v)))

(defun fluid-outer-values (f)
  (if (fluid-thread-local f) (symbol-value (fluid-outer f)) (fluid-outer f)))

(defun call-with-fluid (fluid value thunk)
  ;; Leaving the extent keeps the binding's value in VALUE: re-entering
  ;; it (by a continuation) binds the fluid to that, as Guile's dynamic
  ;; states do.
  (let ((symbol (fluid-special fluid)))
    (if symbol
	(funcall qs-r7rs::*call-in-extent*
		 (lambda (inner)
		   (multiple-value-bind (symbols values)
		       (if (fluid-thread-local fluid)
			   (values (list symbol (fluid-outer fluid))
				   (list value (cons (symbol-value symbol) (fluid-outer-values fluid))))
			   (values (list symbol) (list value)))
		     (progv symbols values
		       (unwind-protect (funcall inner)
			 (setq value (symbol-value symbol))))))
		 thunk)
	(funcall qs-r7rs::*call-in-extent*
		 (lambda (inner)
		   (let ((old (fluid-value fluid)))
		     (push old (fluid-outer fluid))
		     (unwind-protect
			  (progn (setf (fluid-value fluid) value)
				 (funcall inner))
		       (setq value (fluid-value fluid))
		       (pop (fluid-outer fluid))
		       (setf (fluid-value fluid) old))))
		 thunk))))

(defun check-fluid (who f) (unless (fluid-p f) (wrong-type who 1 f)))

(defguile "make-fluid" (&optional (default qs:false)) (make-fluid* default))
(defguile "make-unbound-fluid" () (make-fluid* +unbound+))
(defguile "make-thread-local-fluid" (&optional (default qs:false)) (make-fluid* default t))
(defguile "fluid?" (x) (bool (fluid-p x)))
(defguile "fluid-thread-local?" (x) (check-fluid "fluid-thread-local?" x) (bool (fluid-thread-local x)))
(defguile "fluid-ref" (f)
  (check-fluid "fluid-ref" f)
  (let ((v (fluid-value f)))
    (when (eq v +unbound+)
      (guile-error (ssym "unbound-variable") "fluid-ref" "Unbound fluid: ~S" (list f)))
    v))
(defguile "fluid-ref*" (f depth)
  (check-fluid "fluid-ref*" f)
  (unless (and (integerp depth) (>= depth 0))
    (guile-error (ssym "out-of-range") "fluid-ref*" "Value out of range: ~S" (list depth) (list depth)))
  (if (zerop depth)
      (fluid-value f)
      (let ((tail (nthcdr (1- depth) (fluid-outer-values f))))
	(if tail (car tail) (fluid-default f)))))
(defguile "fluid-set!" (f v) (check-fluid "fluid-set!" f) (setf (fluid-value f) v) *unspecified*)
(defguile "fluid-unset!" (f) (setf (fluid-value f) +unbound+) *unspecified*)
(defguile "fluid-bound?" (f) (bool (not (eq (fluid-value f) +unbound+))))
(defguile "with-fluid*" (f v thunk) (check-fluid "with-fluid*" f) (call-with-fluid f v thunk))
(defguile "with-fluids*" (fluids values thunk)
  (if (null fluids)
      (funcall thunk)
      (call-with-fluid (car fluids) (car values)
		       (lambda () (funcall (gethash "with-fluids*" *guile-primitives*)
					   (cdr fluids) (cdr values) thunk)))))

;;; Dynamic states: a table of every fluid's (and parameter's) value,
;;; which with-dynamic-state makes the thread's parameter table
;;; (src/r7rs/rts.lisp) for its extent.  Setting a fluid there sets it in
;;; the state, and re-entering the extent by a continuation sees that.

(defstruct (dynamic-state (:constructor make-dynamic-state (values)) (:copier nil))
  values)

(defun current-dynamic-state* ()
  (let ((table (qs-r7rs::thread-parameters-snapshot)))
    (maphash (lambda (f _) (declare (ignore _))
	       (unless (fluid-special f)
		 (setf (gethash f table) (fluid-value f))))
	     *fluids*)
    (make-dynamic-state table)))

(defguile "current-dynamic-state" () (current-dynamic-state*))
(defguile "dynamic-state?" (x) (bool (dynamic-state-p x)))
(defguile "set-current-dynamic-state" (s)
  (unless (dynamic-state-p s) (wrong-type "set-current-dynamic-state" 1 s))
  (prog1 (current-dynamic-state*)
    (setq qs-r7rs::*thread-parameters* (dynamic-state-values s))))
(defguile "with-dynamic-state" (state thunk)
  (unless (dynamic-state-p state) (wrong-type "with-dynamic-state" 1 state))
  (funcall qs-r7rs::*call-in-extent*
	   (lambda (inner)
	     (let ((qs-r7rs::*thread-parameters* (dynamic-state-values state)))
	       (funcall inner)))
	   thunk))

;;; ------------------------------------------------------------------
;;; Syntax objects and macros

(defstruct (syntax-object (:constructor make-syntax-object (expression wrap module sourcev))
			  (:copier nil))
  expression wrap module sourcev)

(defmethod print-object ((s syntax-object) stream)
  (write-string "#<syntax " stream)
  (guile-write (syntax-object-expression s) stream)
  (write-string ">" stream))

(defguile "make-syntax" (exp wrap module &optional (sourcev qs:false))
  (make-syntax-object exp wrap module sourcev))
(defguile "syntax?" (x) (bool (syntax-object-p x)))
(defguile "syntax-expression" (s) (syntax-object-expression s))
(defguile "syntax-wrap" (s) (syntax-object-wrap s))
(defguile "syntax-module" (s) (syntax-object-module s))
(defguile "syntax-sourcev" (s) (syntax-object-sourcev s))

(defstruct (gmacro (:constructor make-gmacro (name type binding)) (:copier nil))
  name type binding)

(defmethod print-object ((m gmacro) stream)
  (format stream "#<syntax-transformer ~A>" (if (symbolp (gmacro-name m)) (qs:scheme-symbol-name (gmacro-name m)) "")))

(defguile "make-syntax-transformer" (name type binding) (make-gmacro name type binding))
(defguile "macro?" (x) (bool (gmacro-p x)))
(defguile "macro-type" (m) (if (gmacro-p m) (gmacro-type m) qs:false))
(defguile "macro-name" (m) (if (gmacro-p m) (gmacro-name m) qs:false))
(defguile "macro-binding" (m) (if (gmacro-p m) (gmacro-binding m) qs:false))
(defguile "macro-transformer" (m)
  (if (and (gmacro-p m) (functionp (gmacro-binding m))) (gmacro-binding m) qs:false))

;;; ------------------------------------------------------------------
;;; Procedure properties, source properties, object properties

(defvar *procedure-properties* (trivial-garbage:make-weak-hash-table :weakness :key :test 'eq))

(defvar *code-properties* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "A procedure's code -> the properties that every closure of it has,
from the lambda (its arguments, its documentation): a procedure made
inside another is given them once, not each time it's made.")

(defun properties-of (p)
  "P's properties: its own, or those of its code."
  (multiple-value-bind (own found) (gethash p *procedure-properties*)
    (cond (found own)
	  ((functionp p) (values (gethash (procedure-code p) *code-properties* '())))
	  (t '()))))

(defguile "procedure-properties" (p) (properties-of p))
(defguile "set-procedure-properties!" (p alist) (setf (gethash p *procedure-properties*) alist) *unspecified*)
(defguile "procedure-property" (p key)
  (let ((entry (assoc key (properties-of p))))
    (cond (entry (cdr entry))
	  ;; a procedure's arguments, from its Lisp lambda list if it has
	  ;; no arglist of its own: (required optional keywords
	  ;; allow-other-keys? rest)
	  ((and (eq key (ssym "arglist")) (functionp p) (not (typep p 'standard-object)))
	   (let ((arity (function-arity p)))
	     (if arity
		 (list (first arity) (second arity) '() qs:false (if (third arity) (ssym "rest") qs:false))
		 qs:false)))
	  (t qs:false))))
(defguile "set-procedure-property!" (p key value)
  (let ((entry (assoc key (properties-of p))))
    (if entry
	;; the code's are every closure's, and constants
	(setf (gethash p *procedure-properties*)
	      (substitute (cons key value) entry (properties-of p) :test #'eq))
	(setf (gethash p *procedure-properties*) (acons key value (properties-of p)))))
  *unspecified*)
;;; A procedure's code -> its Scheme name, for the frames of a backtrace
;;; (stacks.lisp): a frame on Lisp's stack knows its code, not its closure.

(defvar *code-names* (make-hash-table :test 'eq :weakness :key :synchronized t))

(defun procedure-code (f)
  "The code F runs: F itself, or the function a closure F closes."
  (if (sb-kernel:closurep f) (sb-kernel:%closure-fun f) f))

(defun register-code-name (f name)
  (let ((code (procedure-code f)))
    (unless (gethash code *code-names*)
      (setf (gethash code *code-names*) name))))

(defvar *root-procedure-names* nil
  "A procedure bound in the root module -> its name there: the name of
a primitive, which (ice-9 documentation) finds its docstring by.")

(defun root-procedure-name (p)
  "P's name in the root module.  A Lisp function bound to several names
(car and first) takes the one it was defined as a primitive under, or
else the one that is its Lisp name, if one is."
  (unless *root-procedure-names*
    (let ((table (make-hash-table :test 'eq :weakness :key))
	  ;; a primitive's own name, where boot-9 binds it under others too
	  ;; (gensym is module-gensym)
	  (primitive-names (make-hash-table :test 'eq)))
      (maphash (lambda (name f) (when (functionp f) (setf (gethash f primitive-names) name)))
	       *guile-primitives*)
      (dolist (handle (ghash-handles *obarray*))
	(let ((v (cdr handle)))
	  (when (and (gvariable-p v) (functionp (gvariable-value v)))
	    (let* ((f (gvariable-value v))
		   (old (gethash f table))
		   (name (qs:scheme-symbol-name (car handle)))
		   (lisp-name (ignore-errors (string-downcase (string (sb-kernel:%fun-name f))))))
	      (when (or (null old)
			(equal (gethash f primitive-names) name)
			(and (not (equal (gethash f primitive-names) (qs:scheme-symbol-name old)))
			     lisp-name (string= lisp-name name)))
		(setf (gethash f table) (car handle)))))))
      (setq *root-procedure-names* table)))
  (gethash p *root-procedure-names*))

(defguile "procedure-name" (p)
  (let ((entry (assoc (ssym "name") (properties-of p))))
    (cond (entry (cdr entry))
	  ((root-procedure-name p))
	  (t qs:false))))
(defguile "procedure-documentation" (p)
  (let ((entry (assoc (ssym "documentation") (properties-of p))))
    (if entry (cdr entry) qs:false)))
(defguile "procedure-source" (p) (declare (ignore p)) qs:false)

;;; Source properties: a weak table, and before it a journal.  READ (read.lisp)
;;; records where each pair, vector, string and flonum of its data was, as
;;; Guile's does, and programs hardly ever ask: an entry in a weak table and
;;; an alist for each was most of the time reading data took.  The journal is
;;; two vectors, the objects (weakly) and their places, which goes into the
;;; table when source properties are first asked for or set.
(defvar *source-properties* (trivial-garbage:make-weak-hash-table :weakness :key :test 'eq))

(defconstant +journal-size+ 4096 "The journal's entries, at first.")

(defun make-journal-objects (n)
  #+sbcl (sb-ext:make-weak-vector n)
  #-sbcl (make-array n :initial-element nil))

(defstruct (journal (:constructor make-journal ()))
  (objects (make-journal-objects +journal-size+) :type simple-vector)
  ;; line, column and the file's place in FILES (JOURNAL-PLACE)
  (places (make-array +journal-size+ :element-type '(unsigned-byte 62))
   :type (simple-array (unsigned-byte 62) (*)))
  (count 0 :type fixnum)
  (files '() :type list)
  (file-count 0 :type fixnum))

(#+sbcl sb-ext:define-load-time-global #-sbcl defvar **journal** (make-journal))
(declaim (type journal **journal**))
#+sbcl (defvar *journal-lock* (sb-thread:make-mutex :name "source properties"))

(defmacro with-journal-lock (() &body body)
  #+sbcl `(sb-thread:with-recursive-lock (*journal-lock*) ,@body)
  #-sbcl `(progn ,@body))

(defconstant +journal-columns+ (ash 1 20))
(defconstant +journal-lines+ (ash 1 30))
(defconstant +journal-files+ (ash 1 12))

(declaim (inline journal-place))
(defun journal-place (file line column)
  (declare (type (integer 0 #.(1- (ash 1 12))) file) (type (integer 0 #.(1- (ash 1 30))) line)
	   (type (integer 0 #.(1- (ash 1 20))) column))
  (logior (ash file 50) (ash line 20) column))

(defun flush-journal ()
  "Put the journal's entries in the table."
  (let ((j **journal**))
    (when (plusp (journal-count j))
      (with-journal-lock ()
	(let ((objects (journal-objects j)) (places (journal-places j))
	      (files (coerce (reverse (journal-files j)) 'simple-vector))
	      (filename (ssym "filename")) (line (ssym "line")) (column (ssym "column")))
	  (dotimes (i (journal-count j))
	    (let ((x (svref objects i)) (place (aref places i)))
	      (when x				; NIL: gone
		(setf (gethash x *source-properties*)
		      (list (cons filename (svref files (ldb (byte 12 50) place)))
			    (cons line (ldb (byte 30 20) place))
			    (cons column (ldb (byte 20 0) place)))))))
	  (fill objects nil :end (journal-count j))
	  (setf (journal-count j) 0 (journal-files j) '() (journal-file-count j) 0))))))

(defun make-room-in-journal (j)
  "J's vectors are full: leave out the objects that are gone, and if more
than half are still there make the vectors twice as long."
  (let ((objects (journal-objects j)) (places (journal-places j)) (n 0))
    (declare (fixnum n))
    (dotimes (i (journal-count j))
      (let ((x (svref objects i)))
	(when x
	  (setf (svref objects n) x (aref places n) (aref places i))
	  (incf n))))
    (fill objects nil :start n)
    (setf (journal-count j) n)
    (when (> (* 2 n) (length objects))
      (let ((new (make-journal-objects (* 2 (length objects))))
	    (new-places (make-array (* 2 (length objects)) :element-type '(unsigned-byte 62))))
	(setf (journal-objects j) (replace new objects)
	      (journal-places j) (replace new-places places))))))

(defun journal-file (filename)
  "FILENAME's number in the journal."
  (let ((j **journal**))
    (let ((at (position filename (journal-files j) :test #'eq)))
      (cond (at (- (journal-file-count j) 1 at))
	    (t (when (= (journal-file-count j) +journal-files+) (flush-journal))
	       (push filename (journal-files j))
	       (1- (incf (journal-file-count j))))))))

(declaim (inline source-properties-of (setf source-properties-of)))
(defun source-properties-of (x)
  "X's source properties, an alist, and whether it has any."
  (flush-journal)
  (gethash x *source-properties* '()))
(defun (setf source-properties-of) (alist x)
  (flush-journal)
  (setf (gethash x *source-properties*) alist))

;;; As libguile's: an immediate (a fixnum, character, boolean, () or the
;;; unspecified value) has no source properties and can't be given any.
(defun guile-immediate-p (x)
  (or (null x) (characterp x) (eq x qs:false) (eq x qs:true) (eq x *unspecified*)
      (and (integerp x) (<= (- (ash 1 61)) x (1- (ash 1 61))))))
(defguile "source-properties" (x)
  (if (guile-immediate-p x) '() (values (source-properties-of x))))
(defguile "set-source-properties!" (x alist)
  (when (guile-immediate-p x) (wrong-type "set-source-properties!" 1 x))
  (setf (source-properties-of x) alist)
  *unspecified*)
(defguile "source-property" (x key)
  (let ((entry (and (not (guile-immediate-p x)) (assoc key (source-properties-of x)))))
    (if entry (cdr entry) qs:false)))
(defguile "set-source-property!" (x key value)
  (when (guile-immediate-p x) (wrong-type "set-source-property!" 1 x))
  (let* ((props (source-properties-of x))
	 (name (and (symbolp key) key (not (keywordp key)) (qs:scheme-symbol-name key))))
    (setf (source-properties-of x)
	  (if (member name '("line" "column" "filename") :test #'equal)
	      ;; as libguile's: line, column (0 if not given) and the
	      ;; filename (if not #f) together, before the others
	      (flet ((old (field default)
		       (let ((entry (find field props :key (lambda (e) (and (consp e) (symbolp (car e)) (car e)))
						      :test (lambda (f k) (and k (not (keywordp k)) (string= f (qs:scheme-symbol-name k)))))))
			 (if entry (cdr entry) default))))
		(let ((line (if (string= name "line") value (old "line" 0)))
		      (column (if (string= name "column") value (old "column" 0)))
		      (filename (if (string= name "filename") value (old "filename" qs:false))))
		  (append (list (cons (ssym "line") line) (cons (ssym "column") column))
			  (unless (eq filename qs:false) (list (cons (ssym "filename") filename)))
			  (remove-if (lambda (e)
				       (and (consp e) (symbolp (car e)) (car e) (not (keywordp (car e)))
					    (member (qs:scheme-symbol-name (car e)) '("line" "column" "filename")
						    :test #'string=)))
				     props))))
	      (cons (cons key value) props))))
  *unspecified*)
(defun source-propertiable-p (x)
  "Guile's: a heap object that isn't a symbol or keyword (a fixnum,
character, boolean, (), the unspecified value or the end-of-file object
is an immediate)."
  (and (not (guile-immediate-p x))
       (not (eq x qs:eof-object))
       (or (consp x) (vectorp x) (structure-object-p* x) (numberp x))))

(defun structure-object-p* (x) (typep x 'structure-object))

(defguile "supports-source-properties?" (x) (bool (source-propertiable-p x)))
(defguile "cons-source" (xorig x y) (declare (ignore xorig)) (cons x y))

(defvar *object-properties* (trivial-garbage:make-weak-hash-table :weakness :key :test 'eq))
(defguile "object-properties" (x) (values (gethash x *object-properties* '())))
(defguile "set-object-properties!" (x alist) (setf (gethash x *object-properties*) alist) *unspecified*)
(defguile "object-property" (x key)
  (let ((entry (assoc key (gethash x *object-properties* '()))))
    (if entry (cdr entry) qs:false)))
(defguile "set-object-property!" (x key value)
  (let ((entry (assoc key (gethash x *object-properties* '()))))
    (if entry (setf (cdr entry) value) (push (cons key value) (gethash x *object-properties*))))
  *unspecified*)

;;; ------------------------------------------------------------------
;;; Hooks

(defvar *after-gc-hook* nil "Guile's after-gc-hook, once there is one.")

(defstruct (hook (:constructor make-hook* (arity)) (:copier nil))
  arity (procedures '()))

(defmethod print-object ((h hook) stream) (write-string "#<hook>" stream))

(defguile "make-hook" (&optional (arity 0)) (make-hook* arity))
(defguile "hook?" (x) (bool (hook-p x)))
(defguile "hook-empty?" (h) (bool (null (hook-procedures h))))
(defun hook-accepts-p (proc n)
  "Whether PROC can be called with N arguments."
  (destructuring-bind (required optional rest) (funcall (root-value "procedure-minimum-arity") proc)
    (and (<= required n) (or (truthy rest) (<= n (+ required optional))))))

(defguile "add-hook!" (h proc &optional (append qs:false))
  (unless (hook-p h) (wrong-type "add-hook!" 1 h))
  (unless (and (functionp proc) (hook-accepts-p proc (hook-arity h))) (wrong-type "add-hook!" 2 proc))
  (setf (hook-procedures h)
	(if (truthy append)
	    (append (remove proc (hook-procedures h)) (list proc))
	    (cons proc (remove proc (hook-procedures h)))))
  *unspecified*)
(defguile "remove-hook!" (h proc) (setf (hook-procedures h) (remove proc (hook-procedures h))) *unspecified*)
(defguile "reset-hook!" (h) (setf (hook-procedures h) '()) *unspecified*)
(defguile "hook->list" (h) (copy-list (hook-procedures h)))
(defguile "run-hook" (h &rest args)
  (unless (hook-p h) (wrong-type "run-hook" 1 h))
  (unless (= (length args) (hook-arity h))
    (guile-error (ssym "misc-error") "run-hook" "Hook ~S requires ~A arguments" (list h (hook-arity h))))
  (dolist (p (hook-procedures h)) (apply p args))
  *unspecified*)

;;; ------------------------------------------------------------------
;;; Keywords: Lisp keywords, as #:kw reads

(defguile "keyword?" (x) (bool (and (keywordp x) x)))
(defguile "symbol->keyword" (s) (intern (symbol-name s) "KEYWORD"))
(defguile "keyword->symbol" (k) (intern (symbol-name k) qs:scheme-package))

;;; ------------------------------------------------------------------
;;; Prompts: Quasischeme's (src/continuations.lisp)

(defguile "make-prompt-tag" (&optional (stem "prompt")) (list stem))
(defguile "call-with-prompt" (tag thunk handler) (qsx::call-with-prompt tag thunk handler))
(defguile "abort-to-prompt*" (tag args) (apply #'qsx::abort-to-prompt tag args))
(defguile "abort-to-prompt" (tag &rest args) (apply #'qsx::abort-to-prompt tag args))

;;; ------------------------------------------------------------------
;;; Errors
;;;
;;; scm-error calls boot-9's throw once boot-9 has defined it.  Before
;;; that, and for Lisp's own errors outside Guile code, a Lisp condition
;;; carries the throw's key and arguments.

(define-condition guile-throw (error)
  ((key :initarg :key :reader guile-throw-key)
   (args :initarg :args :reader guile-throw-args))
  (:report (lambda (c stream)
	     (format stream "Guile throw to ~A: " (guile-throw-key c))
	     (guile-write (guile-throw-args c) stream))))

(defvar *throw* nil
  "boot-9's throw, once it is defined (src/guile/boot.lisp).")

(defvar *throw-depth* 0)
(defvar *trace-throws* nil
  "Print each throw to *trace-output*; :backtrace, with a Lisp backtrace.
QUASISCHEME_GUILE_TRACE_THROWS sets it when a program starts (boot.lisp,
ADD-ENVIRONMENT-LOAD-PATH): \"backtrace\" for :backtrace, else T.")
(defvar *trace-throw-keys* '()
  "The keys *TRACE-THROWS* traces; all of them if ().")

(defun call-throw (key args)
  "boot-9's throw, or a Lisp error before there is one, or when throwing
fails over and over (boot-9 half loaded)."
  (when (and *trace-throws* (or (null *trace-throw-keys*) (member key *trace-throw-keys*)))
    (format *trace-output* "~&;; throw ~A ~A~%" key (with-output-to-string (s) (guile-write args s)))
    (when (eq *trace-throws* :backtrace)
      (sb-debug:print-backtrace :count 60 :stream *trace-output*)))
  (if (and *throw* (< *throw-depth* 3))
      (let ((*throw-depth* (1+ *throw-depth*)))
	(apply *throw* key args))
      (error 'guile-throw :key key :args args)))

(defguile "scm-error" (key subr message args rest)
  (call-throw key (list subr message args rest)))

(defguile "throw" (key &rest args) (call-throw key args))

;;; ------------------------------------------------------------------
;;; Odds and ends

(defvar *guile-gensym-counter* 0)
(defguile "gensym" (&optional (prefix " g"))
  (unless (stringp prefix) (wrong-type "gensym" 1 prefix))
  (let ((prefix prefix))
    (ssym (format nil "~A~D" prefix (incf *guile-gensym-counter*)))))

(defguile "noop" (&rest args) (if args (first args) qs:false))
;; not a complex number's magnitude, which the host's is
(defguile "abs" (x) (if (realp x) (abs x) (wrong-type "abs" 1 x)))
(defguile "1+" (x) (qs:scheme+ x 1))
(defguile "1-" (x) (qs:scheme- x 1))
(defguile "-" (x &rest more)
  ;; exact 0 minus a flonum zero is it negated, as Guile's: (- 0 0.0) is
  ;; -0.0, which peval folds (- 0.0) into
  (cond ((null more) (qs:scheme- x))
	((and (null (cdr more)) (eql x 0) (floatp (car more)) (zerop (car more))) (- (car more)))
	(t (apply #'qs:scheme- x more))))
(defguile "self-evaluating?" (x)
  (bool (not (or (consp x) (null x) (and (symbolp x) (qs:scheme-symbol-p x) (not (keywordp x)))))))
(defguile "nil?" (x) (bool (or (null x) (eq x qs:false) (eq x *elisp-nil*))))
(defguile "acons" (k v alist) (acons k v alist))
(defguile "cons*" (x &rest more) (apply #'list* x more))
(defguile "logbit?" (i n) (bool (logbitp i n)))
(defguile "logtest" (a b) (bool (logtest a b)))
(defguile "logcount" (n) (logcount n))
(defguile "integer-length" (n) (integer-length n))
(defguile "ash" (n count)
  ;; a shift too large to represent is Guile's numerical-overflow
  (cond ((zerop n) 0)
	((< count (- (ash 1 32))) (if (minusp n) -1 0))
	((> count (ash 1 32))
	 (guile-error (ssym "numerical-overflow") "ash" "Numerical overflow" '()))
	(t (ash n count))))
(defguile "round-ash" (n count)
  (cond ((zerop n) 0)
	((< count (- (ash 1 32))) 0)
	((> count (ash 1 32))
	 (guile-error (ssym "numerical-overflow") "round-ash" "Numerical overflow" '()))
	((>= count 0) (ash n count))
	(t (round n (ash 1 (- count))))))
(defguile "logand" (&rest ns) (apply #'logand ns))
(defguile "logior" (&rest ns) (apply #'logior ns))
(defguile "logxor" (&rest ns) (apply #'logxor ns))
(defguile "lognot" (n) (lognot n))
(defguile "bit-extract" (n start end) (ldb (byte (- end start) start) n))
(defconstant +guile-fixnum-max+ (1- (ash 1 61)) "Guile's most-positive-fixnum, 62 bits.")

(defparameter *immediate-bits*
  `((,qs:false . #x4) (,*elisp-nil* . #x104) (,qs:true . #x404) (nil . #x304)
    (,qs:unspecific . #x804) (,+unbound+ . #x904) (,qs:eof-object . #xa04))
  "Guile's bits for the immediates other than fixnums and characters.")

(defguile "object-address" (x)
  ;; Guile's bits for an immediate (a fixnum is n<<2 | 2, which (rnrs
  ;; arithmetic fixnums) tests); for an object in the heap, a number
  ;; standing for it, the same as long as it lives (SBCL's collector
  ;; moves objects), as an address is: 8-aligned, its tag bits 0
  (cond ((and (integerp x) (<= (- -1 +guile-fixnum-max+) x +guile-fixnum-max+))
	 (ldb (byte 64 0) (logior (ash x 2) 2)))
	((characterp x) (logior (ash (char-code x) 8) #x0c))
	((cdr (assoc x *immediate-bits* :test #'eq)))
	(t (object-address x))))
(defguile "inf" () sb-ext:double-float-positive-infinity)
(defguile "nan" () (- sb-ext:double-float-positive-infinity sb-ext:double-float-positive-infinity))
(defun function-arity (f)
  "F's arity: required and optional counts, and whether it takes more;
NIL if that isn't known.  From its arglist property (a lambda* or the
like, compile.lisp), or else its Lisp lambda list."
  (let ((arglist (and (functionp f) (cdr (assoc (ssym "arglist") (properties-of f))))))
    (when (and (consp arglist) (integerp (first arglist)))
      (destructuring-bind (req opt keywords aok rest) arglist
	(return-from function-arity
	  (list req opt (or (truthy rest) (consp keywords) (truthy aok)))))))
  (let ((lambda-list (if (functionp f) (sb-kernel:%fun-lambda-list f) :unknown)))
    (when (listp lambda-list)
      (let ((required 0) (optional 0) (rest nil) (state :required))
	(dolist (x lambda-list)
	  (case x
	    (&optional (setq state :optional))
	    ((&rest &body &key) (setq rest t state :done))
	    (&aux (setq state :done))
	    (t (case state
		 (:required (incf required))
		 (:optional (incf optional))))))
	(list required optional rest)))))

(defguile "thunk?" (x)
  (bool (and (functionp x)
	     (let ((arity (function-arity x)))
	       (or (null arity) (zerop (first arity)))))))
(defguile "primitive-exit" (&optional (code 0))
  (finish-output *standard-output*)
  (sb-ext:exit :code (cond ((eq code qs:false) 1) ((eq code qs:true) 0) (t code)) :abort t))
(setf (gethash "primitive-_exit" *guile-primitives*) (gethash "primitive-exit" *guile-primitives*))
(defguile "include-deprecated-features" () qs:false)
(defguile "issue-deprecation-warning" (&rest messages) (declare (ignore messages)) *unspecified*)
(defguile "%warn-auto-compilation-enabled" () *unspecified*)
(defguile "gc" ()
  (sb-ext:gc :full t)
  (qs-r6rs::note-full-collection)
  ;; the hook has run when gc returns, as in Guile
  (funcall 'run-after-gc-hook-1)
  *unspecified*)
(defguile "gc-stats" ()
  (list (cons (ssym "gc-time-taken") (* sb-ext:*gc-run-time* (floor 1000000 internal-time-units-per-second)))
	(cons (ssym "heap-size") (sb-ext:dynamic-space-size))
	(cons (ssym "heap-free-size") (- (sb-ext:dynamic-space-size) (sb-kernel:dynamic-usage)))
	(cons (ssym "heap-total-allocated") (sb-ext:get-bytes-consed))
	(cons (ssym "heap-allocated-since-gc") (sb-kernel:dynamic-usage))
	(cons (ssym "protected-objects") 0)
	(cons (ssym "gc-times") 0)))
(defguile "major-version" () "3")
(defguile "minor-version" () "0")
(defguile "micro-version" () "11")
(defguile "effective-version" () "3.0")
(defguile "version" () "3.0.11")
;;; Option sets, as libguile's scm_options: (name boolean-p value doc).
;;; Called with no argument, the interface returns the options set (a
;;; boolean by its name alone, others as name and value); with a list, it
;;; sets them (booleans by being named); with #t, it describes them.

(defun make-options (specs)
  (mapcar (lambda (spec) (destructuring-bind (name boolean value doc) spec
			   (list (ssym name) boolean value doc)))
	  specs))

(defvar *print-options*
  (make-options
   '(("highlight-prefix" nil "{" "The string to print before highlighted values.")
     ("highlight-suffix" nil "}" "The string to print after highlighted values.")
     ("quote-keywordish-symbols" nil :reader "How to print symbols that have a colon as their first or last character.")
     ("escape-newlines" t t "Render newlines as \\n when printing using `write'.")
     ("r7rs-symbols" t nil "Escape symbols using R7RS |...| symbol notation.")
     ("bytestrings" t nil "Render bytevectors as bytestrings (SRFI 207)."))))

(defvar *read-options*
  (make-options
   '(("copy-source" t nil "Copy source code expressions.")
     ("positions" t t "Record positions of source code expressions.")
     ("case-insensitive" t nil "Convert symbols to lower case.")
     ("keywords" nil nil "Style of keyword recognition: #f, 'prefix or 'postfix.")
     ("r6rs-hex-escapes" t nil "Use R6RS variable-length character and string hex escapes.")
     ("square-brackets" t t "Treat `[' and `]' as parentheses, for R6RS compatibility.")
     ("hungry-eol-escapes" t nil "In strings, consume leading whitespace after an escaped end-of-line.")
     ("curly-infix" t nil "Support SRFI-105 curly infix expressions.")
     ("r7rs-symbols" t nil "Support R7RS |...| symbol notation.")
     ("bytestrings" t nil "Read bytestrings (SRFI 207)."))))

(defvar *debug-options*
  (make-options
   '(("backwards" t nil "Display backtrace in anti-chronological order.")
     ("width" nil 79 "Maximal width of backtrace.")
     ("depth" nil 20 "Maximal length of printed backtrace.")
     ("backtrace" t t "Show backtrace on error.")
     ("stack" nil 837222 "Stack size limit (measured in words; 0 = no check).")
     ("show-file-name" nil t "Show file names and line numbers in backtraces when not `#f'.  A value of `base' displays only base names, while `#t' displays full names.")
     ("warn-deprecated" t nil "Warn when deprecated features are used."))))

(defguile "debug-options-interface" (&optional (arg nil argp))
  (if argp (options-interface *debug-options* arg) (options-interface *debug-options*)))

(defun option-scheme-value (v)
  (cond ((eq v :reader) (ssym "reader")) ((eq v t) qs:true) ((null v) qs:false) (t v)))

(defun option-value (options name)
  "NAME's value in OPTIONS, Lisp-style: booleans as T or NIL."
  (let ((o (find name options :key (lambda (o) (qs:scheme-symbol-name (first o))) :test #'string=)))
    (third o)))

(defun options-interface (options &optional (arg nil argp))
  (cond ((not argp)
	 (loop for (name boolean value) in options
	       if boolean when value collect name end
	       else append (list name (option-scheme-value value))))
	((eq arg qs:true)
	 (loop for (name boolean value doc) in options
	       collect (list name (if boolean (bool value) (option-scheme-value value)) doc)))
	(t (let ((old (options-interface options)))
	     (dolist (o options)
	       (when (second o) (setf (third o) nil)))
	     (loop for tail on arg
		   do (let ((o (find (car tail) options :key #'first)))
			(cond ((null o))
			      ((second o) (setf (third o) t))
			      (t (setq tail (cdr tail))
				 (setf (third o)
				       (let ((v (car tail)))
					 (cond ((eq v qs:false) nil)
					       ((eq v qs:true) t)
					       ((and (symbolp v) (string= (qs:scheme-symbol-name v) "reader")) :reader)
					       (t v))))))))
	     old))))

(defguile "read-options-interface" (&optional (arg nil argp))
  (if argp (options-interface *read-options* arg) (options-interface *read-options*)))
(defguile "print-options-interface" (&optional (arg nil argp))
  (if argp (options-interface *print-options* arg) (options-interface *print-options*)))
(defguile "call-with-blocked-asyncs" (thunk) (funcall thunk))
(defguile "call-with-unblocked-asyncs" (thunk) (funcall thunk))
(defguile "with-continuation-barrier" (thunk)
  ;; as Guile's: continuations can't leave or enter the call's extent, and
  ;; a throw it doesn't catch is reported to the error port, and #f returned
  (let ((frame (vector :barrier nil "with-continuation-barrier" :escapes)))
    (declare (dynamic-extent frame))
    (qsx::with-frame (frame)
      (funcall (root-value "catch") qs:true thunk
	       (lambda (key &rest args)
		 (let ((print (root-value "print-exception"))
		       (port (funcall (root-value "current-error-port"))))
		   (if print
		       (funcall print port qs:false key args)
		       (format port "Throw to key ~A~%" key)))
		 qs:false)))))
(defguile "%get-stack-size" () 0)
(defguile "get-internal-real-time" () (qs-r7rs::precise-real-time))
(defguile "get-internal-run-time" () (get-internal-run-time))
(defguile "current-time" () (- (get-universal-time) #.(encode-universal-time 0 0 0 1 1 1970 0)))
(defguile "program-arguments" () (copy-list *program-arguments*))
(defguile "set-program-arguments" (args) (setq *program-arguments* args) *unspecified*)

;; Keywords are Lisp symbols, but not Scheme symbols to Guile
(defguile "symbol?" (x) (bool (and (symbolp x) (qs:scheme-symbol-p x) (not (keywordp x)))))

(defvar *syntax-session-id* (list :session))
(defguile "syntax-session-id" () *syntax-session-id*)

;; Quasischeme's own procedures by name, for the replacement modules in
;; src/guile/modules/
(defguile "%host-ref" (name) (qsx:host-ref (qs:scheme-symbol-name name)))

;;; #nil, Emacs Lisp's nil: false, and the empty list, to Guile's own
;;; predicates (src/guile/compile.lisp makes it false to `if').
(defguile "not" (x) (bool (or (eq x qs:false) (eq x *elisp-nil*))))
(defguile "null?" (x) (bool (or (null x) (eq x *elisp-nil*))))
(defguile "boolean?" (x) (bool (or (eq x qs:false) (eq x qs:true) (eq x *elisp-nil*))))
