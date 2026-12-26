; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-

;;;; The C half of (system foreign) and (system foreign-library), on the
;;;; foreign-function layer the Schemes share (src/ffi.lisp): pointer
;;;; objects, the foreign types, pointer->procedure and
;;;; procedure->pointer, dlopen and dlsym.
;;;;
;;;; A pointer is either an address, interned so that pointers to the
;;;; same address are eq? (and %null-pointer is (make-pointer 0)), or a
;;;; place in a bytevector (bytevector->pointer, string->pointer), which
;;;; is pinned whenever it is passed to C, so C reads and writes the
;;;; bytevector itself.  pointer->bytevector of foreign memory copies it:
;;;; a Lisp vector can't be laid over C's memory, so writes to the copy
;;;; don't reach C.  It returns the bytevector itself for a pointer to
;;;; the whole of one.

(in-package "QUASISCHEME-GUILE")

(defvar *bytevector-address-hook* nil
  "A function giving a bytevector's address, or NIL: the VM's, for the
images it loaded (src/guile/vm.lisp).")
(defvar *address-dereference-hook* nil
  "NIL, or a function of an address: the object stored in the word there,
and true, if the address is in memory that isn't real (a VM image's).")

(defvar *address-object-hook* nil
  "A function giving the object at an address, or NIL: the VM's, for the
static objects of its images.")

(defstruct (gpointer (:constructor %make-gpointer (address &optional backing (offset 0)))
		     (:copier nil))
  address				; for foreign memory
  backing				; or the bytevector pointed into
  offset
  (finalizer nil))

(defun pointer-place (p)
  "What the shared layer takes: an address, or (bytevector . offset)."
  (if (gpointer-backing p) (cons (gpointer-backing p) (gpointer-offset p)) (gpointer-address p)))

(defun pointer-address* (p) (qsffi:call-with-address (pointer-place p) #'identity))

(defmethod print-object ((p gpointer) stream)
  (format stream "#<pointer 0x~(~X~)>" (pointer-address* p)))

(defvar *pointers* (make-hash-table :test 'eql :weakness :value :synchronized t))

(defun make-pointer* (address)
  (or (gethash address *pointers*)
      (setf (gethash address *pointers*) (%make-gpointer address))))

(defun check-pointer (subr p &optional (pos 1))
  (unless (gpointer-p p) (wrong-type subr pos p))
  p)

(defun check-non-null (subr p)
  (check-pointer subr p)
  (when (eql (gpointer-address p) 0)
    (guile-error (ssym "null-pointer-error") subr "null pointer dereference" '()))
  p)

;;; scm->pointer: an object's "address" is a number standing for it
(defvar *object-addresses* (make-hash-table :test 'eq :weakness :key :synchronized t))
(defvar *address-objects* (make-hash-table :test 'eql :weakness :value :synchronized t))
(defvar *next-object-address* #x1000)

(defun object-address (x)
  (or (gethash x *object-addresses*)
      (let ((a (incf *next-object-address* 16)))
	(setf (gethash a *address-objects*) x (gethash x *object-addresses*) a))))

(defun object-at-address (address)
  (multiple-value-bind (x found) (gethash address *address-objects*)
    (if found x (guile-error (ssym "misc-error") "scm->object" "no object at address ~S" (list address)))))

;;; (system base types)'s scm->object (src/guile/modules/system/base/
;;; types.scm): an object here, from its bits as object-address gives
;;; them, as libguile's would be read from its memory: what can be
;;; copied is, structs become inferior structs, the rest inferior
;;; objects of Guile's kinds.  MAKE-OBJECT, MAKE-STRUCT and SET-FIELDS
;;; are the module's constructors.

(defun port-type-name (p)
  (let ((data (port-data p)))
    (cond ((memory-p data)
	   (cond ((memory-string-p data) "string")
		 ((port-input-p p) "r6rs-bytevector-input-port")
		 (t "r6rs-bytevector-output-port")))
	  (t (port-kind p)))))

(defun scm-bits->object (bits make-object make-struct set-fields)
  (let ((visited (make-hash-table :test 'eq)))
    (labels ((io (kind sub x)
	       (if sub (funcall make-object kind sub (object-address x)) (funcall make-object kind (object-address x))))
	     (visit (x result) (setf (gethash x visited) result))
	     (convert (x)
	       (multiple-value-bind (seen found) (gethash x visited)
		 (when found (return-from convert seen)))
	       (cond ((integerp x)
		      (if (<= (- -1 +guile-fixnum-max+) x +guile-fixnum-max+) x (io (ssym "bignum") nil x)))
		     ((typep x 'double-float) x)
		     ((numberp x) (io (ssym "number") nil x))
		     ((or (characterp x) (null x) (assoc x *immediate-bits* :test #'eq)) x)
		     ((stringp x) (qs::copy-string x))
		     ((symbolp x) x)
		     ((consp x)
		      (let ((c (cons nil nil)))
			(visit x c)
			(setf (car c) (convert (car x)) (cdr c) (convert (cdr x)))
			c))
		     ((simple-vector-p x)
		      (let ((v (make-array (length x))))
			(visit x v)
			(dotimes (i (length x) v) (setf (svref v i) (convert (svref x i))))))
		     ((typep x '(simple-array (unsigned-byte 8) (*))) (copy-seq x))
		     ((gpointer-p x) (make-pointer* (gpointer-address x)))
		     ((struct-p x)
		      (let* ((vtable (struct-vtable-of x))
			     (name (svref (gstruct-slots vtable) +vtable-index-name+))
			     (result (funcall make-struct name qs:false)))
			(visit x result)
			(funcall set-fields result
				 (map 'list #'convert (subseq (struct-slots-of x) 0 (vtable-nfields vtable))))
			result))
		     ((gethash x *guardian-procedures*) (io (ssym "smob") 31 x))
		     ((weak-vector-p x) (io (ssym "weak-vector") nil x))
		     ((ghash-p x) (io (ssym (if (ghash-weakness x) "weak-table" "hash-table")) nil x))
		     ((bit-vector-p x) (io (ssym "bitvector") nil x))
		     ((or (garray-p x) (arrayp x)) (io (ssym "array") nil x))
		     ((fluid-p x) (io (ssym "fluid") nil x))
		     ((dynamic-state-p x) (io (ssym "dynamic-state") nil x))
		     ((gvariable-p x) (io (ssym "variable") nil x))
		     ((syntax-object-p x) (io (ssym "syntax") nil x))
		     ((gport-p x)
		      (io (ssym "port") (funcall make-object (ssym "port-type") (port-type-name x) 0) x))
		     ((functionp x) (io (ssym "program") nil x))
		     (t (io (ssym "smob") 0 x)))))
      (cond ((= (logand bits 3) 2)
	     (let ((n (ash bits -2))) (if (logbitp 61 n) (- n (ash 1 62)) n)))
	    ((= (logand bits #xff) #x0c) (code-char (ash bits -8)))
	    ((car (rassoc bits *immediate-bits*)))
	    ((= (logand bits 7) 0) (convert (object-at-address bits)))
	    (t (funcall make-object (ssym "unknown") bits))))))

(defguile "%scm->object" (bits make-object make-struct set-fields)
  (scm-bits->object bits make-object make-struct set-fields))

;;; ------------------------------------------------------------------
;;; Types: Guile's codes, '* for a pointer, a list for a struct

(defparameter *foreign-type-codes*
  '(("void" . 0) ("float" . 1) ("double" . 2) ("uint8" . 3) ("int8" . 4)
    ("uint16" . 5) ("int16" . 6) ("uint32" . 7) ("int32" . 8) ("uint64" . 9) ("int64" . 10)
    ("complex-float" . 11) ("complex-double" . 12)
    ;; the C types, by their size here
    ("short" . 6) ("unsigned-short" . 5) ("int" . 8) ("unsigned-int" . 7)
    ("long" . 10) ("unsigned-long" . 9) ("size_t" . 9) ("ssize_t" . 10) ("ptrdiff_t" . 10)
    ("intptr_t" . 10) ("uintptr_t" . 9)))

(defparameter *code-ctypes*
  #(:void :float :double :uint8 :int8 :uint16 :int16 :uint32 :int32 :uint64 :int64))

(defun pointer-type-p (type)
  (and (symbolp type) (not (keywordp type)) (string= (qs:scheme-symbol-name type) "*")))

(defun ffi-type (subr type)
  "The shared layer's type for Guile's foreign TYPE."
  (cond ((pointer-type-p type)
	 (list :pointer :pointer
	       (lambda (x) (pointer-place (check-pointer subr x)))
	       #'make-pointer*))
	((and (integerp type) (<= 1 type 2)) (list (svref *code-ctypes* type) :float))
	((eql type 0) (list :void :void))
	((and (integerp type) (<= 3 type 10)) (list (svref *code-ctypes* type) :number))
	(t (guile-error (ssym "misc-error") subr "unsupported foreign type: ~S (structs and complex numbers are passed by reference only here)"
			(list type)))))

(defun type-size* (type)
  (cond ((pointer-type-p type) 8)
	((listp type) (struct-layout type))
	((eql type 11) 8)
	((eql type 12) 16)
	((and (integerp type) (<= 1 type 10)) (qsffi:type-size (svref *code-ctypes* type)))
	(t (wrong-type "sizeof" 1 type))))

(defun type-alignment* (type)
  (cond ((listp type) (if type (reduce #'max (mapcar #'type-alignment* type)) 1))
	((eql type 11) 4)
	((eql type 12) 8)
	(t (type-size* type))))

(defun struct-layout (types)
  "The size of a C struct of TYPES."
  (let ((offset 0))
    (dolist (type types)
      (let ((a (type-alignment* type)))
	(setq offset (+ (* a (ceiling offset a)) (type-size* type)))))
    (let ((a (type-alignment* types)))
      (* a (ceiling offset a)))))

;;; ------------------------------------------------------------------
;;; Strings

(defun encoding-name (encoding)
  (if (or (null encoding) (eq encoding qs:false))
      :utf-8
      (let ((name (string-upcase encoding)))
	(cond ((member name '("UTF-8" "UTF8") :test #'string=) :utf-8)
	      ((member name '("ISO-8859-1" "ISO8859-1" "LATIN1" "LATIN-1") :test #'string=) :latin-1)
	      ((member name '("ASCII" "US-ASCII" "ANSI_X3.4-1968") :test #'string=) :ascii)
	      (t (intern name "KEYWORD"))))))

(defun encode-string (subr string encoding)
  "STRING's bytes in ENCODING, NUL-terminated; characters ENCODING lacks
go as %default-port-conversion-strategy says."
  (let ((limit (case encoding (:latin-1 256) (:ascii 128))))
    (when (and limit (find-if (lambda (c) (>= (char-code c) limit)) string))
      (let ((strategy (qs:scheme-symbol-name (fluid-value (root-value "%default-port-conversion-strategy")))))
	(setq string
	      (with-output-to-string (out)
		(loop for c across string
		      do (cond ((< (char-code c) limit) (write-char c out))
			       ((string= strategy "escape") (format out "\\u~(~4,'0X~)" (char-code c)))
			       ((string= strategy "substitute") (write-char #\? out))
			       (t (guile-error (ssym "encoding-error") subr
					       "conversion to port encoding failed" '()))))))))
    (sb-ext:string-to-octets string :external-format encoding :null-terminate t)))

;;; ------------------------------------------------------------------

(defextension "scm_init_foreign"
  (append
   (loop for (name . code) in *foreign-type-codes* collect (cons name code))
   (list
    (cons "%null-pointer" (make-pointer* 0))
    (cons "pointer?" (lambda (x) (bool (gpointer-p x))))
    (cons "make-pointer" (lambda (address &optional finalizer)
			   (let ((p (make-pointer* address)))
			     (when (and finalizer (gpointer-p finalizer))
			       (set-pointer-finalizer p finalizer))
			     p)))
    (cons "pointer-address" (lambda (p) (pointer-address* (check-pointer "pointer-address" p))))
    (cons "scm->pointer" (lambda (x) (make-pointer* (object-address x))))
    (cons "pointer->scm" (lambda (p)
			   (multiple-value-bind (x found) (gethash (pointer-address* p) *address-objects*)
			     (cond (found x)
				   ((and *address-object-hook* (funcall *address-object-hook* (pointer-address* p))))
				   (t (wrong-type "pointer->scm" 1 p))))))
    (cons "set-pointer-finalizer!" (lambda (p finalizer)
				     (set-pointer-finalizer (check-pointer "set-pointer-finalizer!" p) finalizer)
				     *unspecified*))
    (cons "bytevector->pointer" (lambda (bv &optional (offset 0))
				  (unless (typep bv 'qs-r6rs::octets) (wrong-type "bytevector->pointer" 1 bv))
				  (let ((base (and *bytevector-address-hook* (funcall *bytevector-address-hook* bv))))
				    (if base
					(make-pointer* (+ base offset))
					(%make-gpointer nil bv offset)))))
    (cons "pointer->bytevector" #'pointer->bytevector)
    (cons "dereference-pointer" (lambda (p)
				  (check-non-null "dereference-pointer" p)
				  (multiple-value-bind (object found)
				      (and *address-dereference-hook*
					   (funcall *address-dereference-hook* (pointer-address* p)))
				    (if found
					(make-pointer* (object-address object))
					(make-pointer* (qsffi:call-with-address
							(pointer-place p)
							(lambda (a) (qsffi:mem-ref :pointer a))))))))
    (cons "string->pointer" (lambda (string &optional encoding)
			      (%make-gpointer nil (encode-string "string->pointer" string (encoding-name encoding)))))
    (cons "pointer->string" (lambda (p &optional (length -1) encoding)
			      (check-non-null "pointer->string" p)
			      (qsffi:call-with-address
			       (pointer-place p)
			       (lambda (a)
				 (qsffi:read-c-string a :length (and (>= length 0) length)
							:encoding (encoding-name encoding))))))
    (cons "sizeof" #'type-size*)
    (cons "alignof" #'type-alignment*)
    (cons "pointer->procedure" #'pointer->procedure)
    (cons "procedure->pointer" (lambda (return procedure arg-types)
				 (make-pointer*
				  (qsffi:foreign-callback
				   procedure
				   (mapcar (lambda (type) (ffi-type "procedure->pointer" type)) arg-types)
				   (ffi-type "procedure->pointer" return))))))))

(defun set-pointer-finalizer (p finalizer)
  "Call the C function FINALIZER on P's address once P is garbage."
  (setf (gpointer-finalizer p) finalizer)
  (let ((address (pointer-address* p))
	(function (pointer-address* finalizer)))
    (trivial-garbage:finalize p (lambda ()
				  (cffi:foreign-funcall-pointer (sb-sys:int-sap function) ()
								:pointer (sb-sys:int-sap address) :void)))))

(defun pointer->bytevector (p length &optional (offset 0) uvec-type)
  (declare (ignore uvec-type))
  (check-non-null "pointer->bytevector" p)
  (let ((bv (gpointer-backing p)))
    (if (and bv (zerop (+ offset (gpointer-offset p))) (= length (length bv)))
	bv
	(qsffi:call-with-address
	 (pointer-place p)
	 (lambda (a)
	   (let ((octets (make-array length :element-type '(unsigned-byte 8)))
		 (sap (sb-sys:int-sap (+ a offset))))
	     (dotimes (i length octets)
	       (setf (aref octets i) (sb-sys:sap-ref-8 sap i)))))))))

(defun pointer->procedure (return p arg-types &rest options)
  (check-pointer "pointer->procedure" p 2)
  (let ((errno (loop for (k v) on options by #'cddr
		     thereis (and (keywordp k) (string-equal (symbol-name k) "RETURN-ERRNO?")
				  (not (eq v qs:false))))))
    (qsffi:foreign-function (pointer-address* p)
			    (mapcar (lambda (type) (ffi-type "pointer->procedure" type)) arg-types)
			    (let ((r (ffi-type "pointer->procedure" return)))
			      (if (eq (second r) :void) (list :void :void) r))
			    :errno errno)))

;;; C functions some Guile programs dlsym that the platform's C library
;;; may lack (glibc's, on macOS): Guix's (guix utils) compares versions
;;; with strverscmp.  dlsym gives these when the library hasn't one.

(defun strverscmp* (a b)
  "glibc's strverscmp: A and B compared as strings, except that runs of
digits compare as numbers (a run with leading zeros as a fraction)."
  (let ((i 0) (j 0) (la (length a)) (lb (length b)))
    (flet ((run-end (s k) (or (position-if-not #'digit-char-p s :start k) (length s))))
      (loop
	(cond ((and (= i la) (= j lb)) (return 0))
	      ((= i la) (return -1))
	      ((= j lb) (return 1)))
	(let ((ca (char a i)) (cb (char b j)))
	  (if (and (digit-char-p ca) (digit-char-p cb))
	      (let* ((ea (run-end a i)) (eb (run-end b j))
		     (ra (subseq a i ea)) (rb (subseq b j eb)))
		(if (or (char= ca #\0) (char= cb #\0))
		    ;; fractional parts: compare as strings, shorter first on a tie
		    (let ((c (cond ((string< ra rb) -1) ((string> ra rb) 1) (t 0))))
		      (unless (zerop c) (return c)))
		    (let ((na (parse-integer ra)) (nb (parse-integer rb)))
		      (cond ((< na nb) (return -1)) ((> na nb) (return 1)))))
		(setq i ea j eb))
	      (progn
		(cond ((char< ca cb) (return -1)) ((char> ca cb) (return 1)))
		(incf i) (incf j))))))))

(cffi:defcallback strverscmp-callback :int ((a :string) (b :string))
  (strverscmp* a b))

(defparameter *libc-fallbacks*
  (list (cons "strverscmp" (lambda () (cffi:callback strverscmp-callback))))
  "Name -> a thunk giving the address of our version of a C function.")

(defextension "scm_init_system_foreign_library"
  (list
   (cons "dlopen" (lambda (name flags)
		    (multiple-value-bind (handle message)
			(qsffi:dlopen (if (eq name qs:false) nil name) flags)
		      (if handle
			  (make-pointer* handle)
			  (guile-error (ssym "misc-error") "dlopen" "file: ~S, message: ~S"
				       (list name message))))))
   (cons "dlsym" (lambda (handle name)
		   (multiple-value-bind (address message)
		       (qsffi:dlsym (pointer-address* (check-pointer "dlsym" handle)) name)
		     (let ((fallback (and (not address) (stringp name)
					  (cdr (assoc name *libc-fallbacks* :test #'string=)))))
		       (cond (address (make-pointer* address))
			     (fallback (make-pointer* (cffi:pointer-address (funcall fallback))))
			     (t (guile-error (ssym "misc-error") "dlsym" "Error resolving ~S: ~S"
					     (list name message))))))))
   (cons "RTLD_LAZY" qsffi:+rtld-lazy+)
   (cons "RTLD_NOW" qsffi:+rtld-now+)
   (cons "RTLD_GLOBAL" qsffi:+rtld-global+)
   (cons "RTLD_LOCAL" qsffi:+rtld-local+)))

;;; The older dynamic-link interface, as libguile defines it (dynl.c): the
;;; root's procedures, calling (system foreign-library)'s.

(defun foreign-library-procedure (name)
  (let* ((iface (funcall (root-value "resolve-interface")
			 (list (ssym "system") (ssym "foreign-library"))))
	 (v (module-variable* iface (ssym name))))
    (unless v (guile-error (ssym "misc-error") name "no ~A in (system foreign-library)" (list name)))
    (gvariable-value v)))

(defguile "dynamic-link" (&rest filename)
  (apply (foreign-library-procedure "load-foreign-library") filename))
(defguile "dynamic-object?" (x)
  (funcall (foreign-library-procedure "foreign-library?") x))
(defguile "dynamic-pointer" (name library)
  (funcall (foreign-library-procedure "foreign-library-pointer") library name))
(defguile "dynamic-func" (name library)
  (funcall (foreign-library-procedure "foreign-library-pointer") library name))
(defguile "dynamic-call" (name library)
  (let ((pointer (funcall (foreign-library-procedure "foreign-library-pointer") library name)))
    (cffi:foreign-funcall-pointer (pointer-address* pointer) () :void)
    *unspecified*))
