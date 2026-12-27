; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-R7RS -*-

;;;; R7RS run-time primitives written in Common Lisp
;;;;
;;;; Things that are most naturally CL: typed vectors (bytevectors),
;;;; floor/truncate division, UTF-8, the exception machinery, record
;;;; types, parameters, process context.  Each is registered with
;;;; DEFPRIM under its Scheme name; r7rs.lisp installs them as variables
;;;; in the implementation environment that backs (scheme base) etc.
;;;; Scheme-level derived forms and the easy list/string/vector
;;;; procedures are in base.scm.
;;;;
;;;; Conventions: Scheme #f is the symbol QS:FALSE, #t is T, and NIL is
;;;; the empty list, so predicates return (QS:TRUE? <cl-boolean>) and
;;;; tests of Scheme values use QS:TRUEP.

(in-package "QUASISCHEME-R7RS")

(defvar *primitives* '()
  "Alist of (scheme-name-string . function), in definition order.")

(defun register-primitive (name function)
  (let ((cell (assoc name *primitives* :test #'string=)))
    (if cell
	(setf (cdr cell) function)
	(setq *primitives* (nconc *primitives* (list (cons name function)))))
    name))

(defmacro defprim (name lambda-list &body body)
  `(register-primitive ,name (lambda ,lambda-list ,@body)))

(defun primitive (name)
  (or (cdr (assoc name *primitives* :test #'string=))
      (error "no R7RS primitive ~A" name)))

(defun bool (x) (qs:true? x))

(defun scheme-error (control &rest args)
  (apply #'qs:scheme-error control args))

;;; ------------------------------------------------------------------
;;; Booleans, symbols

(defprim "boolean=?" (a b &rest more)
  (flet ((check (x) (unless (or (eq x t) (eq x qs:false))
		      (scheme-error "boolean=?: not a boolean: ~S" x))))
    (check a) (check b) (mapc #'check more)
    (bool (and (eq a b) (every (lambda (x) (eq x a)) more)))))

(defprim "symbol=?" (a b &rest more)
  (flet ((check (x) (unless (qs:scheme-symbol-p x)
		      (scheme-error "symbol=?: not a symbol: ~S" x))))
    (check a) (check b) (mapc #'check more)
    (bool (and (eq a b) (every (lambda (x) (eq x a)) more)))))

;;; ------------------------------------------------------------------
;;; Numbers (R7RS 6.2.6)

(defprim "exact-integer?" (x) (bool (integerp x)))

(defprim "exact-integer-sqrt" (n)
  (unless (and (integerp n) (>= n 0))
    (scheme-error "exact-integer-sqrt: not a nonnegative exact integer: ~S" n))
  (let ((s (isqrt n)))
    (values s (- n (* s s)))))

(defun check-integers (who &rest xs)
  (dolist (x xs)
    (unless (or (integerp x) (and (floatp x) (qs:integer-number-p x)))
      (scheme-error "~A: not an integer: ~S" who x))))

;;; The integer divisions.  Inexact integers give inexact results, as
;;; R7RS 6.2.6 requires: (truncate/ -5.0 -2) => 2.0 -1.0.
(defmacro def-division (prefix exact-op float-op)
  (let ((fn (intern (format nil "~:@(~A~)-DIVISION" prefix))))
    `(progn
       (defun ,fn (n d)
	 (check-integers ,(format nil "~A/" prefix) n d)
	 (when (zerop d) (scheme-error ,(format nil "~A/: division by zero" prefix)))
	 (if (or (floatp n) (floatp d))
	     (multiple-value-bind (q r) (,float-op n d)
	       (values (qs::real-double q) (qs::real-double r)))
	     (,exact-op n d)))
       (defprim ,(format nil "~A/" prefix) (n d) (,fn n d))
       (defprim ,(format nil "~A-quotient" prefix) (n d) (values (,fn n d)))
       (defprim ,(format nil "~A-remainder" prefix) (n d) (nth-value 1 (,fn n d))))))

(def-division "floor" qs::exact-floor ffloor)
(def-division "truncate" qs::exact-truncate ftruncate)

(defun float-nan-p (x)
  (and (floatp x) (float-features:float-nan-p x)))

(defun float-infinite-p (x)
  (and (floatp x) (float-features:float-infinity-p x)))

(defprim "nan?" (x)
  (unless (numberp x) (scheme-error "nan?: not a number: ~S" x))
  (bool (or (float-nan-p x)
	    (and (complexp x) (or (float-nan-p (realpart x)) (float-nan-p (imagpart x)))))))
(defprim "infinite?" (x)
  (unless (numberp x) (scheme-error "infinite?: not a number: ~S" x))
  (bool (or (float-infinite-p x)
	    (and (complexp x) (or (float-infinite-p (realpart x))
				  (float-infinite-p (imagpart x)))))))
(defprim "finite?" (x)
  (unless (numberp x) (scheme-error "finite?: not a number: ~S" x))
  (bool (not (or (float-nan-p x) (float-infinite-p x)
		 (and (complexp x)
		      (or (float-nan-p (realpart x)) (float-infinite-p (realpart x))
			  (float-nan-p (imagpart x)) (float-infinite-p (imagpart x))))))))

;;; ------------------------------------------------------------------
;;; Characters and strings (the Unicode-sensitive parts of (scheme char))

(defprim "char-foldcase" (c) (char-downcase c))
(defprim "string-foldcase" (s)
  (or (qs::map-ascii-case s 0 (length (the string s)) nil) (qs::made-string (string-downcase s))))
(defprim "string-upcase" (s)
  (or (qs::map-ascii-case s 0 (length (the string s)) t)
      (qs::made-string (string-upcase s))))
(defprim "string-downcase" (s)
  (or (qs::map-ascii-case s 0 (length (the string s)) nil)
      (qs::made-string (string-downcase s))))
(defprim "digit-value" (c)
  (or (qs::decimal-digit-value c) qs:false))

;;; ------------------------------------------------------------------
;;; Bytevectors (R7RS 6.9).  CL has these natively.

(deftype bytevector ()
  ;; any octet vector: a slice (Guile's bytevector-slice) is displaced
  '(array (unsigned-byte 8) (*)))

(defun check-bytevector (who x)
  (unless (typep x 'bytevector)
    (scheme-error "~A: not a bytevector: ~S" who x)))

(defun check-byte (who x)
  (unless (typep x '(unsigned-byte 8))
    (scheme-error "~A: not a byte (0..255): ~S" who x)))

(defun range (who length start end)
  (let ((start (or start 0)) (end (or end length)))
    (unless (and (integerp start) (integerp end) (<= 0 start end length))
      (scheme-error "~A: bad range ~S..~S for length ~S" who start end length))
    (values start end)))

;;; Strings' copying, filling and lists, of a range (R7RS 6.7)

(defun check-string (who x) (qs::check-string-argument who x))

(defprim "string-copy" (s &optional start end)
  (check-string "string-copy" s)
  (multiple-value-bind (start end) (range "string-copy" (length (the string s)) start end)
    (qs::copy-string s start end)))

(defprim "string-copy!" (to at from &optional start end)
  (check-string "string-copy!" to)
  (check-string "string-copy!" from)
  (multiple-value-bind (start end) (range "string-copy!" (length (the string from)) start end)
    (unless (and (typep at 'fixnum) (<= 0 at (- (length (the string to)) (- end start))))
      (scheme-error "string-copy!: ~D characters don't fit at ~S of ~D" (- end start) at (length to)))
    (qs::move-string to at from start end)
    qs:unspecific))

(defprim "string-fill!" (s c &optional start end)
  (check-string "string-fill!" s)
  (multiple-value-bind (start end) (range "string-fill!" (length (the string s)) start end)
    (qs::fill-string s c start end)
    qs:unspecific))

(defprim "string->list" (s &optional start end)
  (check-string "string->list" s)
  (multiple-value-bind (start end) (range "string->list" (length (the string s)) start end)
    (qs::string-to-list s start end)))

(defprim "bytevector?" (x) (bool (typep x 'bytevector)))

(defprim "make-bytevector" (k &optional (fill 0))
  (check-byte "make-bytevector" fill)
  (make-array k :element-type '(unsigned-byte 8) :initial-element fill))

(defprim "bytevector" (&rest bytes)
  (mapc (lambda (b) (check-byte "bytevector" b)) bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

(defprim "bytevector-length" (bv)
  (check-bytevector "bytevector-length" bv)
  (length bv))

(defprim "bytevector-u8-ref" (bv k)
  (check-bytevector "bytevector-u8-ref" bv)
  (unless (and (integerp k) (< -1 k (length bv)))
    (scheme-error "bytevector-u8-ref: index out of range: ~S" k))
  (aref bv k))

(defprim "bytevector-u8-set!" (bv k byte)
  (check-bytevector "bytevector-u8-set!" bv)
  (check-byte "bytevector-u8-set!" byte)
  (unless (and (integerp k) (< -1 k (length bv)))
    (scheme-error "bytevector-u8-set!: index out of range: ~S" k))
  (setf (aref bv k) byte)
  qs:unspecific)

(defprim "bytevector-copy" (bv &optional start end)
  (check-bytevector "bytevector-copy" bv)
  (multiple-value-bind (start end) (range "bytevector-copy" (length bv) start end)
    (subseq bv start end)))

(defprim "bytevector-copy!" (to at from &optional start end)
  (check-bytevector "bytevector-copy!" to)
  (check-bytevector "bytevector-copy!" from)
  (multiple-value-bind (start end) (range "bytevector-copy!" (length from) start end)
    (unless (<= 0 at (- (length to) (- end start)))
      (scheme-error "bytevector-copy!: destination too small"))
    (replace to from :start1 at :start2 start :end2 end)
    qs:unspecific))

(defprim "bytevector-append" (&rest bvs)
  (mapc (lambda (b) (check-bytevector "bytevector-append" b)) bvs)
  (apply #'concatenate '(vector (unsigned-byte 8)) bvs))

;;; UTF-8 (R7RS: utf8->string, string->utf8)

;;; Each in two passes, sizing the result and then filling it: a string
;;; output stream or an adjustable vector, then a copy, cost 4x as much.

(declaim (inline utf8-encode-1))
(defun utf8-encode-1 (string start end)
  (declare (string string) (fixnum start end))
  (flet ((size (code)
	   (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4))))
    (let ((n 0))
      (declare (fixnum n))
      (loop for i of-type fixnum from start below end
	    do (incf n (size (char-code (char string i)))))
      (let ((out (make-array n :element-type '(unsigned-byte 8)))
	    (j 0))
	(declare (fixnum j))
	(flet ((put (byte) (setf (aref out j) byte) (incf j)))
	  (declare (inline put))
	  (loop for i of-type fixnum from start below end
		for code of-type (integer 0 #x10FFFF) = (char-code (char string i))
		do (cond ((< code #x80) (put code))
			 ((< code #x800)
			  (put (logior #xC0 (ash code -6)))
			  (put (logior #x80 (logand code #x3F))))
			 ((< code #x10000)
			  (put (logior #xE0 (ash code -12)))
			  (put (logior #x80 (logand (ash code -6) #x3F)))
			  (put (logior #x80 (logand code #x3F))))
			 (t
			  (put (logior #xF0 (ash code -18)))
			  (put (logior #x80 (logand (ash code -12) #x3F)))
			  (put (logior #x80 (logand (ash code -6) #x3F)))
			  (put (logior #x80 (logand code #x3F)))))))
	out))))

(defun utf8-encode (string start end)
  (declare (string string) (fixnum start end))
  ;; the loops below for each kind of simple string, CHAR not dispatching
  ;; on it per character (string->utf8 took 2.7 times Guile's)
  (let ((string (qs::string-storage string)))
    (typecase string
      ((simple-array character (*))
       (or (qs::ascii-octets string start end) (utf8-encode-1 string start end)))
      #+(or sbcl ecl)
      (simple-base-string
       (or (qs::ascii-octets string start end) (utf8-encode-1 string start end)))
      (t (utf8-encode-1 string start end)))))

(declaim (inline utf8-decode-1))
(defun utf8-decode-1 (bv start end)
  (declare (type bytevector bv) (fixnum start end))
  (flet ((continuation-bytes (b i)
	   ;; how many bytes follow the lead byte B at I
	   (declare (type (unsigned-byte 8) b) (fixnum i))
	   (let ((n (cond ((< b #x80) 0) ((< b #xC0) -1) ((< b #xE0) 1)
			  ((< b #xF0) 2) ((< b #xF8) 3) (t -1))))
	     (when (or (minusp n) (>= (+ i n) end))
	       (scheme-error "utf8->string: invalid UTF-8 at byte ~D" i))
	     n)))
    (declare (inline continuation-bytes))
    ;; first, the number of characters (and the lead bytes checked)
    (let ((count 0) (i start))
      (declare (fixnum count i))
      (loop while (< i end)
	    do (incf i (1+ (continuation-bytes (aref bv i) i)))
	       (incf count))
      (let ((out (make-string count)) (j 0))
	(declare (fixnum j))
	(setq i start)
	(loop while (< i end)
	      do (let* ((b (aref bv i))
			(n (continuation-bytes b i))
			(code (if (zerop n) b (logand b (ash #x3F (- n))))))
		   (declare (fixnum n code))
		   (loop for k of-type fixnum from 1 to n
			 do (let ((c (aref bv (+ i k))))
			      (unless (= (logand c #xC0) #x80)
				(scheme-error "utf8->string: invalid UTF-8 at byte ~D" (+ i k)))
			      (setq code (logior (ash code 6) (logand c #x3F)))))
		   (setf (schar out j) (code-char code))
		   (incf j)
		   (incf i (1+ n))))
	out))))

(defun utf8-decode (bv start end)
  (declare (type bytevector bv) (fixnum start end))
  ;; a simple bytevector's loop with AREF not dispatching per byte
  (if (typep bv '(simple-array (unsigned-byte 8) (*)))
      (or (qs::ascii-octets-string bv start end) (utf8-decode-1 bv start end))
      (utf8-decode-1 bv start end)))

(defprim "string->utf8" (s &optional start end)
  (multiple-value-bind (start end) (range "string->utf8" (length s) start end)
    (utf8-encode s start end)))

(defprim "utf8->string" (bv &optional start end)
  (check-bytevector "utf8->string" bv)
  (multiple-value-bind (start end) (range "utf8->string" (length bv) start end)
    (utf8-decode bv start end)))

;;; ------------------------------------------------------------------
;;; Record types (define-record-type is a macro in base.scm over these)

(defstruct (record-type (:constructor %make-record-type (name fields)))
  name fields)

(defstruct (record (:constructor %make-record (rtd values)))
  rtd values)

(defmethod print-object ((r record-type) stream)
  (print-unreadable-object (r stream)
    (format stream "Record-type ~A" (record-type-name r))))

(defmethod print-object ((r record) stream)
  (print-unreadable-object (r stream)
    (format stream "Record ~A" (record-type-name (record-rtd r)))))

(defun field-index (who type field)
  (or (position field (record-type-fields type))
      (scheme-error "~A: ~S has no field ~S" who (record-type-name type) field)))

(defprim "%make-record-type" (name fields)
  (%make-record-type (if (symbolp name) (symbol-name name) name) fields))

(defprim "%record-constructor" (type field-names)
  (let* ((n (length (record-type-fields type)))
	 (indexes (mapcar (lambda (f) (field-index "record constructor" type f)) field-names))
	 (arity (length indexes)))
    (lambda (&rest args)
      (unless (= (length args) arity)
	(scheme-error "~A constructor: expected ~D arguments, got ~D"
		      (record-type-name type) arity (length args)))
      (let ((values (make-array n :initial-element qs:false)))
	(loop for i in indexes for a in args do (setf (svref values i) a))
	(%make-record type values)))))

(defprim "%record-predicate" (type)
  (lambda (obj) (bool (and (record-p obj) (eq (record-rtd obj) type)))))

(defprim "%record-accessor" (type field)
  (let ((i (field-index "record accessor" type field)))
    (lambda (obj)
      (unless (and (record-p obj) (eq (record-rtd obj) type))
	(scheme-error "~A accessor: not a ~A: ~S" field (record-type-name type) obj))
      (svref (record-values obj) i))))

(defprim "%record-modifier" (type field)
  (let ((i (field-index "record modifier" type field)))
    (lambda (obj value)
      (unless (and (record-p obj) (eq (record-rtd obj) type))
	(scheme-error "~A modifier: not a ~A: ~S" field (record-type-name type) obj))
      (setf (svref (record-values obj) i) value)
      qs:unspecific)))

;;; ------------------------------------------------------------------
;;; Exceptions (R7RS 6.11)
;;;
;;; RAISE / WITH-EXCEPTION-HANDLER keep an explicit handler stack,
;;; *HANDLERS*, so a handler runs in the dynamic context of the RAISE
;;; minus itself, as R7RS requires, and RAISE-CONTINUABLE can return.
;;; Errors signalled by the Lisp underneath (CAR of a non-pair, ...)
;;; reach the same handlers through a HANDLER-BIND installed by
;;; WITH-EXCEPTION-HANDLER; the CL condition object becomes the raised
;;; object, so ERROR-OBJECT? is true of it.

(defvar *handlers* '())

(defvar *call-handler* 'call-handler
  "CALL-HANDLER (below), or a function like it: src/continuations.lisp
makes a handler's continuation one a full continuation can re-enter.")

(defvar *call-with-handler* 'call-with-handler
  "CALL-WITH-HANDLER (below), or a function like it.  (Likewise.)")

(defstruct (error-object (:constructor make-error-object
					 (message irritants &optional who (kind :error))))
  message irritants
  who		; R6RS: who raised it, or #f/NIL
  kind)		; R6RS: :ERROR or :ASSERTION (an assertion violation)

(defmethod print-object ((e error-object) stream)
  (print-unreadable-object (e stream)
    (format stream "Error ~A~{ ~S~}" (error-object-message e) (error-object-irritants e))))

(defvar *condition-describer* nil
  "If set, a function (object stream) that prints a raised object
readably for humans and returns true, or returns NIL to decline.  (The
R6RS layer describes its conditions.)")

(define-condition uncaught-raise (error)
  ((payload :initarg :payload :reader uncaught-payload))
  (:report (lambda (c stream)
	     (let ((p (uncaught-payload c)))
	       (cond ((and *condition-describer* (funcall *condition-describer* p stream)))
		     ((error-object-p p)
		      (format stream "~A~{ ~S~}" (error-object-message p) (error-object-irritants p)))
		     (t (format stream "Uncaught exception: ~S" p)))))))

(defvar *non-continuable-condition*
  (lambda (obj)
    (make-error-object "handler returned from non-continuable raise" (list obj)))
  "What to raise when a handler returns from a non-continuable RAISE of
OBJ.  (The R6RS layer replaces it with a &non-continuable condition.)")

(defvar *foreign-condition-converter* #'identity
  "Maps a Lisp error caught by WITH-EXCEPTION-HANDLER to the object the
Scheme handler sees.  (The R6RS layer makes R6RS conditions of them.)")

(defun raise-object (obj continuable)
  (if (null *handlers*)
      (error 'uncaught-raise :payload obj)
      (funcall *call-handler* (car *handlers*) (cdr *handlers*) obj continuable)))

(defun call-handler (handler outer obj continuable)
  "Call HANDLER on OBJ with the OUTER handlers installed, for a RAISE (or
RAISE-CONTINUABLE, if CONTINUABLE) of OBJ."
  (let ((value (let ((*handlers* outer)) (funcall handler obj))))
    (if continuable
	value
	(let ((*handlers* outer))
	  (raise-object (funcall *non-continuable-condition* obj) nil)))))

(defun call-with-handler (handler outer thunk)
  "Call THUNK with HANDLER installed in front of the OUTER handlers."
  (let ((*handlers* (cons handler outer)))
    (handler-bind ((error (lambda (c)
			    ;; A Lisp error under this frame goes to *this*
			    ;; frame's handler, with the outer handlers
			    ;; installed, as for a RAISE; falling out of the
			    ;; handler is the same secondary error.
			    (unless (typep c 'uncaught-raise)
			      (let ((*handlers* outer)
				    (obj (funcall *foreign-condition-converter* c)))
				(funcall handler obj)
				(raise-object (funcall *non-continuable-condition* obj) nil))))))
      (funcall thunk))))

(defprim "raise" (obj) (raise-object obj nil))
(defprim "raise-continuable" (obj) (raise-object obj t))

(defprim "error" (message &rest irritants)
  (raise-object (make-error-object message irritants) nil))

(defprim "with-exception-handler" (handler thunk)
  (unless (functionp handler)
    (scheme-error "with-exception-handler: handler is not a procedure: ~S" handler))
  (funcall *call-with-handler* handler *handlers* thunk))

(defprim "error-object?" (x)
  (bool (or (error-object-p x) (typep x 'error))))

(defprim "error-object-message" (x)
  (cond ((error-object-p x)
	 (let ((m (error-object-message x))) (if (stringp m) m (princ-to-string m))))
	((typep x 'condition) (remove #\Newline (princ-to-string x)))
	(t "")))

(defprim "error-object-irritants" (x)
  (if (error-object-p x) (error-object-irritants x) '()))

(defprim "file-error?" (x) (bool (typep x 'file-error)))
(defprim "read-error?" (x) (bool (typep x 'reader-error)))

;;; ------------------------------------------------------------------
;;; Parameters

(defstruct (parameter-state (:constructor make-parameter-state (global converter)))
  global converter)

(defvar *parameter-states* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "parameter procedure -> parameter-state")

;;; A thread can have its parameters' values to itself, as Chez's threads
;;; do (fork-thread): a table of them, a snapshot of its creator's
;;; values when it was made.  Elsewhere a parameter's value is global.

(defvar *thread-parameters* nil
  "The current thread's own parameter values, parameter-state -> value,
or NIL.")

;;; Chez parameterizes any procedure taking no argument or one: (p)
;;; gives its value, (p v) sets it.
(defstruct (procedure-parameter-state (:include parameter-state)
				      (:constructor make-procedure-parameter-state (procedure)))
  procedure)

(defun procedure-parameter-state (p)
  (and (functionp p) (make-procedure-parameter-state p)))

(declaim (inline parameter-state-value))
(defun parameter-state-value (state)
  (when (procedure-parameter-state-p state)
    (return-from parameter-state-value
      (funcall (procedure-parameter-state-procedure state))))
  (let ((table *thread-parameters*))
    (if table
	(multiple-value-bind (value found) (gethash state table)
	  (if found value (parameter-state-global state)))
	(parameter-state-global state))))

(defun (setf parameter-state-value) (value state)
  (when (procedure-parameter-state-p state)
    (funcall (procedure-parameter-state-procedure state) value)
    (return-from parameter-state-value value))
  (let ((table *thread-parameters*))
    (if table
	(setf (gethash state table) value)
	(setf (parameter-state-global state) value))))

(defun thread-parameters-snapshot ()
  "A table of every parameter's current value, for a new thread."
  (let ((table (trivial-garbage:make-weak-hash-table :test 'eq :weakness :key)))
    (maphash (lambda (param state)
	       (declare (ignore param))
	       (setf (gethash state table) (parameter-state-value state)))
	     *parameter-states*)
    table))

(defprim "make-parameter" (init &optional converter)
  (let* ((state (make-parameter-state nil converter))
	 (param (lambda () (parameter-state-value state))))
    (setf (parameter-state-value state)
	  (if converter (qs::with-stack-kept (funcall converter init)) init))
    (setf (gethash param *parameter-states*) state)
    param))

(defvar *port-parameters* '()
  "(procedure . special variable) for the procedures that act as port
parameters: current-input-port and friends, which are host procedures
returning a CL stream variable.  Filled in at boot, when the procedure
objects are known.")

(defvar *call-in-extent* (lambda (establish thunk) (funcall establish thunk))
  "A function of ESTABLISH and THUNK that calls ESTABLISH with a thunk
that calls THUNK; ESTABLISH sets up a dynamic context around the call of
the thunk it's given.  src/continuations.lisp makes this re-establish
the context when a continuation captured in THUNK is re-entered.")

(defun parameterize* (params values thunk)
  ;; current-input-port and friends rebind their CL stream variables;
  ;; other parameters set their values, converted first (R7RS 4.2.6).
  (let ((specials '()) (special-values '()) (states '()) (new '()))
    (loop for p in params for v in values
	  do (let ((port (assoc p *port-parameters*)))
	       (if port
		   (progn (push (cdr port) specials) (push v special-values))
		   (let ((s (or (gethash p *parameter-states*)
				(procedure-parameter-state p)
				(scheme-error "parameterize: not a parameter object: ~S" p))))
		     (push s states)
		     (push (if (parameter-state-converter s)
			       (qs::with-stack-kept (funcall (parameter-state-converter s) v))
			       v)
			   new)))))
    (funcall *call-in-extent*
	     (lambda (inner)
	       (progv specials special-values
		 (let ((old (mapcar #'parameter-state-value states)))
		   (unwind-protect
			(progn (mapc (lambda (s v) (setf (parameter-state-value s) v)) states new)
			       (funcall inner))
		     (mapc (lambda (s v) (setf (parameter-state-value s) v)) states old)))))
	     thunk)))

(defprim "%parameterize" (params values thunk)
  (parameterize* params values thunk))

;;; ------------------------------------------------------------------
;;; Ports and files (the parts that need CL streams)

(defprim "eof-object" () qs:eof-object)
(defprim "current-error-port" () *error-output*)
(defprim "port?" (x) (bool (streamp x)))
(defprim "textual-port?" (x)
  (bool (and (streamp x) (subtypep (stream-element-type x) 'character))))
(defprim "binary-port?" (x)
  (bool (and (streamp x) (not (subtypep (stream-element-type x) 'character)))))
(defprim "input-port-open?" (x) (bool (and (input-stream-p x) (open-stream-p x))))
(defprim "output-port-open?" (x) (bool (and (output-stream-p x) (open-stream-p x))))
(defprim "close-port" (x) (close x) qs:unspecific)
(defprim "call-with-port" (port proc)
  (multiple-value-prog1 (funcall proc port) (close port)))
(defprim "flush-output-port" (&optional (port *standard-output*))
  (finish-output port) qs:unspecific)

(defprim "read-line" (&optional (port *standard-input*))
  (multiple-value-bind (line missing-newline-p) (read-line port nil nil)
    (declare (ignore missing-newline-p))
    (if line (qs::made-string line) qs:eof-object)))

(defprim "read-string" (k &optional (port *standard-input*))
  (let* ((buf (make-string k))
	 (n (read-sequence buf port)))
    (if (and (zerop n) (plusp k)) qs:eof-object (qs::copy-string buf 0 n))))

(defprim "write-shared" (obj &optional (port *standard-output*))
  (funcall qs:*scheme-write-shared* obj port)
  qs:unspecific)
(defprim "write-simple" (obj &optional (port *standard-output*))
  (funcall qs:*scheme-write-simple* obj port)
  qs:unspecific)

(defprim "write-string" (s &optional (port *standard-output*) start end)
  (multiple-value-bind (start end) (range "write-string" (length s) start end)
    (qs::put-string s port start end)
    qs:unspecific))

;; Chez's (and so (chezscheme)'s, the same binding) takes follow?.
(defprim "file-exists?" (name &optional follow?)
  (declare (ignore follow?))
  (bool (qs:file-present-p name)))
(defprim "delete-file" (name) (delete-file (qs:file-pathname name)) qs:unspecific)

;;; ------------------------------------------------------------------
;;; Process context and time

(defprim "exit" (&optional (code 0))
  (uiop:quit (cond ((eq code t) 0) ((eq code qs:false) 1) ((integerp code) code) (t 0))))
(defprim "emergency-exit" (&optional (code 0))
  (uiop:quit (cond ((eq code t) 0) ((eq code qs:false) 1) ((integerp code) code) (t 0))))
(defvar *command-line* nil
  "What COMMAND-LINE returns, when set (the command-line program sets it
to the script name and its arguments); else the process's arguments.")

(defvar *script-file* nil
  "The absolute name of the program the command-line program is running,
for SRFI 193's script-file.")

(defprim "command-line" (&optional (args nil args-p))
  ;; with an argument, as Chez's command-line parameter, set it (so
  ;; parameterize can bind it)
  (if args-p
      (progn (setq *command-line* args) qs:unspecific)
      (or *command-line*
	  (cons "quasischeme" (copy-list (uiop:command-line-arguments))))))
(defprim "get-environment-variable" (name)
  (or (uiop:getenv name) qs:false))
;; No portability library lists the whole environment.
(defun environment-strings ()
  "The process environment as a list of \"NAME=value\" strings."
  #+sbcl (sb-ext:posix-environ)
  #+ecl (ext:environ)
  #+ccl (ccl::get-env-strings)
  #+abcl (loop for (k . v) in (ext:getenv-all) collect (format nil "~A=~A" k v))
  #-(or sbcl ecl ccl abcl) '())

(defprim "get-environment-variables" ()
  (mapcar (lambda (entry)
	    (let ((eq (position #\= entry)))
	      (cons (subseq entry 0 eq) (if eq (subseq entry (1+ eq)) ""))))
	  (environment-strings)))

(defun precise-real-time ()
  "Monotonic time in internal time units.  On Linux, SBCL's
GET-INTERNAL-REAL-TIME reads the kernel's coarse clock, which moves only
every 4 ms or so."
  #+(and sbcl linux)
  (multiple-value-bind (seconds nanoseconds) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (declare (type (unsigned-byte 40) seconds) (type (unsigned-byte 30) nanoseconds))
    (+ (* seconds internal-time-units-per-second)
       (floor nanoseconds #.(floor 1000000000 internal-time-units-per-second))))
  #-(and sbcl linux)
  (get-internal-real-time))

(defprim "current-jiffy" () (precise-real-time))
(defprim "jiffies-per-second" () internal-time-units-per-second)
(defprim "current-second" ()
  ;; Seconds since the Unix epoch, to the microsecond, as an inexact
  ;; number (R7RS asks for TAI; this is POSIX time, as elsewhere)
  #+sbcl (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
	   (+ seconds (/ microseconds 1d6)))
  #-sbcl (float (- (get-universal-time) 2208988800) 1d0))
