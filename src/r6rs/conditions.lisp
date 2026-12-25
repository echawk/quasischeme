; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-R6RS -*-

;;;; (rnrs conditions (6)) and (rnrs exceptions (6)), library report
;;;; chapter 7, plus the i/o condition types of 8.1 and the base library's
;;;; ERROR and ASSERTION-VIOLATION (language report 11.14).
;;;;
;;;; Simple conditions are records whose type descends from &condition;
;;;; a compound condition is a COMPOUND-CONDITION holding a list of them.
;;;; psyntax's (record-type-descriptor &foo) and DEFINE-CONDITION-TYPE
;;;; refer to host globals &foo-rtd and &foo-rcd, defined here.

(in-package "QUASISCHEME-R6RS")

(defstruct (compound-condition (:constructor %make-compound (components)))
  components)

(defmethod print-object ((c compound-condition) stream)
  (print-unreadable-object (c stream)
    (format stream "Condition~{ ~A~}"
	    (mapcar (lambda (s) (scheme-name (rtd-name (record-rtd s))))
		    (compound-condition-components c)))))

(defvar *condition-rtd* nil)

(defun simple-condition-p (x)
  (and (record-p x) *condition-rtd* (rtd-descends-p (record-rtd x) *condition-rtd*)))

(defun condition-p* (x)
  (or (simple-condition-p x) (compound-condition-p x)))

(defun components (c)
  (cond ((compound-condition-p c) (compound-condition-components c))
	((simple-condition-p c) (list c))
	(t '())))

(defprim "condition" (&rest conditions)
  (let ((all (loop for c in conditions
		   do (unless (condition-p* c)
			(qs:scheme-error "condition: not a condition: ~S" c))
		   append (components c))))
    (if (= (length all) 1) (car all) (%make-compound all))))

(defprim "simple-conditions" (c)
  (unless (condition-p* c) (qs:scheme-error "simple-conditions: not a condition: ~S" c))
  (copy-list (components c)))

(defprim "condition?" (x) (bool (condition-p* x)))

(defun condition-predicate* (rtd)
  (lambda (x)
    (bool (some (lambda (s) (rtd-descends-p (record-rtd s) rtd)) (components x)))))

(defprim "condition-predicate" (rtd)
  (check-rtd "condition-predicate" rtd)
  (condition-predicate* rtd))

(defun condition-accessor* (rtd proc)
  (lambda (c)
    (let ((s (find-if (lambda (s) (rtd-descends-p (record-rtd s) rtd)) (components c))))
      (unless s (qs:scheme-error "condition accessor: ~S has no ~A component" c (rtd-name rtd)))
      (funcall proc s))))

(defprim "condition-accessor" (rtd proc)
  (check-rtd "condition-accessor" rtd)
  (condition-accessor* rtd proc))

;;; Standard condition types (7.3, 8.1, 11.3 of the library report).
;;; Each entry: name, parent, fields, constructor, predicate, accessors.

(defvar *condition-types* (make-hash-table :test 'equal)
  "\"&name\" -> rtd")

(defun scheme-sym (string) (qs:intern-scheme-symbol string))

(defun define-condition-type* (name parent fields constructor predicate accessors)
  (let* ((parent-rtd (and parent (gethash parent *condition-types*)))
	 (rtd (funcall (prim "make-record-type-descriptor")
		       (scheme-sym name) (or parent-rtd qs:false) qs:false qs:false qs:false
		       (map 'simple-vector (lambda (f) (list (scheme-sym "immutable") (scheme-sym f)))
			    fields)))
	 (rcd (funcall (prim "make-record-constructor-descriptor") rtd qs:false qs:false)))
    (setf (gethash name *condition-types*) rtd)
    (register-primitive (format nil "~A-rtd" name) rtd)
    (register-primitive (format nil "~A-rcd" name) rcd)
    (when constructor
      ;; All fields, inherited ones first: (make-i/o-encoding-error
      ;; port char), (make-i/o-file-protection-error filename), ...
      (register-primitive constructor (funcall (prim "record-constructor") rcd)))
    (when predicate
      (register-primitive predicate (condition-predicate* rtd)))
    (loop for accessor in accessors
	  for k from 0
	  do (register-primitive accessor
				 (condition-accessor* rtd (funcall (prim "record-accessor") rtd k))))
    rtd))

(defun prim-cell (name)
  (or (assoc name *primitives* :test #'string=)
      (error "no primitive ~A" name)))

(defun prim (name) (cdr (prim-cell name)))

;; Each use looks its name up once: a Lisp error caught by a Scheme handler
;; uses five, of some hundreds
(define-compiler-macro prim (&whole form name)
  (if (stringp name)
      `(let ((cache (load-time-value (list nil))))
	 (cdr (or (car cache) (setf (car cache) (prim-cell ,name)))))
      form))

(defun register-primitive (name value)
  (let ((cell (assoc name *primitives* :test #'string=)))
    (if cell (setf (cdr cell) value)
	(setq *primitives* (nconc *primitives* (list (cons name value)))))))

(defparameter *standard-condition-types*
  '(("&condition" nil () nil nil ())
    ("&message" "&condition" ("message") "make-message-condition" "message-condition?" ("condition-message"))
    ("&warning" "&condition" () "make-warning" "warning?" ())
    ("&serious" "&condition" () "make-serious-condition" "serious-condition?" ())
    ("&error" "&serious" () "make-error" "error?" ())
    ("&violation" "&serious" () "make-violation" "violation?" ())
    ("&assertion" "&violation" () "make-assertion-violation" "assertion-violation?" ())
    ("&irritants" "&condition" ("irritants") "make-irritants-condition" "irritants-condition?" ("condition-irritants"))
    ("&who" "&condition" ("who") "make-who-condition" "who-condition?" ("condition-who"))
    ("&non-continuable" "&violation" () "make-non-continuable-violation" "non-continuable-violation?" ())
    ("&implementation-restriction" "&violation" () "make-implementation-restriction-violation" "implementation-restriction-violation?" ())
    ("&lexical" "&violation" () "make-lexical-violation" "lexical-violation?" ())
    ("&syntax" "&violation" ("form" "subform") "make-syntax-violation" "syntax-violation?" ("syntax-violation-form" "syntax-violation-subform"))
    ("&undefined" "&violation" () "make-undefined-violation" "undefined-violation?" ())
    ;; 8.1 I/O condition types
    ("&i/o" "&error" () "make-i/o-error" "i/o-error?" ())
    ("&i/o-read" "&i/o" () "make-i/o-read-error" "i/o-read-error?" ())
    ("&i/o-write" "&i/o" () "make-i/o-write-error" "i/o-write-error?" ())
    ("&i/o-invalid-position" "&i/o" ("position") "make-i/o-invalid-position-error" "i/o-invalid-position-error?" ("i/o-error-position"))
    ("&i/o-filename" "&i/o" ("filename") "make-i/o-filename-error" "i/o-filename-error?" ("i/o-error-filename"))
    ("&i/o-file-protection" "&i/o-filename" () "make-i/o-file-protection-error" "i/o-file-protection-error?" ())
    ("&i/o-file-is-read-only" "&i/o-file-protection" () "make-i/o-file-is-read-only-error" "i/o-file-is-read-only-error?" ())
    ("&i/o-file-already-exists" "&i/o-filename" () "make-i/o-file-already-exists-error" "i/o-file-already-exists-error?" ())
    ("&i/o-file-does-not-exist" "&i/o-filename" () "make-i/o-file-does-not-exist-error" "i/o-file-does-not-exist-error?" ())
    ("&i/o-port" "&i/o" ("port") "make-i/o-port-error" "i/o-port-error?" ("i/o-error-port"))
    ("&i/o-decoding" "&i/o-port" () "make-i/o-decoding-error" "i/o-decoding-error?" ())
    ("&i/o-encoding" "&i/o-port" ("char") "make-i/o-encoding-error" "i/o-encoding-error?" ("i/o-encoding-error-char"))
    ;; 11.3 (rnrs arithmetic flonums)
    ("&no-infinities" "&implementation-restriction" () "make-no-infinities-violation" "no-infinities-violation?" ())
    ("&no-nans" "&implementation-restriction" () "make-no-nans-violation" "no-nans-violation?" ())))

(defun install-condition-types ()
  (clrhash *condition-types*)
  (dolist (spec *standard-condition-types*)
    (apply #'define-condition-type* spec))
  (setq *condition-rtd* (gethash "&condition" *condition-types*)))

;;; ------------------------------------------------------------------
;;; Raising (rnrs exceptions; language report 11.14)

(defun make-standard-condition (kind who message irritants)
  (apply (prim "condition")
	 (append (list (funcall (prim kind)))
		 (if (and who (not (eq who qs:false)))
		     (list (funcall (prim "make-who-condition") who))
		     '())
		 (list (funcall (prim "make-message-condition") message)
		       (funcall (prim "make-irritants-condition") irritants)))))

(defvar *own-violations* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "The conditions that Quasischeme's own procedures raise, not the
program's: Chez mode words them as Chez does (src/chez/host.lisp).")

(defun r6rs-assertion-violation (who message &rest irritants)
  (let ((c (make-standard-condition "make-assertion-violation" who message irritants)))
    (setf (gethash c *own-violations*) t)
    (qs-r7rs:raise-object c nil)))

(defprim "error" (who &optional (message "" message-p) &rest irritants)
  ;; Tolerate a lone argument, which some of psyntax's own calls pass.
  (if message-p
      (qs-r7rs:raise-object (make-standard-condition "make-error" who message irritants) nil)
      (qs-r7rs:raise-object (make-standard-condition "make-error" qs:false who '()) nil)))

(defprim "assertion-violation" (who message &rest irritants)
  (qs-r7rs:raise-object (make-standard-condition "make-assertion-violation" who message irritants) nil))

(defun syntax-object-p (x)
  "Whether X is one of psyntax's syntax objects (see compat.ss)."
  (and (record-p x) (rtd-uid (record-rtd x))
       (string= (qs:scheme-symbol-name (rtd-uid (record-rtd x))) "psyntax-record-stx")))

(defun form-name (form)
  "Who a syntax violation is by when its WHO is #f (11.18): FORM if it's
an identifier, or the identifier in its car."
  (flet ((datum (x) (ignore-errors (funcall (r6rs-global "psyntax:syntax->datum") x))))
    (let ((datum (datum form)))
      (cond ((and (syntax-object-p form) (qs:scheme-symbol-p datum)) datum)
	    ((and (consp datum) (qs:scheme-symbol-p (car datum))
		  (or (syntax-object-p form) (and (consp form) (syntax-object-p (car form)))))
	     (car datum))
	    (t qs:false)))))

(defprim "syntax-violation" (who message form &optional (subform qs:false))
  (when (eq who qs:false) (setq who (form-name form)))
  (qs-r7rs:raise-object
   (funcall (prim "condition")
	    (funcall (prim "make-syntax-violation") form subform)
	    (if (eq who qs:false)
		(funcall (prim "make-message-condition") message)
		(funcall (prim "condition")
			 (funcall (prim "make-who-condition") who)
			 (funcall (prim "make-message-condition") message))))
   nil))

(defvar *foreign-originals* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "R6RS condition made by FOREIGN-CONDITION -> the Lisp condition it
stands for, which it is again when passed back to Lisp (src/interop.lisp).")

(defun foreign-original (c)
  "The Lisp condition the R6RS condition C stands for, or NIL."
  (values (gethash c *foreign-originals*)))

(defun foreign-condition (c)
  "An R6RS condition standing for the Lisp condition C, so handlers in
Scheme see something CONDITION? and MESSAGE-CONDITION? are true of."
  (multiple-value-bind (message irritants) (foreign-condition-message c)
    (let ((condition
	    (apply (prim "condition")
		   (append
		    (typecase c
		      (file-error
		       (list (funcall (prim "make-i/o-filename-error")
				      (namestring (or (file-error-pathname c) "")))))
		      (reader-error (list (funcall (prim "make-lexical-violation"))))
		      ((or undefined-function unbound-variable)
		       (if (unbound-source-name c)
			   (list (funcall (prim "make-undefined-violation")))
			   (list (funcall (prim "make-assertion-violation")))))
		      (t (list (funcall (prim "make-assertion-violation")))))
		    ;; car's, vector-ref's, ...: who checked (qs:condition-who)
		    (let ((who (qs:condition-who c)))
		      (and who (list (funcall (prim "make-who-condition") (qs:intern-scheme-symbol who)))))
		    (list (funcall (prim "make-message-condition") message)
			  (funcall (prim "make-irritants-condition") irritants))))))
      (setf (gethash condition *foreign-originals*) c)
      condition)))

(defun unbound-source-name (c)
  "For an undefined-function or unbound-variable condition C on a global
that psyntax named with a gensym: the name the program gave it, else NIL."
  (let ((loc (cell-error-name c)))
    (and (symbolp loc)
	 (let ((scheme (find-symbol (symbol-name loc) "SCHEME")))
	   (and scheme (get scheme :source-name))))))

(defun expects-function-p (type)
  "Whether a type error expecting TYPE is one of applying a non-procedure.
ECL's SUBTYPEP doesn't return on its recursive SI::PROPER-LIST (APPLY's
type), so there only a compound type is asked about."
  #+sbcl (subtypep 'function type)
  #-sbcl (if (symbolp type)
	     (member type '(function compiled-function))
	     (subtypep 'function type)))

(defparameter *type-error-messages*
  '((cons . "not a pair") (list . "not a pair") (simple-vector . "not a vector")
    (simple-string . "not a string") (string . "not a string") (vector . "not a vector")
    ((integer 0) . "not an exact nonnegative integer") (integer . "not an exact integer")
    (rational . "not a rational number") (double-float . "not a flonum") (real . "not a real number")
    (number . "not a number") (character . "not a character") (symbol . "not a symbol")
    (sequence . "not a list or vector") (hash-table . "not a hash table") (stream . "not a port"))
  "A Lisp type error's message by the type it expected: the first whose
type contains it.")

(defun type-error-message (expected)
  ;; ECL's APPLY reports this recursive type. Asking SUBTYPEP about it
  ;; can overflow while converting the error for a Scheme handler.
  #+ecl
  (when (eq expected 'si::proper-list)
    (return-from type-error-message "not a proper list"))
  (cdr (assoc-if (lambda (type) (ignore-errors (subtypep expected type))) *type-error-messages*)))

(defun condition-text (c)
  "C's report on one line: its lines joined by a space."
  (let ((text (let ((*print-circle* t)) (princ-to-string c))))
    (with-output-to-string (s)
      (let ((space nil))
	(loop for ch across (string-trim '(#\Space #\Newline) text)
	      do (if (member ch '(#\Space #\Newline #\Tab))
		     (setq space t)
		     (progn (when space (write-char #\Space s) (setq space nil))
			    (write-char ch s))))))))

(defun foreign-condition-message (c)
  "The message and irritants a Scheme handler sees for Lisp condition C.
Applying a non-procedure shows up in Lisp as calling an undefined
function (#f is a symbol) or as a type error expecting a function."
  (flet ((plain () (values (condition-text c) '())))
    (typecase c
      ((or undefined-function unbound-variable)
       (if (eq (cell-error-name c) qs:false)
	   (values "attempt to apply non-procedure" (list qs:false))
	   (let ((name (unbound-source-name c)))
	     (if name
		 (values (format nil "variable ~a is not bound" name) '())
		 (plain)))))
      #+sbcl
      (sb-int:invalid-array-index-error
       (values "index out of range" (list (type-error-datum c) (sb-kernel::invalid-array-index-error-array c))))
      #+sbcl
      (sb-kernel:bounding-indices-bad-error
       (let ((bounds (type-error-datum c)))
	 (values "start and end out of range"
		 (append (if (consp bounds) (list (car bounds) (cdr bounds)) '())
			 (list (sb-kernel::bounding-indices-bad-object c))))))
      #+sbcl
      (sb-kernel:index-too-large-error
       (values "index out of range" (list (type-error-datum c))))
      (type-error
       (let ((expected (type-error-expected-type c)))
	 (cond ((expects-function-p expected)
		(values "attempt to apply non-procedure" (list (type-error-datum c))))
	       ;; car/cdr of a non-pair (builtin.scm checks with (the cons x))
	       ((type-error-message expected)
		(values (type-error-message expected) (list (type-error-datum c))))
	       (t (plain)))))
      (division-by-zero
       (values "division by zero" (ignore-errors (arithmetic-error-operands c))))
      ;; THROW to a dead tag: see QS:CALL-WITH-ESCAPE
      (control-error
       (values "continuation invoked after its extent ended (continuations are escape-only)" '()))
      (program-error
       ;; SBCL's "F called with invalid number of arguments: N"
       (let* ((text (condition-text c))
	      (at (search "invalid number of arguments: " text)))
	 (if at
	     (values "wrong number of arguments"
		     (list (or (ignore-errors (parse-integer text :start (+ at 29) :junk-allowed t))
			       (subseq text (+ at 29)))))
	     (plain))))
      (t (plain)))))

(defun describe-condition (c stream)
  "Print condition C the way a REPL reports an uncaught one:
  error in WHO: MESSAGE IRRITANT ...   [&type ...]"
  (when (condition-p* c)
    (let ((*print-circle* t)
	  (who (component-of c "&who"))
	  (message (component-of c "&message"))
	  (irritants (component-of c "&irritants"))
	  (syntax (component-of c "&syntax")))
      (format stream "~:[~;~:*~A: ~]~A~{ ~S~}~@[~%  in form: ~S~]~%  [~{~A~^ ~}]"
	      (and who (let ((w (record-field who 0)))
			 (if (symbolp w) (qs:scheme-symbol-name w) w)))
	      (if message (record-field message 0) "")
	      (if irritants (record-field irritants 0) '())
	      (and syntax (let ((form (record-field syntax 0)))
			    (or (ignore-errors (funcall (r6rs-global "psyntax:syntax->datum") form))
				form)))
	      (mapcar (lambda (s) (qs:scheme-symbol-name (rtd-name (record-rtd s)))) (components c))))
    t))

(defun install-exception-hooks ()
  (setq qs-r7rs:*condition-describer* #'describe-condition)
  (setq qs-r7rs:*foreign-condition-converter* #'foreign-condition
	qs-r7rs:*non-continuable-condition*
	(lambda (obj)
	  (funcall (prim "condition")
		   (funcall (prim "make-non-continuable-violation"))
		   (funcall (prim "make-message-condition") "handler returned from non-continuable raise")
		   (funcall (prim "make-irritants-condition") (list obj))))))

;;; R7RS's views of the same objects (R7RS 6.11), so R7RS code running
;;; in the R6RS host sees one exception model.

(defprim "error-object?" (x) (bool (condition-p* x)))
(defun component-of (x type)
  (let ((rtd (gethash type *condition-types*)))
    (find-if (lambda (s) (rtd-descends-p (record-rtd s) rtd)) (components x))))

(defprim "error-object-message" (x)
  (let ((s (component-of x "&message")))
    (if s (record-field s 0) "")))
(defprim "error-object-irritants" (x)
  (let ((s (component-of x "&irritants")))
    (if s (record-field s 0) '())))
(defprim "file-error?" (x) (bool (and (component-of x "&i/o-filename") t)))
(defprim "read-error?" (x)
  (bool (and (or (component-of x "&lexical") (component-of x "&i/o-read")) t)))

(install-condition-types)
