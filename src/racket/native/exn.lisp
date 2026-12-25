; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-RACKET -*-

;;;; Racket's exceptions, natively: the exn struct types of #%kernel,
;;;; the uncaught-exception handler, and Lisp errors as Racket
;;;; exceptions.
;;;;
;;;; The exn types are structs made by make-struct-type (structs.lisp);
;;;; each is #%kernel's struct:NAME, its constructor NAME, its predicate
;;;; NAME? and its own fields' accessors NAME-FIELD.
;;;;
;;;; A Lisp error -- a host primitive's (car of a non-pair), or
;;;; RACKET-ERROR's -- becomes a Racket exception where it's signalled:
;;;; WITH-RACKET-ERRORS's handler raises an exn:fail (exn:fail:contract
;;;; for a contract violation or a type error, ...:divide-by-zero for
;;;; division by zero) with Racket's raise, so that with-handlers sees
;;;; it.  Racket's messages are "who: message".

(in-package "QUASISCHEME-RACKET")

(defparameter *exn-types*
  '(("exn" nil ("message" "continuation-marks"))
    ("exn:fail" "exn" ())
    ("exn:fail:contract" "exn:fail" ())
    ("exn:fail:contract:arity" "exn:fail:contract" ())
    ("exn:fail:contract:divide-by-zero" "exn:fail:contract" ())
    ("exn:fail:contract:non-fixnum-result" "exn:fail:contract" ())
    ("exn:fail:contract:continuation" "exn:fail:contract" ())
    ("exn:fail:contract:variable" "exn:fail:contract" ("id"))
    ("exn:fail:read" "exn:fail" ("srclocs"))
    ("exn:fail:read:eof" "exn:fail:read" ())
    ("exn:fail:read:non-char" "exn:fail:read" ())
    ("exn:fail:filesystem" "exn:fail" ())
    ("exn:fail:filesystem:exists" "exn:fail:filesystem" ())
    ("exn:fail:filesystem:version" "exn:fail:filesystem" ())
    ("exn:fail:filesystem:errno" "exn:fail:filesystem" ("errno"))
    ("exn:fail:network" "exn:fail" ())
    ("exn:fail:network:errno" "exn:fail:network" ("errno"))
    ("exn:fail:out-of-memory" "exn:fail" ())
    ("exn:fail:unsupported" "exn:fail" ())
    ("exn:fail:user" "exn:fail" ())
    ("exn:break" "exn" ("continuation"))
    ("exn:break:hang-up" "exn:break" ())
    ("exn:break:terminate" "exn:break" ()))
  "#%kernel's exn types: name, parent, own fields.")

(defvar *exn-struct-types* (make-hash-table :test 'equal) "Name -> struct type.")
(defvar *exn-constructors* (make-hash-table :test 'equal) "Name -> constructor.")

(defun make-struct-type* (&rest args)
  (apply (native-function (gethash "make-struct-type" *natives*)) args))

(defun define-exn-types ()
  (loop for (name parent fields) in *exn-types*
	do (multiple-value-bind (type constructor predicate accessor)
	       (make-struct-type* (rsym name) (if parent (gethash parent *exn-struct-types*) qs:false)
				  (length fields) 0 qs:false '() qs:false qs:false
				  (loop for i below (length fields) collect i))
	     (setf (gethash name *exn-struct-types*) type
		   (gethash name *exn-constructors*) constructor)
	     (define-primitive "#%kernel" (format nil "struct:~A" name) type)
	     (define-primitive "#%kernel" name constructor)
	     (define-primitive "#%kernel" (format nil "~A?" name) predicate)
	     (loop for field in fields
		   for i from 0
		   do (define-primitive "#%kernel" (format nil "~A-~A" name field)
			(let ((i i)) (lambda (x) (funcall accessor x i))))))))

(define-exn-types)

(defun make-exn (type message &rest more-fields)
  "An exn of TYPE (its name, as \"exn:fail\"), with the current marks."
  (apply (gethash type *exn-constructors*)
	 (coerce message 'simple-string)
	 (qs-r6rs::make-mark-set (current-marks))
	 more-fields))

(defun exn-message (exn)
  (struct-field exn 0))

(defun exn-p (x)
  (and (struct-instance-p x) (subtype-p (struct-of-type x) (gethash "exn" *exn-struct-types*))))

;;; ------------------------------------------------------------------
;;; Uncaught exceptions
;;;
;;; As in rumble's: the uncaught-exception handler gives the message to
;;; the error display handler (which writes it to the error port, with
;;; the exception's source locations), then calls the error escape
;;; handler (which aborts to the default prompt).  Both are parameters
;;; (handlers.lisp has the other error parameters).

(defvar *uncaught* nil "Whether an exception went uncaught (the exit status).")

(defun exn-of-type-p (v type)
  "Whether V is an exn of the exn type named TYPE (or one of its subtypes)."
  (and (exn-p v) (subtype-p (struct-of-type v) (gethash type *exn-struct-types*))))

(defun default-error-display-handler (message v)
  "Racket's: MESSAGE on the error port, then where the exception came
from, if it says (there is no context to show: no traces of the calls)."
  (let ((out (current-port :error)))
    (port-write-string message out)
    (when (and (exn-p v) (not (exn-of-type-p v "exn:fail:user")))
      (port-write-string (error-display-locations v) out))
    (port-write-string (string #\Newline) out)
    *void*))

(defun default-error-escape-handler ()
  "Racket's: abort to the default prompt."
  (qsx::abort-to-prompt *default-prompt-tag* (lambda () *void*)))

(defvar *error-display-handler* (make-parameter* #'default-error-display-handler))
(defvar *error-escape-handler* (make-parameter* #'default-error-escape-handler))

(defun default-uncaught-exception-handler (v)
  "Racket's: the message (or the value, written) to the error display
handler, then the error escape handler."
  (setq *uncaught* t)
  (finish-output *standard-output*)
  (let ((message (if (exn-p v)
		     (exn-message v)
		     (concatenate 'string "uncaught exception: " (error-value->string v)))))
    (funcall (funcall *error-display-handler*) message v))
  (finish-output *error-output*)
  (funcall (funcall *error-escape-handler*))
  ;; in case the escape handler doesn't escape
  (default-error-escape-handler))

(setq *uncaught-exception-handler* #'default-uncaught-exception-handler)

(defvar *uncaught-exception-handler-parameter*
  (make-parameter* #'default-uncaught-exception-handler))

(define-primitive "#%kernel" "uncaught-exception-handler" *uncaught-exception-handler-parameter*)

(setq *uncaught-exception-handler*
      (lambda (v) (funcall (funcall *uncaught-exception-handler-parameter*) v)))

(defun error-message-from (first rest)
  "The message of (error FIRST REST ...) and raise-user-error: (error
sym), (error sym format v ...) or (error string v ...)."
  (cond ((racket-symbol-p first)
	 (cond ((null rest) (format nil "error: ~A" (rname first)))
	       ((stringp (car rest))
		(format nil "~A: ~A" (rname first) (apply #'racket-format (car rest) (cdr rest))))
	       (t (arg-error "error" "string?" (car rest)))))
	((stringp first)
	 (with-output-to-string (s)
	   (write-string first s)
	   (dolist (v rest)
	     (write-char #\Space s)
	     (write-string (error-value->string v) s))))
	(t (arg-error "error" "(or/c symbol? string?)" first))))

(defnative "error" (first &rest rest) ()
  (do-raise (make-exn "exn:fail" (error-message-from first rest))))

(defun checked-format (who control args)
  "CONTROL formatted with ARGS for WHO (format, printf, ...): Racket's
checks of the pattern string and of the number of arguments first."
  (unless (stringp control) (contract-error who "string?" control))
  (let ((needed 0)
	(shown (lambda ()
		 (if args
		     (format nil "; arguments were:~{ ~A~}" (mapcar #'error-value->string args))
		     ""))))
    (loop with i = 0 while (< i (length control))
	  do (if (char/= (char control i) #\~)
		 (incf i)
		 (let ((d (and (< (1+ i) (length control)) (char control (1+ i)))))
		   (when (and d (char= d #\.) (< (+ i 2) (length control))) (incf i) (setq d (char control (1+ i))))
		   (cond ((null d)
			  (racket-error who "ill-formed pattern string~%  explanation: cannot end in `~~`~A" (funcall shown)))
			 ((find d "aAsSvVeEcCbBoOxX") (incf needed))
			 ((find d "n%~") nil)
			 ((member d '(#\Space #\Tab #\Newline #\Return #\Page))
			  ;; ~ and whitespace: skips it, and the whitespace after
			  (loop while (and (< (+ i 2) (length control)) (member (char control (+ i 2)) '(#\Space #\Tab #\Newline #\Return #\Page)))
				do (incf i)))
			 (t (racket-error who "ill-formed pattern string~%  explanation: tag `~~~A` not allowed~A"
					  d (funcall shown))))
		   (incf i 2))))
    (unless (= needed (length args))
      (racket-error who "format string requires ~D arguments, given ~D~A" needed (length args)
		    (if args (funcall shown) "")))
    (apply #'racket-format control args)))

(defun write-fixnum (n out)
  "N's decimal digits to OUT."
  (declare (fixnum n))
  (if (zerop n)
      (write-char #\0 out)
      (let ((digits (make-string 21)) (i 21) (m (abs n)))
	(declare (dynamic-extent digits) (fixnum i) (type (integer 0) m))
	(loop while (> m 0)
	      do (multiple-value-bind (q r) (floor m 10)
		   (setf (schar digits (decf i)) (code-char (+ 48 r)) m q)))
	(when (< n 0) (write-char #\- out))
	(write-string digits out :start i))))

(defun racket-format (control &rest args)
  "Racket's format directives: ~a ~s ~v ~e ~% ~n ~~."
  (with-output-to-string (out)
    (loop with i = 0
	  while (< i (length control))
	  do (let ((c (char control i)))
	       (if (and (char= c #\~) (< (1+ i) (length control)))
		   (let ((d (char-downcase (char control (1+ i)))))
		     ;; ~.a ~.s ~.v: truncated to error-print-width in Racket;
		     ;; whole here
		     (when (and (char= d #\.) (< (+ i 2) (length control)))
		       (incf i)
		       (setq d (char-downcase (char control (1+ i)))))
		     (case d
		       ;; Racket's printer (printer.lisp): ~v prints as print does
		       ;; a string or fixnum as itself, without the printer's
		       ;; walk for cycles and shared structure
		       ((#\a) (let ((v (pop args)))
				(typecase v
				  (string (write-string v out))
				  (fixnum (write-fixnum v out))
				  (t (print-value v out :display)))))
		       ((#\s) (let ((v (pop args)))
				(if (typep v 'fixnum) (write-fixnum v out) (print-value v out :write))))
		       ((#\e) (write-string (error-value->string (pop args)) out))
		       ((#\v) (print-quoted (pop args) out))
		       ((#\c) (write-char (pop args) out))
		       ((#\b) (write (pop args) :stream out :base 2 :radix nil))
		       ((#\o) (write (pop args) :stream out :base 8 :radix nil))
		       ((#\x) (write-string (string-downcase (write-to-string (pop args) :base 16 :radix nil)) out))
		       ((#\% #\n) (terpri out))
		       (#\~ (write-char #\~ out))
		       (t (write-char c out) (write-char d out)))
		     (incf i 2))
		   (progn (write-char c out) (incf i)))))))

;;; ------------------------------------------------------------------
;;; Lisp errors as Racket exceptions

(defun racket-type-name (type)
  "The Racket predicate for Lisp type TYPE, as Racket's messages name it."
  (let ((name (cond ((member type '(cons list)) "pair?")
		    ((member type '(number real)) "number?")
		    ((member type '(integer fixnum)) "exact-integer?")
		    ((member type '(float double-float)) "flonum?")
		    ((member type '(string simple-string)) "string?")
		    ((member type '(character)) "char?")
		    ((member type '(symbol)) "symbol?")
		    ((member type '(function)) "procedure?")
		    ((member type '(vector simple-vector)) "vector?")
		    ((equal type '(simple-array (unsigned-byte 8) (*))) "bytes?"))))
    (or name (string-downcase (princ-to-string type)))))

(defparameter *two-argument-arithmetic*
  #+sbcl '((sb-kernel:two-arg-+ . "+") (sb-kernel:two-arg-- . "-") (sb-kernel:two-arg-* . "*")
	   (sb-kernel:two-arg-/ . "/") (sb-kernel:two-arg-< . "<") (sb-kernel:two-arg-> . ">")
	   (sb-kernel:two-arg-= . "="))
  #-sbcl '())

(defun arithmetic-who (e)
  "The name of the arithmetic primitive that signalled type error E, which
is being handled, if one did: inline code calls the host's, whose errors
name nothing, so it's told from the calls in progress."
  #-sbcl (progn e nil)
  #+sbcl
  (when (and (typep e 'type-error) (not (typep e 'sb-int:invalid-array-index-error)))
    (let ((n 0))
      (block nil
	(sb-debug:map-backtrace
	 (lambda (frame)
	   (let ((who (assoc (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)) *two-argument-arithmetic*)))
	     (when who (return (cdr who)))
	     (when (> (incf n) 30) (return nil)))))
	nil))))

(defun lisp-error-exn (e)
  ;; "car: ...": the procedure whose inline check failed (qs:condition-who)
  (let ((exn (lisp-error-exn-1 e)) (who (or (qs:condition-who e) (arithmetic-who e))))
    (setf (struct-field exn 0) (adjusted-text who (exn-message exn)))
    exn))

(defun adjusted-text (who message)
  "\"WHO: MESSAGE\", or MESSAGE as it is if WHO is NIL, by way of the
program's error-message adjusters if it has any: they are given WHO, or
the name MESSAGE begins with, and the contract it says was expected."
  (let ((realm (symbol-value '*primitive-realm*))
	(colon (and (null who) (search ": " message :end2 (or (position #\Newline message) (length message))))))
    (cond ((null (adjuster-procedures)) (if who (concatenate 'string who ": " message) message))
	  ((or who (and colon (not (find #\Space message :end colon))))
	   (let* ((text (if who message (subseq message (+ colon 2))))
		  (expected (search (format nil "~%  expected: ") text))
		  (start (and expected (+ expected 13)))
		  (end (and expected (or (position #\Newline text :start start) (length text)))))
	     (adjusted-message (rsym (or who (subseq message 0 colon))) realm
			       (if expected
				   (concatenate 'string (subseq text 0 start)
						(adjusted-contract (subseq text start end) realm)
						(subseq text end))
				   text)
			       realm)))
	  (t message))))

(defparameter *assertion-predicates*
  '(("not a flonum" . "flonum?") ("not a fixnum" . "fixnum?") ("not an exact integer" . "exact-integer?")
    ("not an flvector" . "flvector?") ("not a bytevector" . "bytes?") ("not a string" . "string?")
    ("not a real number" . "real?") ("not a procedure" . "procedure?"))
  "What the host says of a wrong argument -> the predicate Racket names.")

(defun racket-name-of-host (name)
  "Racket's name for the host procedure NAME (*HOST-ALIASES*): bytes-ref
for bytevector-u8-ref."
  (or (loop for (instance . pairs) in (symbol-value '*host-aliases*)
	    for alias = (and (string/= instance "#%unsafe") (rassoc name pairs :test #'string=))
	    when alias return (car alias))
      name))

(defun assertion-exn (c)
  "The exn:fail:contract for C, an R6RS assertion violation a host
primitive raised; NIL if C is anything else."
  (flet ((is (predicate) (truthy (funcall (qsx:host-ref predicate) c)))
	 (field (accessor) (funcall (qsx:host-ref accessor) c)))
    (when (is "assertion-violation?")
      (let* ((who (and (is "who-condition?") (field "condition-who")))
	     (who (typecase who
		    (string who)
		    (symbol (and (not (eq who qs:false)) (rname who)))))
	     (message (if (is "message-condition?") (field "condition-message") "assertion violation"))
	     (irritants (if (is "irritants-condition?") (field "condition-irritants") '()))
	     (expected (cdr (assoc message *assertion-predicates* :test #'equal))))
	(make-exn "exn:fail:contract"
		  (format nil "~@[~A: ~]~A" (and who (racket-name-of-host who))
			  (cond ((and expected irritants)
				 (format nil "contract violation~%  expected: ~A~%  given: ~A"
					 expected (error-value->string (first irritants))))
				((and irritants (member message '("invalid index" "index out of range") :test #'equal))
				 (format nil "index is out of range~%  index: ~A" (error-value->string (first irritants))))
				(t (format nil "~A~{~%  ~A~}" message (mapcar #'error-value->string irritants))))))))))

(defun refusing-procedure ()
  "The procedure that an error being signalled says was called with the
wrong number of arguments: its name, and a line on how many it takes."
  (let ((n 0))
    (block nil
      #+sbcl
      (sb-debug:map-backtrace
       (lambda (frame)
	 (let ((d (sb-di:frame-debug-fun frame)))
	   (when (eq (sb-di:debug-fun-kind d) :external)
	     (let* ((f (ignore-errors (sb-di:debug-fun-fun d)))
		    (name (and (functionp f) (object-name-of f)))
		    (mask (and (functionp f) (ignore-errors (arity-mask f)))))
	       (return (values (if (racket-symbol-p name) (rname name) "#<procedure>")
			       (if mask (expected-arity-string (mask->arity mask)) "")))))
	   (when (> (incf n) 30) (return (values "#<procedure>" ""))))))
      (values "#<procedure>" ""))))

(defun lisp-error-exn-1 (e)
  (typecase e
    (racket-error (make-exn (or (racket-error-type e) "exn:fail:contract") (princ-to-string e)))
    ;; SBCL's: a function called with the wrong number of arguments
    (sb-int:simple-program-error
     (if (search "invalid number of arguments" (princ-to-string e))
	 (multiple-value-bind (name expected) (refusing-procedure)
	   (make-exn "exn:fail:contract:arity"
		     (format nil "~A: arity mismatch;~% the expected number of arguments does not match the given number~%~A~@[  given: ~A~]"
			     name expected (car (last (simple-condition-format-arguments e))))))
	 (make-exn "exn:fail" (princ-to-string e))))
    ;; Racket's own full continuations don't end: it's an escape's
    (qsx::continuation-not-reentrant
     (make-exn "exn:fail:contract:continuation"
	       "continuation application: attempt to jump into an escape continuation"))
    (division-by-zero (make-exn "exn:fail:contract:divide-by-zero" "/: division by zero"))
    (sb-int:invalid-array-index-error
     (let* ((array (sb-kernel::invalid-array-index-error-array e))
	    (kind (typecase array (string "string") ((array (unsigned-byte 8) (*)) "bytes") (t "vector")))
	    (shown (error-value->string array)))
       (make-exn "exn:fail:contract"
		 (if (zerop (length array))
		     (format nil "index is out of range for empty ~A~%  index: ~A~%  ~A: ~A"
			     kind (type-error-datum e) kind shown)
		     (format nil "index is out of range~%  index: ~A~%  valid range: [0, ~D]~%  ~A: ~A"
			     (type-error-datum e) (1- (length array)) kind shown)))))
    ;; a host primitive's own check of its arguments (fl+ of a fixnum)
    (qs-r7rs::uncaught-raise
     (or (assertion-exn (qs-r7rs::uncaught-payload e)) (make-exn "exn:fail" (princ-to-string e))))
    (type-error (make-exn "exn:fail:contract"
			  (if (equal (type-error-expected-type e) '(or function symbol))
			      (format nil "application: not a procedure;~% expected a procedure that can be applied to arguments~%  given: ~A"
				      (error-value->string (type-error-datum e)))
			  (format nil "contract violation~%  expected: ~A~%  given: ~A"
				  (racket-type-name (type-error-expected-type e))
				  ;; as Racket prints it: 'a, "s"
				  (error-value->string (type-error-datum e))))))
    (t (make-exn "exn:fail" (princ-to-string e)))))

(defun note-lisp-error (e)
  "With QUASISCHEME_RACKET_BACKTRACE set, Lisp error E and where it was
signalled, on the error output: for finding what a Racket program ran
into that isn't written yet."
  (when (uiop:getenv "QUASISCHEME_RACKET_BACKTRACE")
    (format *error-output* "~&;; Lisp error: ~A~%" e)
    (let ((*print-length* 5) (*print-level* 3))
      (sb-debug:print-backtrace :count 25 :stream *error-output*))))

(defmacro with-racket-errors (&body body)
  "BODY, its Lisp errors raised as Racket exceptions."
  `(handler-bind ((error (lambda (e)
			   (note-lisp-error e)
			   (unless (typep e 'not-yet)
			     (do-raise (lisp-error-exn e))))))
     ,@body))
