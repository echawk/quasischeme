; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-RACKET -*-

;;;; The simple primitives: Racket names for host procedures (unsafe-car
;;;; is car here; fx= is fx=?), constants, and small natives -- numbers,
;;;; characters, strings and bytes, symbols and keywords, boxes, weak
;;;; boxes, srclocs, printing with format, argument errors, inspectors
;;;; and system-type.  The order here is the expander's: what it uses
;;;; most (tests/racket/coverage.lisp --expander) first.

(in-package "QUASISCHEME-RACKET")

;;; ------------------------------------------------------------------
;;; Host procedures under Racket's names
;;;
;;; The compiler calls the host's procedure for these, as for
;;; *HOST-SHARED*'s, so the translator can open-code them.  An unsafe
;;; operation is the safe one: the host checks, which is allowed.

(defparameter *host-aliases*
  '(("#%unsafe" ("unsafe-car" . "car") ("unsafe-cdr" . "cdr") ("unsafe-cons-list" . "cons")
     ("unsafe-fxand" . "fxand") ("unsafe-fxior" . "fxior") ("unsafe-fxxor" . "fxxor")
     ("unsafe-fxnot" . "fxnot")
     ("unsafe-fxlshift" . "fxarithmetic-shift-left") ("unsafe-fxrshift" . "fxarithmetic-shift-right")
     ("unsafe-fxquotient" . "quotient") ("unsafe-fxremainder" . "remainder")
     ("unsafe-fxmodulo" . "modulo")
     ("unsafe-fl+" . "fl+") ("unsafe-fl-" . "fl-") ("unsafe-fl*" . "fl*") ("unsafe-fl/" . "fl/")
     ("unsafe-flabs" . "flabs") ("unsafe-flsqrt" . "flsqrt") ("unsafe-fx->fl" . "fixnum->flonum")
     ("unsafe-flmin" . "flmin") ("unsafe-flmax" . "flmax")
     ("unsafe-flvector-length" . "chez:flvector-length")
     ("unsafe-flvector-ref" . "chez:flvector-ref") ("unsafe-flvector-set!" . "chez:flvector-set!")
     ("unsafe-vector-ref" . "vector-ref") ("unsafe-vector-set!" . "vector-set!")
     ("unsafe-vector-length" . "vector-length") ("unsafe-vector*-ref" . "vector-ref")
     ("unsafe-vector*-set!" . "vector-set!") ("unsafe-vector*-length" . "vector-length")
     ("unsafe-string-ref" . "string-ref") ("unsafe-string-set!" . "string-set!")
     ("unsafe-string-length" . "string-length")
     ("unsafe-bytes-ref" . "bytevector-u8-ref") ("unsafe-bytes-set!" . "bytevector-u8-set!")
     ("unsafe-bytes-length" . "bytevector-length")
     ("unsafe-set-immutable-car!" . "set-car!") ("unsafe-set-immutable-cdr!" . "set-cdr!"))
    ("#%kernel" ("list*" . "cons*") ("vector*-ref" . "vector-ref") ("vector*-set!" . "vector-set!")
     ("vector*-length" . "vector-length")
     ("bytes?" . "bytevector?") ("bytes-length" . "bytevector-length")
     ("bytes-ref" . "bytevector-u8-ref") ("bytes-set!" . "bytevector-u8-set!")
     ("make-bytes" . "make-bytevector")
     ("bytes-append" . "bytevector-append")
     ("bytes-fill!" . "bytevector-fill!")
     ("eof-object?" . "eof-object?") ("char<=?" . "char<=?") ("char>=?" . "char>=?")
     ("exact-integer?" . "exact-integer?") ("arithmetic-shift" . "bitwise-arithmetic-shift")
     ("bitwise-and" . "bitwise-and") ("bitwise-ior" . "bitwise-ior") ("bitwise-xor" . "bitwise-xor")
     ("bitwise-not" . "bitwise-not") ("bitwise-bit-set?" . "bitwise-bit-set?")
     ("integer-sqrt" . "exact-integer-sqrt")
     ("infinite?" . "infinite?") ("nan?" . "nan?")
     ("vector-map" . "vector-map")
     ("vector-for-each" . "vector-for-each") ("string-for-each" . "string-for-each"))
    ("#%flfxnum" ("fxand" . "fxand") ("fxior" . "fxior")
     ("fxxor" . "fxxor") ("fxnot" . "fxnot") ("fxlshift" . "fxarithmetic-shift-left")
     ("fxrshift" . "fxarithmetic-shift-right") ("fxquotient" . "quotient")
     ("fxremainder" . "remainder") ("fxmodulo" . "modulo")
     ("fxmin" . "fxmin") ("fxmax" . "fxmax")
     ("fl+" . "fl+") ("fl-" . "fl-") ("fl*" . "fl*") ("fl/" . "fl/")
     ("flabs" . "flabs") ("flsqrt" . "flsqrt") ("flfloor" . "flfloor") ("flceiling" . "flceiling")
     ("flround" . "flround") ("fltruncate" . "fltruncate") ("flmin" . "flmin") ("flmax" . "flmax")
     ("fx->fl" . "fixnum->flonum") ("flvector?" . "chez:flvector?")
     ("flvector-length" . "chez:flvector-length") ("flvector-ref" . "chez:flvector-ref") ("flvector-set!" . "chez:flvector-set!") ("fixnum?" . "fixnum?") ("flonum?" . "flonum?")))
  "Per instance, (Racket name . host name): the same procedure.")

(defparameter *wide-aliases*
  '(("fx+" "fx+" 0) ("fx-" "fx-" :negate) ("fx*" "fx*" 1)
    ("fx=" "fx=?" :compare) ("fx<" "fx<?" :compare) ("fx>" "fx>?" :compare)
    ("fx<=" "fx<=?" :compare) ("fx>=" "fx>=?" :compare)
    ("fl=" "fl=?" :compare) ("fl<" "fl<?" :compare) ("fl>" "fl>?" :compare)
    ("fl<=" "fl<=?" :compare) ("fl>=" "fl>=?" :compare))
  "Racket's fixnum and flonum operations that take more or fewer arguments
than the host's two (fx+ none or more, fx< one or more, ...): (name host
how), each in #%flfxnum and, as unsafe-NAME, in #%unsafe.  A call of two
arguments is the host's (LOWER-EXPR); any other the native's, which folds
the host's: from HOW's identity, negating one argument, or comparing
pairwise.")

(defun wide-alias (name)
  "The host procedure a call of Racket primitive NAME with two arguments is."
  (let ((name (if (and (> (length name) 7) (string= "unsafe-" name :end2 7)) (subseq name 7) name)))
    (second (assoc name *wide-aliases* :test #'string=))))

(defun wide-native (host how)
  (let ((f nil))
    (flet ((f () (or f (setq f (qsx:host-ref host)))))
      (case how
	(:compare (lambda (a &rest more)
		    (if more
			(bool (loop for x = a then y for y in more
				    always (truthy (funcall (f) x y))))
			(progn (funcall (f) a a) qs:true))))
	(:negate (lambda (a &rest more)
		   (if more
		       (reduce (f) more :initial-value a)
		       (funcall (f) 0 a))))
	(t (lambda (&rest xs) (reduce (f) xs :initial-value how)))))))

(loop for (name host how) in *wide-aliases*
      do (let ((f (wide-native host how)))
	   (setf (gethash name *natives*) (make-native name f :instance "#%flfxnum" :leaf t))
	   (let ((u (concatenate 'string "unsafe-" name)))
	     (setf (gethash u *natives*) (make-native u f :instance "#%unsafe" :leaf t)))))

(defun host-alias (name)
  "The host name for Racket primitive NAME, if it's an alias."
  (loop for (nil . pairs) in *host-aliases*
	do (let ((p (assoc name pairs :test #'string=)))
	     (when p (return (cdr p))))))

(defun install-host-aliases ()
  (loop for (instance . pairs) in *host-aliases*
	do (loop for (name . host) in pairs
		 do (let ((f (ignore-errors (qsx:host-ref host))))
		      (if (functionp f)
			  (define-primitive instance name f)
			  (warn "--racket: *host-aliases* names ~A, which the host doesn't have" host))))))

;;; ------------------------------------------------------------------
;;; Immutable strings, byte strings, vectors and boxes: the same types as
;;; mutable ones.  A string, byte string or vector carries the Chez mode's
;;; flag in its header (src/chez/host.lisp), or the one SBCL's fasl
;;; loader gives constants, so that literals stay immutable in compiled
;;; code the cache loads; an immutable box is an IMMUTABLE-RBOX; anything
;;; else is recorded here.

(defvar *immutables* (trivial-garbage:make-weak-hash-table :weakness :key :test 'eq :synchronized t))

(defconstant +immutable-header-flags+
  (ash (logior sb-vm:+vector-shareable-nonstd+ sb-vm:+vector-shareable+) 8))

(defun immutable! (x)
  (if (or (typep x '(simple-array * (*))) (qs::compact-string-p x))
      (qs-r6rs::mark-immutable x)
      (setf (gethash x *immutables*) t))
  x)

(defun immutable-p (x)
  (typecase x
    ((simple-array * (*)) (logtest +immutable-header-flags+ (sb-kernel:get-header-data x)))
    (rbox (immutable-rbox-p x))
    ((or structure-object cons number symbol character function) nil)
    (t (if (qs::compact-string-p x)
	   (immutable-p (qs::compact-string-data x))
	   (values (gethash x *immutables*))))))

;;; ------------------------------------------------------------------
;;; Constants

(defun ascii-bytes (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))

(defvar *unsafe-undefined* (make-symbol "unsafe-undefined")
  "#%unsafe's unsafe-undefined: the value of a letrec variable not yet
assigned, which schemify's and the expander's checks compare with.")

(define-primitive "#%kernel" "null" '())
(define-primitive "#%kernel" "eof" qs:eof-object)	; a value, not a procedure
(define-primitive "#%unsafe" "unsafe-undefined" *unsafe-undefined*)

(defnative "check-not-unsafe-undefined" (v name) (:instance "#%unsafe" :leaf t)
  (if (eq v *unsafe-undefined*)
      (raise-variable-error name "cannot use before initialization")
      v))
(defnative "check-not-unsafe-undefined/assign" (v name) (:instance "#%unsafe" :leaf t)
  (if (eq v *unsafe-undefined*)
      (racket-error (rname name) "assignment disallowed;~% cannot assign before initialization")
      v))

;;; ------------------------------------------------------------------
;;; Numbers

(defnative "exact-nonnegative-integer?" (x) (:leaf t) (bool (and (integerp x) (>= x 0))))
(defnative "exact-positive-integer?" (x) (:leaf t) (bool (and (integerp x) (> x 0))))
(defnative "fixnum-for-every-system?" (x) (:leaf t) (bool (and (integerp x) (<= (- (ash 1 29)) x (1- (ash 1 29))))))
(defnative "integer-length" (n) (:leaf t) (integer-length n))
(defnative "fxabs" (n) (:instance "#%flfxnum" :leaf t) (abs n))
;;; Pseudo-random generators: SBCL's random states
(defstruct (prng (:constructor make-prng (state))) state)
(defvar *current-prng*
  (make-parameter* (make-prng (make-random-state t))
		   ;; a generator only, as Racket's guard has it
		   (lambda (v)
		     (unless (prng-p v)
		       (contract-error "current-pseudo-random-generator" "pseudo-random-generator?" v))
		     v)
		   (rsym "current-pseudo-random-generator")))
(define-primitive "#%kernel" "current-pseudo-random-generator" *current-prng*)
(defnative "make-pseudo-random-generator" () (:leaf t) (make-prng (make-random-state t)))
(defnative "pseudo-random-generator?" (x) (:leaf t) (bool (prng-p x)))
(defnative "random-seed" (k) (:leaf t)
  (setf (prng-state (funcall *current-prng*)) (sb-ext:seed-random-state k))
  *void*)
(defnative "random" (&rest args) (:leaf t)
  ;; (random), (random k), (random min max), each with a generator last
  (let* ((g (if (and args (prng-p (car (last args)))) (car (last args)) (funcall *current-prng*)))
	 (args (if (and args (prng-p (car (last args)))) (butlast args) args))
	 (*random-state* (prng-state g)))
    (case (length args)
      (0 (random 1d0))
      (1 (random (first args)))
      (t (+ (first args) (random (- (second args) (first args))))))))

;;; ------------------------------------------------------------------
;;; Symbols and keywords

(defnative "symbol<?" (a &rest more) (:leaf t)
  (bool (loop for x = a then y for y in more always (string< (rname x) (rname y)))))
(defnative "symbol-interned?" (s) (:leaf t) (bool (symbol-package s)))
(defnative "symbol-unreadable?" (s) (:leaf t) (declare (ignore s)) qs:false)
(defnative "string->uninterned-symbol" (s) (:leaf t)
  (make-symbol (symbol-name (rsym s))))
(defnative "string->unreadable-symbol" (s) (:leaf t) (rsym s))
(defnative "gensym" (&optional (base "g")) (:leaf t)
  (make-symbol (symbol-name (rsym (format nil "~A~D" (if (symbolp base) (rname base) base)
					  (incf *gensym-counter*))))))
(defnative "keyword?" (x) (:leaf t) (bool (rkeyword-p x)))
(defnative "keyword->string" (k) (:leaf t) (qs::copy-string (rkeyword-name k)))
(defnative "string->keyword" (s) (:leaf t) (rkeyword (coerce s 'simple-string)))
(defnative "keyword<?" (a &rest more) (:leaf t)
  (bool (loop for x = a then y for y in more always (string< (rkeyword-name x) (rkeyword-name y)))))

;;; ------------------------------------------------------------------
;;; Strings, characters and bytes

(defnative "bytes" (&rest bytes) (:leaf t)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))
(defnative "subbytes" (b start &optional (end (length b))) (:leaf t) (subseq b start end))
(defnative "bytes=?" (a &rest more) (:leaf t)
  (bool (every (lambda (b) (equalp a b)) more)))
(defnative "bytes->immutable-bytes" (b) (:leaf t) (if (immutable-p b) b (immutable! (copy-seq b))))
(defnative "string->immutable-string" (s) (:leaf t) (if (immutable-p s) s (immutable! (qs::copy-string s))))
(defnative "string->bytes/latin-1" (s &optional err start end) (:leaf t)
  (declare (ignore err))
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code (subseq s (or start 0) end)))
(defnative "bytes->string/latin-1" (b &optional err start end) (:leaf t)
  (declare (ignore err))
  (map 'string #'code-char (subseq b (or start 0) end)))
(defnative "string->bytes/locale" (s &optional err start end) (:leaf t)
  (declare (ignore err))
  (sb-ext:string-to-octets (subseq s (or start 0) end) :external-format :utf-8))
(defnative "char-general-category" (c) (:leaf t)
  (rsym (string-downcase (symbol-name (sb-unicode:general-category c)))))
(defnative "vector->immutable-vector" (v) (:leaf t) (if (immutable-p v) v (immutable! (copy-seq v))))
(defnative "immutable?" (x) (:leaf t) (bool (or (ihash-p x) (immutable-p x))))

;;; ------------------------------------------------------------------
;;; Boxes, weak boxes, place-locals

(defnative "box-immutable" (x) (:leaf t) (make-immutable-rbox x))
(defnative "unbox*" (b) (:leaf t) (rbox-value b))
(defnative "set-box*!" (b x) (:leaf t) (setf (rbox-value b) x) *void*)
(defnative "unsafe-unbox" (b) (:instance "#%unsafe" :leaf t) (rbox-value b))
(defnative "unsafe-unbox*" (b) (:instance "#%unsafe" :leaf t) (rbox-value b))
(defnative "unsafe-set-box!" (b x) (:instance "#%unsafe" :leaf t) (setf (rbox-value b) x) *void*)
(defnative "unsafe-set-box*!" (b x) (:instance "#%unsafe" :leaf t) (setf (rbox-value b) x) *void*)
(defnative "box-cas!" (b old new) (:leaf t)
  (bool (eq (sb-ext:compare-and-swap (rbox-value b) old new) old)))
(defnative "unsafe-box*-cas!" (b old new) (:instance "#%unsafe" :leaf t)
  (bool (eq (sb-ext:compare-and-swap (rbox-value b) old new) old)))

(defnative "make-weak-box" (v) (:leaf t) (sb-ext:make-weak-pointer v))
(defnative "weak-box?" (x) (:leaf t) (bool (sb-ext:weak-pointer-p x)))
(defnative "weak-box-value" (b &optional (gone qs:false)) (:leaf t)
  (multiple-value-bind (v alive) (sb-ext:weak-pointer-value b)
    (if alive v gone)))

;;; Place-locals, as Racket CS's: the first place's value is the
;;; place-local's own; another place's is in its table (RPLACE-LOCALS),
;;; else the value it was made with
(defstruct (place-local (:constructor make-place-local (default &aux (value default))) (:copier nil))
  default value)

(defnative "unsafe-make-place-local" (v) (:instance "#%unsafe" :leaf t) (make-place-local v))
(defnative "unsafe-place-local-ref" (pl) (:instance "#%unsafe" :leaf t)
  (let ((table (rplace-locals *rplace*)))
    (if table
	(multiple-value-bind (v found) (gethash pl table)
	  (if found v (place-local-default pl)))
	(place-local-value pl))))
(defnative "unsafe-place-local-set!" (pl v) (:instance "#%unsafe" :leaf t)
  (let ((table (rplace-locals *rplace*)))
    (if table
	(setf (gethash pl table) v)
	(setf (place-local-value pl) v)))
  *void*)

;;; ------------------------------------------------------------------
;;; Struct-type properties the expander's structs carry, and srcloc

(defmacro define-property (name)
  `(define-primitive "#%kernel" ,name (%make-struct-type-property (rsym ,name) nil '())))

(define-property "prop:authentic")
(define-property "prop:sealed")
(define-property "prop:custom-write")
(define-property "prop:custom-print-quotable")
(defvar *prop-object-name* (%make-struct-type-property (rsym "prop:object-name") nil '()))
(define-primitive "#%kernel" "prop:object-name" *prop-object-name*)
(define-property "prop:evt")
(defvar *prop-input-port* (%make-struct-type-property (rsym "prop:input-port") nil '()))
(define-primitive "#%kernel" "prop:input-port" *prop-input-port*)
(defvar *prop-output-port* (%make-struct-type-property (rsym "prop:output-port") nil '()))
(define-primitive "#%kernel" "prop:output-port" *prop-output-port*)
(define-property "prop:exn:srclocs")
(define-property "prop:arity-string")
(define-property "prop:checked-procedure")
(define-property "prop:impersonator-of")
(define-property "prop:incomplete-arity")
(define-property "prop:method-arity-error")
(define-property "prop:procedure-accessor")
(define-property "prop:serializable")

(defvar *srcloc-type* nil "#%kernel's struct:srcloc.")

(multiple-value-bind (type constructor predicate accessor)
    (make-struct-type* (rsym "srcloc") qs:false 5 0 qs:false '() qs:false qs:false '(0 1 2 3 4))
  (setq *srcloc-type* type)
  (define-primitive "#%kernel" "struct:srcloc" type)
  (define-primitive "#%kernel" "srcloc" constructor)
  (define-primitive "#%kernel" "make-srcloc" constructor)
  (define-primitive "#%kernel" "srcloc?" predicate)
  (loop for field in '("source" "line" "column" "position" "span")
	for i from 0
	do (define-primitive "#%kernel" (format nil "srcloc-~A" field)
	     (let ((i i)) (lambda (s) (funcall accessor s i))))))

;;; ------------------------------------------------------------------
;;; Printing

(defnative "format" (control &rest args) () (checked-format "format" control args))
(defnative "fprintf" (port control &rest args) ()
  (port-write-string (checked-format "fprintf" control args) port)
  *void*)
(defnative "bytes-copy!" (dest dest-start src &optional (src-start 0) (src-end (length src))) (:leaf t)
  (unless (<= 0 src-start src-end (length src))
    (racket-error "bytes-copy!" "index is out of range~%  starting index: ~D~%  ending index: ~D" src-start src-end))
  (unless (<= 0 dest-start (- (length dest) (- src-end src-start)))
    (racket-error "bytes-copy!" "not enough room in target bytes~%  target starting index: ~D" dest-start))
  (replace dest src :start1 dest-start :start2 src-start :end2 src-end)
  *void*)

(defnative "printf" (control &rest args) ()
  (port-write-string (checked-format "printf" control args) (current-port :output))
  *void*)
(defnative "eprintf" (control &rest args) ()
  (port-write-string (checked-format "eprintf" control args) (current-port :error))
  *void*)

(defvar *error-print-width* (make-parameter* 256))
(define-primitive "#%kernel" "error-print-width" *error-print-width*)

;;; ------------------------------------------------------------------
;;; Errors with fields

(defun written (v)
  "V as Racket's error messages show it: through the
error-value->string-handler (handlers.lisp), printed as print does."
  (error-value->string v))

(defnative "raise-arguments-error" (who message &rest fields-and-values) ()
  (do-raise (make-exn "exn:fail:contract"
		      (with-output-to-string (s)
			(format s "~A: ~A" (rname who) message)
			(loop for (field v) on fields-and-values by #'cddr
			      do (format s "~%  ~A: ~A" field (written v)))))))

(defnative "raise-result-error" (who expected value &rest more) ()
  (declare (ignore more))
  (do-raise (make-exn "exn:fail:contract"
		      (format nil "~A: contract violation~%  expected: ~A~%  result: ~A"
			      (rname who) expected (written value)))))

(defnative "raise-range-error" (who type-description index-prefix index in-value
				    lower-bound upper-bound &optional alt-lower-bound) ()
  (declare (ignore alt-lower-bound))
  (do-raise (make-exn "exn:fail:contract"
		      (format nil "~A: ~Aindex is out of range~%  ~Aindex: ~A~%  valid range: [~A, ~A]~%  ~A: ~A"
			      (rname who) index-prefix index-prefix index lower-bound upper-bound
			      type-description (written in-value)))))

;;; ------------------------------------------------------------------
;;; Inspectors, procedures, the system

(defvar *current-code-inspector* (make-parameter* *root-inspector*))
(define-primitive "#%kernel" "current-code-inspector" *current-code-inspector*)

(defnative "procedure-arity-includes?" (f k &optional incomplete-ok?) (:leaf t)
  (declare (ignore incomplete-ok?))
  (let ((mask (ignore-errors (arity-mask f))))
    (bool (or (null mask) (logbitp k mask)))))
(defnative "procedure-arity-mask" (f) (:leaf t)
  (or (ignore-errors (arity-mask f)) -1))

(defun object-name-property (x)
  "X's name from its type's prop:object-name: a procedure of X, or the
index of a field of the type that has the property; or NIL."
  (multiple-value-bind (value found) (property-value x *prop-object-name*)
    (when found
      (if (integerp value)
	  ;; the index counts the fields of the type the property is on
	  (let ((owner (loop for ty = (struct-of-type x) then (struct-type-parent ty)
			     while (and (struct-type-parent ty)
					(eql (property-value (struct-type-parent ty) *prop-object-name*) value))
			     finally (return ty))))
	    (struct-field x (+ value (- (struct-type-total owner) (struct-type-field-count owner)))))
	  (funcall value x)))))

(defun local-function-name (f)
  "The Racket name of F if SBCL knows it as a local function of compiled
Racket code, (LABELS name :IN ...) or (FLET \"name\" :IN ...): a
lexical's name less the suffixes the linklet compiler gives it
(name_8~1234.R); not a state machine's."
  (let ((n (ignore-errors (sb-kernel:%fun-name f))))
    ;; NAME-MARKED-LAMBDAS's (:racket id)
    (when (and (consp n) (eq (car n) :racket) (consp (cdr n)) (symbolp (cadr n)))
      (return-from local-function-name (cadr n)))
    (when (and (consp n) (member (car n) '(labels flet)) (consp (cdr n)))
      (let* ((raw (cadr n))
	     (s (cond ((stringp raw) raw)
		      ((and (symbolp raw) raw) (symbol-name raw)))))
	(when (and s (plusp (length s)) (not (search "%machine" s)) (not (search "%MACHINE" s)))
	  ;; FRESH-LEXICAL case-inverted the whole name, suffix and all
	  (let* ((s (qs::invert-case s))
		 (s (subseq s 0 (or (position #\~ s) (length s))))
		 (u (position #\_ s :from-end t)))
	    ;; decorrelation's _N
	    (when (and u (< (1+ u) (length s)) (every #'digit-char-p (subseq s (1+ u))) (plusp u))
	      (setq s (subseq s 0 u)))
	    (and (plusp (length s)) (rsym s))))))))

(defnative "object-name" (x) (:leaf t)
  (cond ((rregexp-p x) (rregexp-source x))
	((regexp-literal-p x) (regexp-literal-source x))
	((rinport-p x) (rinport-name x))
	((routport-p x) (routport-name x))
	((struct-instance-p x)
	 (or (object-name-property x)
	     ;; an applicable struct whose procedure is a field: that
	     ;; procedure's name (Racket CS's EXTRACT-PROCEDURE-NAME), as a
	     ;; keyword procedure's is its own
	     (multiple-value-bind (spec owner) (applicable-procedure (struct-of-type x))
	       (let ((f (and (integerp spec)
			     (struct-field x (+ spec (- (struct-type-total owner) (struct-type-field-count owner)))))))
		 (and (functionp f)
		      (let ((name (funcall (native-function (gethash "object-name" *natives*)) f)))
			(and (not (eq name qs:false)) name)))))
	     (struct-type-name (struct-of-type x))))
	((struct-type-p x) (struct-type-name x))
	((and (functionp x) (gethash x *renamed-procedures*)))
	;; a chaperone or an impersonator: what it wraps
	((and (functionp x) (impersonation x))
	 (funcall (native-function (gethash "object-name" *natives*)) (impersonation-of (impersonation x))))
	((and (functionp x) (local-function-name x)))
	((functionp x)
	 (let ((name (ignore-errors (sb-kernel:%fun-name x))))
	   ;; the host's procedures defined by DEFUNE are named .NAME
	   ;; the host's procedures defined by DEFUNE are named .NAME, and
	   ;; Quasischeme's own arithmetic SCHEME+ and the like
	   (if (and name (symbolp name) (not (null name)))
	       (let ((n (string-left-trim "." (string-downcase (symbol-name name)))))
		 (rsym (if (and (eq (symbol-package name) (find-package "QUASISCHEME"))
				(> (length n) 6) (string= n "scheme" :end1 6))
			   (string-left-trim "-" (subseq n 6))
			   n)))
	       qs:false)))
	(t qs:false)))

(defnative "version" () (:leaf t) "9.3")
(defnative "banner" () (:leaf t) "Welcome to Racket v9.3 [quasischeme].
")

(defnative "system-type" (&optional (mode (rsym "os"))) (:leaf t)
  (let ((m (rname mode)))
    (cond ((string= m "os") (rsym (if (uiop:os-windows-p) "windows" (if (uiop:os-macosx-p) "macosx" "unix"))))
	  ((string= m "os*") (rsym (cond ((uiop:os-macosx-p) "macosx") ((uiop:featurep :linux) "linux")
					 ((uiop:os-windows-p) "windows") (t "unix"))))
	  ((string= m "arch") (rsym (if (member :arm64 *features*) "aarch64" "x86_64")))
	  ((string= m "vm") (rsym *vm-name*))
	  ((string= m "gc") (rsym "cs"))
	  ((string= m "word") 64)
	  ((string= m "link") (rsym (if (uiop:os-macosx-p) "framework" "shared")))
	  ((string= m "so-suffix") (ascii-bytes (if (uiop:os-macosx-p) ".dylib" ".so")))
	  ((string= m "so-mode") (rsym "local"))
	  ((string= m "fs-change") (vector qs:false qs:false qs:false qs:false))
	  ;; the machine compiled code is for: ours (BC answers racket)
	  ((string= m "target-machine") (rsym *vm-name*))
	  ((string= m "cross") (rsym "infer"))
	  ((string= m "machine-name") (machine-instance))
	  ((string= m "machine") (format nil "~A ~A" (software-type) (machine-type)))
	  ((string= m "library-subpath") (ascii-bytes (format nil "~A-~A"
							       (if (member :arm64 *features*) "aarch64" "x86_64")
							       (if (uiop:os-macosx-p) "macosx" "linux"))))
	  (t (racket-error "system-type" "contract violation~%  given: ~A" m)))))

;;; ------------------------------------------------------------------
;;; Ephemerons, lists, vectors, more numbers

(defstruct (ephemeron (:constructor make-ephemeron* (key value))) key value)
(defnative "make-ephemeron" (key v) (:leaf t)
  ;; the value is held strongly: SBCL has no ephemerons
  (make-ephemeron* (sb-ext:make-weak-pointer key) v))
(defnative "ephemeron?" (x) (:leaf t) (bool (ephemeron-p x)))
(defnative "ephemeron-value" (e &optional (gone qs:false) retain) (:leaf t)
  (declare (ignore retain))
  (if (nth-value 1 (sb-ext:weak-pointer-value (ephemeron-key e))) (ephemeron-value e) gone))

(defnative "andmap" (f l &rest ls) ()
  (block andmap
    (let ((result qs:true))
      (apply #'mapc (lambda (&rest xs)
		      (setq result (apply f xs))
		      (unless (truthy result) (return-from andmap qs:false)))
	     l ls)
      result)))
(defnative "ormap" (f l &rest ls) ()
  (block ormap
    (apply #'mapc (lambda (&rest xs)
		    (let ((r (apply f xs))) (when (truthy r) (return-from ormap r))))
	   l ls)
    qs:false))
(defnative "caadr" (x) (:leaf t) (caadr x))
(defnative "cadar" (x) (:leaf t) (cadar x))
(defnative "caddar" (x) (:leaf t) (car (cddar x)))
(defnative "cadadr" (x) (:leaf t) (cadadr x))
(defnative "set-mcar!" (p v) (:leaf t) (setf (mpair-car p) v) *void*)
(defnative "set-mcdr!" (p v) (:leaf t) (setf (mpair-cdr p) v) *void*)
(defnative "vector-immutable" (&rest xs) (:leaf t) (immutable! (coerce xs 'simple-vector)))
(defnative "vector-cas!" (v i old new) (:leaf t)
  (bool (eq (sb-ext:compare-and-swap (svref v i) old new) old)))
(defnative "byte?" (x) (:leaf t) (bool (typep x '(unsigned-byte 8))))
(defnative "bytes<?" (a b) (:leaf t)
  (bool (let ((m (mismatch a b))) (and m (or (= m (length a)) (and (< m (length b)) (< (aref a m) (aref b m))))))))
(defnative "string-foldcase" (s) (:leaf t) (string-downcase s))
(defnative "string-locale-downcase" (s) (:leaf t) (string-downcase s))
(defnative "string-append-immutable" (&rest ss) (:leaf t) (immutable! (qs::made-string (apply #'concatenate 'string ss))))
(defnative "symbol->immutable-string" (s) (:leaf t) (immutable! (copy-seq (rname s))))
(defnative "char-utf-8-length" (c) (:leaf t)
  (let ((n (char-code c))) (cond ((< n #x80) 1) ((< n #x800) 2) ((< n #x10000) 3) (t 4))))
(defnative "make-rectangular" (a b) (:leaf t) (complex a b))
(defnative "expt" (z w) ()
  ;; the host's, but for Racket's error for 0 to a negative power
  (if (and (eql z 0) (realp w) (minusp w) (or (rationalp w) (not (qs::nan-p w))))
      (do-raise (make-exn "exn:fail:contract:divide-by-zero"
			  (format nil "expt: undefined for 0 and ~A" (written w))))
      (funcall (qsx:host-ref "expt") z w)))

(defnative "make-polar" (m a) (:leaf t)
  ;; an exact zero angle: the magnitude itself, as Racket's (1/2@0 is
  ;; 1/2, +inf.0@0 is +inf.0)
  (if (eql a 0) m (* m (cis a))))
(defnative "real-part" (z) (:leaf t) (realpart z))
(defnative "imag-part" (z) (:leaf t) (imagpart z))
(defnative "single-flonum?" (x) (:leaf t) (declare (ignore x)) qs:false)
(defnative "single-flonum-available?" () (:leaf t) qs:false)
(defnative "real->single-flonum" (x) (:leaf t)
  (racket-error "real->single-flonum" "unsupported~%  given: ~A" x))
(defnative "extflonum?" (x) (:instance "#%extfl" :leaf t) (declare (ignore x)) qs:false)
(defnative "extflonum-available?" () (:instance "#%extfl" :leaf t) qs:false)
(defnative "current-inexact-monotonic-milliseconds" () (:leaf t)
  (/ (coerce (qs-r7rs::precise-real-time) 'double-float) #.(/ internal-time-units-per-second 1000d0)))
(defnative "current-inexact-milliseconds" () (:leaf t)
  (multiple-value-bind (s us) (sb-ext:get-time-of-day) (+ (* s 1000d0) (/ us 1000d0))))
(defnative "current-gc-milliseconds" () (:leaf t)
  (values (floor sb-ext:*gc-run-time* (/ internal-time-units-per-second 1000))))
(defnative "current-memory-use" (&optional mode) (:leaf t) (declare (ignore mode)) (sb-kernel:dynamic-usage))
(define-primitive "#%kernel" "eval-jit-enabled" (make-parameter* qs:true))
(defnative "unquoted-printing-string" (s) (:leaf t) s)
(defvar *interned-literals* (make-hash-table :test 'equal :weakness :value :synchronized t))
(defnative "datum-intern-literal" (v) (:leaf t)
  ;; a string or bytes: an immutable one, the same for equal ones
  (if (or (stringp v) (typep v '(simple-array (unsigned-byte 8) (*))))
      (let ((key (if (stringp v) (coerce v 'simple-string) (cons :bytes (coerce v 'list)))))
	(or (gethash key *interned-literals*)
	    (setf (gethash key *interned-literals*)
		  (immutable! (if (stringp v) (qs::copy-string v) (copy-seq v))))))
      v))



;;; arity-at-least, and procedure-arity from the arity mask
(defvar *arity-at-least* nil)
(defun arity-at-least (n) (funcall (second *arity-at-least*) n))

(multiple-value-bind (type constructor predicate accessor)
    (make-struct-type* (rsym "arity-at-least") qs:false 1 0 qs:false '() qs:false qs:false '(0))
  (setq *arity-at-least* (list type constructor predicate accessor))
  (define-primitive "#%kernel" "struct:arity-at-least" type)
  (define-primitive "#%kernel" "arity-at-least" constructor)
  (define-primitive "#%kernel" "make-arity-at-least" constructor)
  (define-primitive "#%kernel" "arity-at-least?" predicate)
  (define-primitive "#%kernel" "arity-at-least-value" (lambda (a) (funcall accessor a 0))))

(defun mask->arity (mask)
  "procedure-arity's form of arity mask MASK."
  (let ((arities (if (minusp mask)
		     (let ((rest (integer-length (lognot mask))))
		       (append (loop for i below rest when (logbitp i mask) collect i)
			       (list (arity-at-least rest))))
		     (loop for i below (integer-length mask) when (logbitp i mask) collect i))))
    (if (and arities (null (cdr arities))) (car arities) arities)))

(defnative "procedure-arity" (f) (:leaf t) (mask->arity (or (ignore-errors (arity-mask f)) -1)))
(defnative "procedure-arity?" (x) (:leaf t)
  (bool (or (and (integerp x) (>= x 0)) (truthy (funcall (third *arity-at-least*) x)) (listp x))))

;;; cache-configuration: a configuration value per index, computed once
(defvar *configuration* (make-hash-table :synchronized t))
(defnative "cache-configuration" (index thunk) ()
  (multiple-value-bind (v found) (gethash index *configuration*)
    (if found v (setf (gethash index *configuration*) (funcall thunk)))))

;;; c[ad]{2,4}r, every one: composed from car and cdr, right to left
(labels ((combos (n) (if (= n 0) '("") (loop for c in '("a" "d") append (mapcar (lambda (s) (concatenate 'string c s)) (combos (1- n)))))))
  (loop for n from 2 to 4
	do (dolist (letters (combos n))
	     (let ((name (format nil "c~Ar" letters))
		   (ops (reverse (coerce letters 'list))))
	       (unless (gethash name *natives*)
		 (setf (gethash name *natives*)
		       (make-native name
				    (lambda (x)
				      (dolist (op ops x)
					(unless (consp x)
					  (racket-error name "contract violation~%  given: ~A" (written x)))
					(setq x (if (char= op #\a) (car x) (cdr x)))))
				    :leaf t)))))))

;;; UTF-8, with Racket's arguments: an error character (or byte) and a range
(defnative "bytes->string/utf-8" (b &optional (err-char qs:false) (start 0) end) (:leaf t)
  ;; Racket's validity rules (UTF8-DECODE, data.lisp): a bad or cut-off
  ;; sequence is an error, or ERR-CHAR for each of its bytes
  (let* ((end (or end (length b)))
	 (ascii (and (typep start 'fixnum) (typep end 'fixnum) (<= 0 start end (length b))
		     (qs::ascii-octets-string b start end)))
	 (out (if ascii "" (make-string (- end start))))
	 (i (if ascii end start)) (n 0))
    (loop while (< i end)
	  do (multiple-value-bind (code next status) (utf8-decode b i end)
	       (cond ((eq status :ok) (setf (schar out n) (code-char code)) (setq i next))
		     ((characterp err-char) (setf (schar out n) err-char) (setq i (1+ i)))
		     (t (do-raise (make-exn "exn:fail:contract"
					    (format nil "bytes->string/utf-8: byte string is not a well-formed UTF-8 encoding~%  byte string: ~A"
						    (written b)))))))
	     (incf n))
    (or ascii (qs::copy-string out 0 n))))
(defnative "string->bytes/utf-8" (s &optional (err-byte qs:false) (start 0) end) (:leaf t)
  (declare (ignore err-byte))
  (sb-ext:string-to-octets s :external-format :utf-8 :start start :end end))
(defnative "bytes-utf-8-length" (b &optional (err-char qs:false) (start 0) end) (:leaf t)
  ;; #f for a bad or cut-off sequence, unless ERR-CHAR stands for each of
  ;; its bytes (UTF8-DECODE, data.lisp: Racket's validity rules)
  (block bytes-utf-8-length
    (let ((end (or end (length b))) (i start) (n 0))
      (loop while (< i end)
	    do (multiple-value-bind (code next status) (utf8-decode b i end)
		 (declare (ignore code))
		 (cond ((eq status :ok) (setq i next))
		       ((characterp err-char) (setq i (1+ i)))
		       (t (return-from bytes-utf-8-length qs:false))))
	       (incf n))
      n)))
