; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; cptypes: type recovery on core forms (docs/optimizations.md, "Plan
;;;; (2026-10-18)", item 2), after cp0 (src/cp0.lisp), as Chez Scheme's
;;;; cptypes runs after its cp0.
;;;;
;;;; A type is a set of kinds of object, as bits (FIX, BIG, RAT, FLO, ...).
;;;; Facts come from
;;;;
;;;;  - constants, and the result types of primitives ((fl+ a b) is a
;;;;    flonum, (vector-length v) a fixnum, (+ x 1.0) a flonum when x is
;;;;    real);
;;;;  - predicate tests: in (if (pair? x) A B), x is a pair in A and isn't
;;;;    in B; x is not #f where (if x A B) takes A;
;;;;  - calls that returned: after (car x), x is a pair; after (< x y), x
;;;;    and y are reals (they raise an error otherwise);
;;;;  - the call sites of known procedures: a variable bound once and for
;;;;    all to a lambda (as cp0 finds them) whose every reference is a call
;;;;    with the arguments it takes has as each parameter's type the union
;;;;    of what its calls pass, found by iterating to a fixed point from
;;;;    the empty type.  A known procedure that escapes (its value stored:
;;;;    a program's or a library's definitions are also assigned to their
;;;;    top-level locations) is first cloned: the calls go to the copy,
;;;;    which doesn't escape, and the original keeps its other uses.  A
;;;;    clone none of whose types are of use is dropped again.
;;;;
;;;; What is found is emitted for SBCL, which can't see through the
;;;; generic calls: a parameter of a known procedure with a useful type is
;;;; rebound as (%cp-the-flonum p), which is CL's (the double-float p), so
;;;; SBCL drops the generic arithmetic's dispatch on it (src/numbers.lisp);
;;;; a variable an operation's argument whose type a test or an earlier
;;;; call narrowed is wrapped as (%cp-assume-pair x), CL's TRULY-THE.
;;;;
;;;; Soundness: only unassigned variables have types; every operation's
;;;; result type is what this implementation's primitive returns (CL's
;;;; float contagion, for instance: (* 0 1.5) is 0.0 here); a known
;;;; procedure's parameters are typed only from calls that are all known.
;;;; A continuation re-entered restores the same values, so a type that
;;;; held still holds.

(in-package "QUASISCHEME-PSYNTAX")

;;; ------------------------------------------------------------------
;;; Types

(defconstant +index+ 1)		; an integer from 0 to below +INDEX-LIMIT+, as every index
(defconstant +small-negative+ 2)	; one from -+INDEX-LIMIT+ to below 0
(defconstant +large+ 4)		; the other fixnums, above
(defconstant +large-negative+ 8)	; and below
(defconstant +fix+ 15)
(defconstant +big+ 16)
(defconstant +rat+ 32)
(defconstant +flo+ 64)
(defconstant +oreal+ 128)	; other reals (single floats from Lisp)
(defconstant +cpx+ 256)	; complex numbers, but those of +CFLO+
(defconstant +pair+ 512)
(defconstant +null+ 1024)
(defconstant +true+ 2048)
(defconstant +false+ 4096)
(defconstant +sym+ 8192)
(defconstant +char+ 16384)
(defconstant +proc+ 32768)
(defconstant +other+ 65536)
(defconstant +cflo+ 131072)	; complex numbers of two flonums
(defconstant +vec+ 262144)	; simple vectors: Scheme's vectors
(defconstant +all+ 524287)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +index-limit+ (floor (1+ most-positive-fixnum) 16)
    "Above every vector's length where a fixnum has 60 bits or so (more bytes
than an address has), and so small that a few such add up to a fixnum."))
(defconstant +length+
  ;; a length's type: an index, but with short fixnums perhaps not
  (if (> most-positive-fixnum (expt 2 58)) +index+ (logior +index+ +large+)))
(defconstant +int+ (logior +fix+ +big+))
(defconstant +exact+ (logior +int+ +rat+))
(defconstant +real+ (logior +exact+ +flo+ +oreal+))
(defconstant +num+ (logior +real+ +cpx+ +cflo+))
(defconstant +bool+ (logior +true+ +false+))

(defun subtype-p (a b) (zerop (logandc2 a b)))

;;; Integers' types are ranges: the bits of the five intervals the range
;;; meets.  NIL is no bound.

(defparameter *integer-intervals*
  `((,+large-negative+ ,most-negative-fixnum ,(- -1 +index-limit+))
    (,+small-negative+ ,(- +index-limit+) -1)
    (,+index+ 0 ,(1- +index-limit+))
    (,+large+ ,+index-limit+ ,most-positive-fixnum)))

(defun integer-type (low high)
  "The type of the integers from LOW to HIGH."
  (let ((type (if (and low high (<= most-negative-fixnum low) (<= high most-positive-fixnum)) 0 +big+)))
    (loop for (bit from to) in *integer-intervals*
	  when (and (or (null low) (<= low to)) (or (null high) (<= from high)))
	    do (setq type (logior type bit)))
    type))

(defun integer-range (type)
  "The least and the greatest integer of TYPE, as two values; a type of no
integers has none."
  (if (logtest type +big+)
      (values nil nil)
      (let ((low nil) (high nil))
	(loop for (bit from to) in *integer-intervals*
	      when (logtest type bit)
		do (unless low (setq low from))
		   (setq high to))
	(values low high))))

(defun integers-type-p (type) (and (/= type 0) (subtype-p type +int+)))

(defun datum-type (x)
  (typecase x
    (integer (integer-type x x))
    (ratio +rat+)
    (double-float +flo+)
    (real +oreal+)
    (number (if (typep (realpart x) 'double-float) +cflo+ +cpx+))
    (cons +pair+)
    (null +null+)
    (character +char+)
    (function +proc+)
    (simple-vector +vec+)
    (t (cond ((eq x t) +true+)
	     ((eq x qs:false) +false+)
	     ((and (symbolp x) (qs:scheme-symbol-p x)) +sym+)
	     (t +other+)))))

;;; (name bits exact): (name x) is true exactly when x is of BITS (EXACT),
;;; or at least only then.
(defparameter *predicate-types*
  `(("pair?" ,+pair+ t) ("null?" ,+null+ t) ("fixnum?" ,+fix+ t) ("flonum?" ,+flo+ t) ("%cp-flonum?" ,+flo+ t)
    ("%cp-fixnum?" ,+fix+ t)
    ("exact-integer?" ,+int+ t) ("char?" ,+char+ t) ("boolean?" ,+bool+ t)
    ("number?" ,+num+ t) ("symbol?" ,+sym+ nil) ("procedure?" ,+proc+ nil) ("vector?" ,+vec+ nil)))

;;; ------------------------------------------------------------------
;;; Result types of primitives

(defun arith-type (ts)
  (cond ((some #'zerop ts) 0)
	((every (lambda (b) (subtype-p b +int+)) ts) +int+)
	((every (lambda (b) (subtype-p b +exact+)) ts) +exact+)
	((and (every (lambda (b) (subtype-p b +real+)) ts)
	      (some (lambda (b) (subtype-p b +flo+)) ts))
	 +flo+)
	((every (lambda (b) (subtype-p b +real+)) ts) +real+)
	((and (every (lambda (b) (subtype-p b (logior +flo+ +cflo+))) ts)
	      (some (lambda (b) (subtype-p b +cflo+)) ts))
	 +cflo+)
	(t +num+)))

(defun division-type (ts)
  (cond ((some #'zerop ts) 0)
	((every (lambda (b) (subtype-p b +exact+)) ts) +exact+)
	((and (every (lambda (b) (subtype-p b +real+)) ts)
	      (some (lambda (b) (subtype-p b +flo+)) ts))
	 +flo+)
	((every (lambda (b) (subtype-p b +real+)) ts) +real+)
	(t +num+)))

(defun unary-type (ts rules default)
  "The first of RULES ((arg-bits result-bits) ...) whose ARG-BITS the one
argument type is within, else DEFAULT."
  (let ((b (car ts)))
    (cond ((null ts) default)
	  ((zerop b) 0)
	  (t (or (loop for (arg result) in rules when (subtype-p b arg) return result) default)))))

(defparameter *result-types* (make-hash-table :test 'equal))

(macrolet ((def (names (ts) &body body)
	     `(dolist (n ',(if (listp names) names (list names)))
		(setf (gethash n *result-types*) (lambda (,ts) (declare (ignorable ,ts)) ,@body)))))
  (def ("+" "-" "*") (ts) (if ts (arith-type ts) +fix+))
  (def "square" (ts) (arith-type (append ts ts)))
  (def "%cp-assume-fixnum" (ts) (if (and ts (logtest (car ts) +fix+)) (logand (car ts) +fix+) +fix+))
  (def "%cp-assume-index" (ts) +index+)
  (def "%cp-assume-flonum" (ts) +flo+)
  (def "%cp-flonum-result" (ts) +flo+)
  (def "/" (ts) (division-type ts))
  (def ("inexact" "exact->inexact") (ts) (unary-type ts `((,+real+ ,+flo+) (,+cflo+ ,+cflo+)) (logior +flo+ +cpx+ +cflo+)))
  (def ("exact" "inexact->exact") (ts) (unary-type ts `((,+real+ ,+exact+)) +num+))
  (def "abs" (ts) (unary-type ts `((,+int+ ,+int+) (,+flo+ ,+flo+) (,+exact+ ,+exact+) (,+real+ ,+real+)) +num+))
  (def ("floor" "ceiling" "round" "truncate") (ts)
    (unary-type ts `((,+exact+ ,+int+) (,+flo+ ,+flo+) (,+real+ ,+real+)) +num+))
  (def ("max" "min") (ts)
    (cond ((some #'zerop ts) 0)
	  ((every (lambda (b) (subtype-p b +fix+)) ts) +fix+)
	  ((every (lambda (b) (subtype-p b +int+)) ts) +int+)
	  ((every (lambda (b) (subtype-p b +flo+)) ts) +flo+)
	  ((every (lambda (b) (subtype-p b +real+)) ts) +real+)
	  (t +num+)))
  (def "quotient" (ts)
    (if (every (lambda (b) (subtype-p b +int+)) ts) +int+ +num+))
  ;; nearer zero than the divisor
  (def ("remainder" "modulo") (ts)
    (cond ((not (every (lambda (b) (subtype-p b +int+)) ts)) +num+)
	  ((some #'zerop ts) 0)
	  ((and (cdr ts) (subtype-p (second ts) +fix+)) +fix+)
	  (t +int+)))
  (def "bitwise-and" (ts)
    ;; no more than either, if neither is negative
    (cond ((and ts (some (lambda (b) (= b +index+)) ts)) +index+)
	  ((every (lambda (b) (subtype-p b +fix+)) ts) +fix+)
	  (t +int+)))
  (def ("bitwise-ior" "bitwise-xor" "bitwise-not") (ts)
    (if (every (lambda (b) (subtype-p b +fix+)) ts) +fix+ +int+))
  (def "bitwise-arithmetic-shift" (ts) (declare (ignore ts)) +int+)
  (def "%cp-unpacked-ref" (ts) +flo+)
  (def ("length" "vector-length" "%cp-unpacked-length" "string-length" "bytevector-length" "bytevector-u8-ref" "char->integer")
      (ts) +length+)
  (def ("fx+" "fx-" "fx*" "fxquotient" "fxremainder" "fxmodulo" "fxand" "fxior" "fxxor" "fxnot"
	"fxabs" "fxmax" "fxmin" "fxdiv" "fxmod" "fxarithmetic-shift" "fxarithmetic-shift-left"
	"fxarithmetic-shift-right")
      (ts) +fix+)
  (def ("fl+" "fl-" "fl*" "fl/" "flabs" "flmax" "flmin" "flfloor" "flceiling" "flround"
	"fltruncate" "flsqrt" "fixnum->flonum")
      (ts) +flo+)
  (def "make-rectangular" (ts)
    (cond ((some #'zerop ts) 0)
	  ((every (lambda (b) (subtype-p b +flo+)) ts) +cflo+)
	  (t +num+)))
  (def ("real-part" "imag-part") (ts) (unary-type ts `((,+cflo+ ,+flo+)) +real+))
  (def "magnitude" (ts) (unary-type ts `((,+cflo+ ,+flo+) (,+flo+ ,+flo+)) +real+))
  (def ("cons" "cons*") (ts) +pair+)
  (def "list" (ts) (if ts +pair+ +null+))
  (def ("make-vector" "vector" "list->vector" "%cp-assume-vector") (ts) +vec+)
  (def ("not" "eq?" "eqv?" "equal?" "null?" "pair?" "number?" "integer?" "rational?" "real?"
	"complex?" "exact?" "inexact?" "exact-integer?" "char?" "boolean?" "symbol?" "string?"
	"vector?" "procedure?" "fixnum?" "flonum?" "%guile-null?" "%guile-not" "%guile-symbol?" "%cp-flonum?" "%cp-fixnum?" "%cp-fixnum-step?" "zero?" "positive?" "negative?" "odd?" "even?"
	"=" "<" ">" "<=" ">=" "fx=?" "fx<?" "fx>?" "fx<=?" "fx>=?" "fl=?" "fl<?" "fl>?" "fl<=?" "fl>=?"
	"char=?" "char<?" "char>?" "char<=?" "char>=?" "list?" "vector?" "string=?")
      ;; of what has no type yet, none yet: else both branches of (if
      ;; (flonum? x) ...) count, before X's type decides which (TY-IF)
      (ts) (if (some #'zerop ts) 0 +bool+))
  ;; Guile's test: X, but #f of Emacs Lisp's nil
  (def "%guile-true" (ts)
    (let ((type (if ts (first ts) +all+)))
      (if (zerop (logand type +other+)) type (logior type +false+))))
  (def ("integer->char" "char-upcase" "char-downcase" "string-ref") (ts) +char+)
  ;; of a flonum, a flonum; of another real, a flonum or exact 0 or 1
  ;; ((sin 0) is 0); sqrt, log, asin and acos can be complex
  (def ("sin" "cos" "tan" "exp") (ts)
    (unary-type ts `((,+flo+ ,+flo+) (,+real+ ,(logior +flo+ +fix+))) +num+))
  (def "atan" (ts)
    (cond ((null (cdr ts)) (unary-type ts `((,+flo+ ,+flo+) (,+real+ ,(logior +flo+ +fix+))) +num+))
	  ((some #'zerop ts) 0)
	  ((every (lambda (b) (subtype-p b +flo+)) ts) +flo+)
	  (t +num+))))

;; vectors of numbers (SRFI 4's, and the flvectors of Chez and Racket)
(loop for (tag . type) in (append qs:numeric-vector-types '(("chez:fl" . double-float)))
      do (let ((element (cond ((subtypep type 'integer)
			       (if (consp type)
				   (let ((bits (second type)))
				     (if (eq (first type) 'unsigned-byte)
					 (integer-type 0 (1- (ash 1 bits)))
					 (integer-type (- (ash 1 (1- bits))) (1- (ash 1 (1- bits))))))
				   +int+))
			      ((subtypep type 'real) +flo+)
			      (t +num+))))
	   (setf (gethash (format nil "~Avector-ref" tag) *result-types*)
		 (lambda (ts) (declare (ignore ts)) element)
		 (gethash (format nil "~Avector-length" tag) *result-types*)
		 (lambda (ts) (declare (ignore ts)) +length+))))

(defun primitive-result-type (name ts)
  (let ((f (gethash name *result-types*)))
    (if f (funcall f ts) +all+)))

;;; A mode's own version of a primitive, which differs from it only in what
;;; no type here tells apart (Guile's (< x y) reports a wrong type as
;;; Guile does), goes by the primitive's name in this file.

(defvar *typed-names* (make-hash-table :test 'equal)
  "A mode's primitive's name -> the name of the primitive it's typed as.")

(defun typed-name (e)
  "PRIMITIVE-CALL-NAME of E, or the name that primitive is typed as."
  (let ((name (primitive-call-name e)))
    (and name (gethash name *typed-names* name))))

(defun type-primitive-as (name standard)
  "Take calls of primitive NAME, a mode's own, as STANDARD's in this file."
  (pushnew name *mode-primitive-names* :test #'string=)
  (setf *primitive-symbols* nil		; made again with NAME
	(gethash name *typed-names*) standard))

(defun standard-operator (op types)
  "OP, a call's operator, or the standard primitive it's typed as, if on
arguments of TYPES the two do the same: arithmetic on reals, but a
subtraction only from a flonum or of integers (0 - 0.0 is -0.0 in Guile)."
  (let ((name (and (symbolp op) (typed-name (list op)))))
    (if (and name (gethash (qs:scheme-symbol-name op) *typed-names*)
	     (member name '("-" "/" "abs" "<" ">" "<=" ">=" "=") :test #'string=)
	     (every (lambda (type) (and (/= type 0) (subtype-p type +real+))) types)
	     (or (not (member name '("-" "/") :test #'string=))
		 (every (lambda (type) (subtype-p type +flo+)) types)
		 (and (string= name "-")
		      (or (subtype-p (first types) +flo+)
			  (every (lambda (type) (subtype-p type +int+)) types)))))
	(sym name)
	op)))

;;; What a call that returned says of its arguments: (name which bits ...),
;;; every argument, the :FIRST or the :SECOND of BITS.
(defparameter *argument-facts*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (entry `((("vector-ref" "vector-set!" "string-ref" "string-set!" "bytevector-u8-ref"
			"bytevector-u8-set!" "%cp-unpacked-ref" "%cp-unpacked-set!"
			,@(loop for (tag) in (append qs:numeric-vector-types '(("chez:fl")))
				collect (format nil "~Avector-ref" tag)
				collect (format nil "~Avector-set!" tag)))
		      :second ,+length+)
		     (("vector-ref" "vector-set!") :first ,+vec+ :second ,+length+)
		     (("vector-length") :first ,+vec+)
		     (("car" "cdr" "set-car!" "set-cdr!") :first ,+pair+)
		     (("+" "-" "*" "/" "=" "zero?") :all ,+num+)
		     (("<" ">" "<=" ">=" "positive?" "negative?" "floor" "ceiling" "round" "truncate")
		      :all ,+real+)
		     (("fl+" "fl-" "fl*" "fl/" "fl=?" "fl<?" "fl>?" "fl<=?" "fl>=?" "flabs") :all ,+flo+)
		     (("fx+" "fx-" "fx*" "fx=?" "fx<?" "fx>?" "fx<=?" "fx>=?") :all ,+fix+)))
      (dolist (n (first entry)) (setf (gethash n h) (rest entry))))
    h))

;;; ------------------------------------------------------------------
;;; The state of an analysis

(defvar *unpacked-stores* :none
  "While WITH-UNPACKED-LOOPS (src/cpunpack.lisp) looks at a form: ((w . type) ...),
what each %cp-unpacked-set! stores; or :NONE.")
(defvar *known*)	; variable -> its lambda, for known procedures that don't escape
(defvar *ptypes*)	; parameter of a known procedure -> type (this iteration's)
(defvar *ptypes-next*)	; ... joined from the calls seen this iteration
(defvar *vtypes*)	; let-bound unassigned variable -> its init's type
(defvar *facts*)	; variable -> narrowed type, scoped dynamically
(defvar *emitting* nil)	; true in the final walk, which rewrites
(defvar *rtypes*)	; known procedure's variable -> its result type (this iteration's)
(defvar *rtypes-next*)	; ... joined from its body's type this iteration
(defvar *typed-versions* (qs::make-shared-hash-table :test 'eq :weakness :key)
  "The variables of flonum and fixnum versions of procedures (ADD-TYPED-VERSIONS).")
(defvar *known-lambdas*) ; a known procedure's lambda -> its variable
(defvar *emit-count*)	; how many types were told to the host
(defvar *bounds* '())	; ((var . :upper or :lower) ...): var is below or above a fixnum

(defun base-type (v)
  (cond ((not (vi v)) +all+)
	((assigned-p v) +all+)
	((nth-value 1 (gethash v *ptypes*)) (gethash v *ptypes*))
	((nth-value 1 (gethash v *vtypes*)) (gethash v *vtypes*))
	(t +all+)))

(defun var-type (v)
  (multiple-value-bind (b found) (gethash v *facts*)
    (if found b (base-type v))))

(defmacro with-facts ((facts) &body body)
  "Run BODY with FACTS ((var . bits) ...) narrowing the variables' types."
  (let ((saved (gensym)) (f (gensym)))
    `(let ((,saved (loop for ,f in ,facts
			 collect (multiple-value-list (gethash (car ,f) *facts*))
			 do (setf (gethash (car ,f) *facts*) (logand (var-type (car ,f)) (cdr ,f))))))
       (multiple-value-prog1 (progn ,@body)
	 (loop for ,f in (reverse ,facts) for (old found) in (reverse ,saved)
	       do (if found (setf (gethash (car ,f) *facts*) old) (remhash (car ,f) *facts*)))))))

(defun typed-variable-p (v) (and (symbolp v) (vi v) (not (assigned-p v))))

(defun test-facts (e)
  "Facts that hold where test E is true, and where it is false."
  (cond ((typed-variable-p e)
	 (values (list (cons e (logandc2 +all+ +false+))) (list (cons e +false+))))
	((and (consp e) (equal (typed-name e) "not") (= (length e) 2))
	 (multiple-value-bind (yes no) (test-facts (cadr e)) (values no yes)))
	;; Guile's test: X, but #nil is false as well
	((and (consp e) (equal (typed-name e) "%guile-true") (= (length e) 2))
	 (values (test-facts (cadr e)) nil))
	;; () or #nil
	((and (consp e) (equal (typed-name e) "%guile-null?") (= (length e) 2) (typed-variable-p (cadr e)))
	 (values (list (cons (cadr e) (logior +null+ +other+))) (list (cons (cadr e) (logandc2 +all+ +null+)))))
	((and (consp e) (= (length e) 3) (member (typed-name e) '("<" ">" "<=" ">=" "=") :test #'equal))
	 (values (comparison-facts (typed-name e) (cdr e) t) (comparison-facts (typed-name e) (cdr e) nil)))
	((and (consp e) (= (length e) 2) (member (typed-name e) '("zero?" "positive?" "negative?") :test #'equal))
	 (let ((name (cdr (assoc (typed-name e) '(("zero?" . "=") ("positive?" . ">") ("negative?" . "<")) :test #'equal)))
	       (args (list (cadr e) (cp-quote 0))))
	   (values (comparison-facts name args t) (comparison-facts name args nil))))
	((and (consp e) (= (length e) 2) (typed-variable-p (cadr e)) (typed-name e))
	 (let ((entry (assoc (typed-name e) *predicate-types* :test #'string=)))
	   (if entry
	       (values (list (cons (cadr e) (second entry)))
		       (and (third entry) (list (cons (cadr e) (logandc2 +all+ (second entry))))))
	       (values nil nil))))
	(t (values nil nil))))

(defconstant +small-integer+ (floor most-positive-fixnum 4))

(defun fixnum-operand-p (e)
  "Whether E, a test's operand, is surely a fixnum: a fixnum constant, a
variable of that type, or a call of a primitive that returns one."
  (cond ((typed-variable-p e) (subtype-p (var-type e) +fix+))
	((constant-p e) (typep (nth-value 1 (constant-p e)) 'fixnum))
	((and (consp e) (typed-name e))
	 (let ((type (primitive-result-type (typed-name e) (mapcar (constantly +all+) (cdr e)))))
	   (and (/= type 0) (subtype-p type +fix+))))))

(defun small-constant-p (e)
  "Whether E is an integer constant so far from the ends of the fixnums
that two such, or one and what's beyond the other by less, add to one."
  (let ((k (constant-value e))) (and (integerp k) (< (abs k) +small-integer+))))

(defun test-bounds (e)
  "Bounds ((var . bound) ...) where test E is true, and where it is false.
In (< i n), n a fixnum, i is below a fixnum, :UPPER, and in (< i 10)
below or at a small constant, :UPPER-CONSTANT; :LOWER and
:LOWER-CONSTANT likewise."
  (let ((name (and (consp e) (typed-name e))))
    (flet ((ordered (x y strict)
	     ;; X < Y holds, or X <= Y
	     (append (and (typed-variable-p x)
			  (append (and strict (fixnum-operand-p y) (list (cons x :upper)))
				  (and (small-constant-p y) (list (cons x :upper-constant)))))
		     (and (typed-variable-p y)
			  (append (and strict (fixnum-operand-p x) (list (cons y :lower)))
				  (and (small-constant-p x) (list (cons y :lower-constant))))))))
      (cond ((and (equal name "not") (= (length e) 2))
	     (multiple-value-bind (yes no) (test-bounds (cadr e)) (values no yes)))
	    ((and (member name '("<" ">" "<=" ">=") :test #'equal) (= (length e) 3))
	     (destructuring-bind (a b) (cdr e)
	       (cond ((string= name "<") (values (ordered a b t) (ordered b a nil)))
		     ((string= name ">") (values (ordered b a t) (ordered a b nil)))
		     ((string= name ">=") (values (ordered b a nil) (ordered a b t)))
		     (t (values (ordered a b nil) (ordered b a t))))))
	    ((and (member name '("positive?" "negative?") :test #'equal) (= (length e) 2))
	     (let ((above (ordered (cp-quote 0) (cadr e) t)) (below (ordered (cadr e) (cp-quote 0) t)))
	       (if (string= name "positive?") (values above below) (values below above))))
	    (t (values nil nil))))))

(defun bounded-step-type (name args type)
  "TYPE of the call of primitive NAME on ARGS, or a fixnum if it's a
counter's step that can't leave the fixnums: (+ i 1) with i a fixnum
below a fixnum, (- i 1) with i one above, and (- i 2) with i above a
small constant; or a fixnum's quotient by a constant."
  (if (and (= (length args) 2) (not (subtype-p type +fix+)))
      (destructuring-bind (a b) args
	(if (or (multiple-value-bind (v k) (constant-step name args)
		  (and v (fixnum-step-p v k)))
		(and (string= name "quotient") (small-constant-p b)
		     (not (member (constant-value b) '(0 -1)))
		     (typed-variable-p a) (subtype-p (var-type a) +fix+)))
	    (if (subtype-p type +int+) (logand type +fix+) +fix+)
	    type))
      type))

(defun constant-step (name args)
  "The variable and the constant K if the call of primitive NAME on ARGS
is variable + K, K a small constant."
  (when (= (length args) 2)
    (destructuring-bind (a b) args
      (cond ((and (string= name "+") (typed-variable-p a) (small-constant-p b)) (values a (constant-value b)))
	    ((and (string= name "+") (typed-variable-p b) (small-constant-p a)) (values b (constant-value a)))
	    ((and (string= name "-") (typed-variable-p a) (small-constant-p b)) (values a (- (constant-value b))))))))

(defun fixnum-step-p (v k)
  "Whether V + K, V a variable and K a small constant, is surely a fixnum."
  (and (subtype-p (var-type v) +fix+)
       (or (member (cons v (if (minusp k) :lower-constant :upper-constant)) *bounds* :test #'equal)
	   (and (= (abs k) 1)
		(member (cons v (if (minusp k) :lower :upper)) *bounds* :test #'equal)))))

(defun constant-value (e)
  (multiple-value-bind (known value) (constant-p e) (and known value)))

(defun call-facts (name args)
  "Facts about ARGS once a call of primitive NAME on them has returned."
  (let ((entry (gethash name *argument-facts*)))
    (loop for (which bits) on entry by #'cddr
	  nconc (loop for a in (case which
				 (:first (list (car args)))
				 (:second (and (cdr args) (list (cadr args))))
				 (t args))
		      when (typed-variable-p a) collect (cons a bits)))))

(defvar *integer-ranges* :unset
  "Whether to work out what integers can be from arithmetic and
comparisons: QUASISCHEME_INTEGER_RANGES=0 says not.")

#+sbcl (pushnew (lambda () (setq *integer-ranges* :unset)) sb-ext:*init-hooks*)

(defun integer-ranges-p ()
  (when (eq *integer-ranges* :unset)
    (setq *integer-ranges* (not (equal (uiop:getenv "QUASISCHEME_INTEGER_RANGES") "0"))))
  *integer-ranges*)

(defun argument-range (e type)
  "INTEGER-RANGE of argument E, of TYPE: a constant's is itself."
  (let ((k (constant-value e)))
    (if (integerp k) (values k k) (integer-range type))))

(defun integer-result-type (name args types)
  "The type of the call of primitive NAME on ARGS, integers of TYPES, from
their ranges; or NIL if NAME isn't one this knows, or an argument may be
no integer."
  (when (and args (null (cddr args)) (every #'integers-type-p types) (integer-ranges-p)
	     (member name '("+" "-" "*" "quotient" "remainder" "modulo" "abs" "max" "min" "square") :test #'string=))
    (multiple-value-bind (la ha) (argument-range (first args) (first types))
      (multiple-value-bind (lb hb)
	  (if (cdr args) (argument-range (second args) (second types)) (values 0 0))
	(let ((known (and la ha lb hb)) (unary (null (cdr args))))
	  (flet ((of (&rest ends) (integer-type (reduce #'min ends) (reduce #'max ends))))
	    (cond ((string= name "+") (if known (of (+ la lb) (+ ha hb)) +int+))
		  ((string= name "-")
		   (cond ((not known) +int+)
			 (unary (of (- la) (- ha)))
			 (t (of (- la hb) (- ha lb)))))
		  ((string= name "*") (if known (if unary (first types) (of (* la lb) (* la hb) (* ha lb) (* ha hb))) +int+))
		  ((string= name "square") (if known (of 0 (* la la) (* ha ha)) +int+))
		  ((string= name "abs") (if known (of (if (<= la 0 ha) 0 (abs la)) (abs la) (abs ha)) +int+))
		  (unary nil)
		  ((string= name "max") (if known (of (max la lb) (max ha hb)) nil))
		  ((string= name "min") (if known (of (min la lb) (min ha hb)) nil))
		  ((string= name "quotient")
		   (cond ((not (and la ha)) nil)
			 ;; toward zero: no farther from it than the dividend
			 ((and lb (plusp lb)) (of 0 (truncate la lb) (truncate ha lb)))
			 ((and lb (zerop lb)) (of 0 la ha)) ; 0 is an error
			 (t nil)))
		  ;; nearer zero than the divisor, with the dividend's sign,
		  ;; or for modulo the divisor's
		  ((and lb hb (or (/= lb 0) (/= hb 0)))
		   (let ((most (1- (max (abs lb) (abs hb)))))
		     (if (string= name "remainder")
			 (of (if (and la (>= la 0)) 0 (- most)) (if (and ha (<= ha 0)) 0 most))
			 (of (if (>= lb 0) 0 (- most)) (if (<= hb 0) 0 most)))))
		  (t nil))))))))

(defun comparison-facts (name args yes)
  "Facts about ARGS, two of the comparison NAME, where it's true if YES,
else where it's false: what an integer beside another can't be there."
  (let ((name (if yes
		  name
		  (cdr (assoc name '(("<" . ">=") (">" . "<=") ("<=" . ">") (">=" . "<")) :test #'string=)))))
    (destructuring-bind (a b) args
      (let ((ta (argument-type a)) (tb (argument-type b)))
	(flet ((within (e other type low-p strict)
		 ;; E isn't below (LOW-P) or above OTHER, of TYPE
		 (when (and (typed-variable-p e) (integers-type-p type))
		   (multiple-value-bind (low high) (argument-range other type)
		     (let* ((end (if low-p low high))
			    (end (and end (if strict (if low-p (1+ end) (1- end)) end))))
		       (when end
			 (list (cons e (logior (logandc2 +all+ +int+)
					       (if low-p (integer-type end nil) (integer-type nil end)))))))))))
	  (cond ((or (null name) (not (integer-ranges-p))) nil)
		((string= name "<") (append (within a b tb nil t) (within b a ta t t)))
		((string= name "<=") (append (within a b tb nil nil) (within b a ta t nil)))
		((string= name ">") (append (within a b tb t t) (within b a ta nil t)))
		((string= name ">=") (append (within a b tb t nil) (within b a ta nil nil)))
		((string= name "=")
		 (append (within a b tb nil nil) (within a b tb t nil) (within b a ta nil nil) (within b a ta t nil)))))))))

(defun argument-type (e)
  "The type of argument E of a test, as far as a look at it tells."
  (cond ((typed-variable-p e) (var-type e))
	((constant-p e) (datum-type (constant-value e)))
	((and (consp e) (typed-name e))
	 (let* ((types (mapcar #'argument-type (cdr e))) (name (typed-name e)))
	   (or (integer-result-type name (cdr e) types) (primitive-result-type name types))))
	(t +all+)))

(defun decided-comparison (name args types)
  "#t or #f if the ranges of ARGS, integers of TYPES, decide comparison
NAME of them, else NIL."
  (when (and (= (length args) 2) (integer-ranges-p) (member name '("<" ">" "<=" ">=" "=") :test #'string=)
	     (every #'integers-type-p types)
	     (every (lambda (a) (or (typed-variable-p a) (constant-p a))) args))
    (multiple-value-bind (la ha) (argument-range (first args) (first types))
      (multiple-value-bind (lb hb) (argument-range (second args) (second types))
	(flet ((below (h l) (and h l (< h l))) (at-most (h l) (and h l (<= h l))))
	  (flet ((decide (yes no) (cond (yes t) (no qs:false))))
	    (cond ((string= name "<") (decide (below ha lb) (at-most hb la)))
		  ((string= name ">") (decide (below hb la) (at-most ha lb)))
		  ((string= name "<=") (decide (at-most ha lb) (below hb la)))
		  ((string= name ">=") (decide (at-most hb la) (below ha lb)))
		  (t (decide nil (or (below ha lb) (below hb la)))))))))))

;;; ------------------------------------------------------------------
;;; The walk: an expression's type, and (when *EMITTING*) its rewriting

(defvar *after-facts* '()
  "Facts gathered from calls that have returned, for what follows them.")

(defun ty (e)
  "E's type, and E rewritten (when *EMITTING*)."
  (cond ((symbolp e)
	 (values (cond ((typed-variable-p e) (var-type e))
		       ((cp-primitive-p e) +proc+)
		       (t +all+))
		 e))
	((atom e) (values (datum-type e) e))
	(t (case (and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
	     (:quote (values (datum-type (cadr e)) e))
	     (:primitive (values +all+ e))
	     (:if (ty-if e))
	     (:begin (multiple-value-bind (type forms) (ty-sequence (cdr e))
		       (values type (cons (car e) forms))))
	     ((:set! :define)
	      (values +all+ (list (car e) (cadr e) (nth-value 1 (ty (caddr e))))))
	     (:lambda (values +proc+ (ty-lambda e)))
	     (:case-lambda
	      (values +proc+
		      (cons (car e) (mapcar (lambda (c)
					      (let ((*after-facts* '()))
						(cons (car c) (nth-value 1 (ty-sequence (cdr c))))))
					    (cdr e)))))
	     ((:letrec :letrec*)
	      (let ((inits (mapcar (lambda (b) (nth-value 1 (ty (cadr b)))) (cadr e))))
		(multiple-value-bind (type body) (ty-sequence (cddr e))
		  (values type (list* (car e) (mapcar (lambda (b init) (list (car b) init)) (cadr e) inits)
				      body)))))
	     (t (ty-call e))))))

(defun ty-sequence (forms)
  "The type of the last of FORMS, and FORMS rewritten; the facts of the
calls in each hold for the rest."
  (if (null (cdr forms))
      (multiple-value-bind (type x) (ty (car forms)) (values type (list x)))
      (let ((first nil) (facts nil))
	(let ((*after-facts* '()))
	  (setq first (nth-value 1 (ty (car forms))) facts *after-facts*))
	(setq *after-facts* (append facts *after-facts*))
	(multiple-value-bind (type rest) (with-facts (facts) (ty-sequence (cdr forms)))
	  (values type (cons first rest))))))

(defun ty-if (e)
  (destructuring-bind (test then &optional (else nil else-p)) (cdr e)
    (let (test-type test2 after-test)
      (let ((*after-facts* '()))
	(multiple-value-setq (test-type test2) (ty test))
	(setq after-test *after-facts*))
      ;; while types are being found, only the branches the test's type, so
      ;; far, lets through: a flonum version's calls of itself, whose tests
      ;; its parameters' types decide, don't have the general procedure's
      ;; result type as well.  A type only grows, and a branch it comes to
      ;; let through is gone into then.
      (unless *emitting*
	(cond ((zerop test-type) (return-from ty-if (values 0 e)))
	      ((= test-type +false+)
	       (setq *after-facts* (append after-test *after-facts*))
	       (return-from ty-if (if else-p (with-facts (after-test) (ty else)) (values +all+ e))))
	      ((zerop (logand test-type +false+))
	       (setq *after-facts* (append after-test *after-facts*))
	       (return-from ty-if (with-facts (after-test) (ty then))))))
      ;; a test emitted as a constant (a predicate its argument's type
      ;; decides): only its branch
      (when (and *emitting* (constant-p test2))
	(return-from ty-if
	  (cond ((scheme-true-p (nth-value 1 (constant-p test2))) (ty then))
		(else-p (ty else))
		(t (values +all+ (cp-void))))))
      ;; what the test's calls say holds after the IF too
      (setq *after-facts* (append after-test *after-facts*))
      (multiple-value-bind (yes no) (test-facts test)
	(with-facts (after-test)
	  (multiple-value-bind (yes-bounds no-bounds) (test-bounds test)
	  (multiple-value-bind (then-type then2)
	      (let ((*after-facts* '()) (*bounds* (append yes-bounds *bounds*))) (with-facts (yes) (ty then)))
	    (multiple-value-bind (else-type else2)
		(if else-p
		    (let ((*after-facts* '()) (*bounds* (append no-bounds *bounds*))) (with-facts (no) (ty else)))
		    (values +all+ nil))
	      ;; where a flonum meets a value that may be boxed, SBCL would
	      ;; have the procedure it comes from return it boxed
	      (when (and *emitting* (not (subtype-p (logior then-type else-type) +flo+)))
		(when (eql then-type +flo+) (setq then2 (mark-flonum-results then2)))
		(when (and else-p (eql else-type +flo+)) (setq else2 (mark-flonum-results else2))))
	      (values (logior then-type else-type)
		      (list* (car e) test2 then2 (if else-p (list else2) '())))))))))))

(defun ty-lambda (e)
  "Lambda E rewritten; its parameters' types are known if it's a known
procedure's (from *PTYPES*) and else unknown.  A known procedure's body
type is joined into its result type."
  (let ((*after-facts* '()) (*bounds* '()))
    (multiple-value-bind (type body) (ty-sequence (cddr e))
      (let ((v (gethash e *known-lambdas*)))
	(when v
	  (setf (gethash v *rtypes-next*) (logior (gethash v *rtypes-next* 0) type)))
	(when (and *emitting* (not (and v (eql (gethash v *rtypes*) +flo+))))
	  (setq body (mapcar-last #'mark-flonum-results body))))
      (list* (car e) (cadr e) body))))

;;; Flonum results.  SBCL returns a flonum in a register from a local
;;; function if every function that might return in its place, by a tail
;;; call, returns one too.  So where a procedure that may return
;;; something else calls, in tail position, one whose result is always a
;;; flonum, the call is made an operand, (%cp-flonum-result (f x)), and so
;;; not a tail call.  That's one frame more, once: whatever F ends by
;;; calling returns flonums too.  Only where F's result is wanted
;;; somewhere, by a call that isn't a tail call: a loop's needn't be.

(defvar *flonum-results* (make-hash-table :test 'eq)
  "The known procedures' variables whose results are always flonums, and
used by some call that isn't a tail call.")

(defun mapcar-last (f list)
  (append (butlast list) (list (funcall f (car (last list))))))

(defun map-tail-forms (f e)
  "E with F's value of each form in tail position in it, a call or an
atom, in its place."
  (cond ((or (atom e) (quote-p e)) (funcall f e))
	((cp-lambda-p (car e))
	 (cons (list* (car (car e)) (cadr (car e))
		      (mapcar-last (lambda (x) (map-tail-forms f x)) (cddr (car e))))
	       (cdr e)))
	((or (not (symbolp (car e))) (vi (car e))) (funcall f e))
	(t (case (cp-keyword (car e))
	     (:if (list* (car e) (cadr e) (mapcar (lambda (x) (map-tail-forms f x)) (cddr e))))
	     (:begin (cons (car e) (mapcar-last (lambda (x) (map-tail-forms f x)) (cdr e))))
	     ((:letrec :letrec*)
	      (list* (car e) (cadr e) (mapcar-last (lambda (x) (map-tail-forms f x)) (cddr e))))
	     (t (funcall f e))))))

(defun mark-flonum-results (e)
  "E, a procedure's body or the whole form, its tail calls of
*FLONUM-RESULTS* made operands."
  (map-tail-forms
   (lambda (x)
     (cond ((atom x) x)
	   ((and (symbolp (car x)) (gethash (car x) *flonum-results*))
	    (incf *emit-count*)
	    (list (sym "%cp-flonum-result") x))
	   ;; what a type already wraps
	   ((and (equal (typed-name x) "%cp-assume-flonum")
		 (not (atom (cadr x))) (not (eq (cadr x) (mark-flonum-results (cadr x)))))
	    (mark-flonum-results (cadr x)))
	   (t x)))
   e))

(defun find-flonum-results (form)
  "Fill in *FLONUM-RESULTS* from *RTYPES*, for FORM."
  (clrhash *flonum-results*)
  (when (primitive-symbol-p (sym "%cp-flonum-result"))
    (let ((tail-calls (make-hash-table :test 'eq)))
      (labels ((note (body) (map-tail-forms (lambda (x) (when (consp x) (setf (gethash x tail-calls) t)) x) body))
	       (walk (e f)
		 (cond ((or (atom e) (quote-p e)))
		       (t (when (cp-lambda-p e) (funcall f e))
			  (when (symbolp (car e)) (funcall f e))
			  (loop for x on e while (consp x) do (walk (car x) f))))))
	(note form)
	(walk form (lambda (e) (when (cp-lambda-p e) (note (car (last e))))))
	(walk form (lambda (e)
		     (when (and (eql (gethash (car e) *rtypes*) +flo+) (not (gethash e tail-calls)))
		       (setf (gethash (car e) *flonum-results*) t))))))))


(defun decided-step (args types)
  "DECIDED-PREDICATE for (%cp-fixnum-step? v 'k)."
  (cond ((zerop (logand (car types) +fix+)) (if (zerop (car types)) nil qs:false))
	((fixnum-step-p (first args) (constant-value (second args))) t)))

(defun decided-predicate (name args types)
  "#t or #f if the type of the argument of a call of type predicate NAME
on ARGS, a variable or a constant, decides it; else NIL."
  (let ((entry (assoc name *predicate-types* :test #'string=)))
    (when (and entry (= (length args) 1)
	       (or (typed-variable-p (car args)) (constant-p (car args)))
	       (/= (car types) 0))
      (destructuring-bind (bits exact) (cdr entry)
	(cond ((and exact (subtype-p (car types) bits)) t)
	      ((zerop (logand (car types) bits)) qs:false))))))

(defun complex-operator (name types)
  "The operator for primitive NAME on arguments of TYPES if they are known
flonums and complex numbers of two, and it is open-coded on those
(INSTALL-CPTYPES-PRIMITIVES); else NIL."
  (flet ((kinds () (loop for type in types
			 collect (cond ((zerop type) nil)
				       ((subtype-p type +flo+) #\f)
				       ((subtype-p type +cflo+) #\c)))))
    (let ((full (cond ((member name '("+" "-" "*") :test #'equal)
		       (let ((kinds (kinds)))
			 (and (= (length kinds) 2) (notany #'null kinds) (member #\c kinds)
			      (format nil "%cp-~{~A~}~A" kinds name))))
		      ((and (member name '("real-part" "imag-part") :test #'equal) (equal (kinds) '(#\c)))
		       (format nil "%cp-~A" name))
		      ((and (equal name "make-rectangular") (equal (kinds) '(#\f #\f)))
		       "%cp-make-rectangular"))))
      (and full (sym full)))))

(defun simpler-guile-test (name types)
  "The standard primitive that Guile mode's NAME, on arguments of TYPES,
is when they can't be #nil: \"null?\", \"not\", or \"\" for the argument
itself.  Else NIL."
  (and types (null (cdr types)) (/= (car types) 0) (zerop (logand (car types) +other+))
       (cdr (assoc name '(("%guile-true" . "") ("%guile-null?" . "null?") ("%guile-not" . "not")) :test #'equal))))

(defun ty-call (e)
  (let ((op (car e)) (args (cdr e)))
    (cond
      ;; a let: its variables have their inits' types
      ((and (cp-lambda-p op) (proper-list-p (cadr op)) (= (length (cadr op)) (length args)))
       (let ((types-and-args nil) (facts nil))
	 (let ((*after-facts* '()))
	   (setq types-and-args (mapcar (lambda (a) (multiple-value-list (ty a))) args)
		 facts *after-facts*))
	 (setq *after-facts* (append facts *after-facts*))
	 (loop for v in (cadr op) for (type) in types-and-args
	       unless (assigned-p v) do (setf (gethash v *vtypes*) type))
	 (multiple-value-bind (type body) (with-facts (facts) (ty-sequence (cddr op)))
	   (values type (cons (list* (car op) (cadr op) body)
			      (mapcar (lambda (ta) (if *emitting* (emit-expression-type (second ta) (first ta)) (second ta)))
				      types-and-args))))))
      (t
       (let* ((types-and-args (mapcar (lambda (a) (multiple-value-list (ty a))) args))
	      (types (mapcar #'first types-and-args))
	      (args2 (mapcar #'second types-and-args))
	      (name (typed-name (list op)))
	      (op2 (cond ((not (symbolp op)) (nth-value 1 (ty op)))
			 (*emitting* (or (complex-operator name types) (standard-operator op types)))
			 (t op))))
	 (when (and (symbolp op) (gethash op *known*))
	   ;; a known procedure's call: its parameters get these types
	   (loop for p in (cadr (gethash op *known*)) for type in types
		 do (setf (gethash p *ptypes-next*) (logior (gethash p *ptypes-next* 0) type))))
	 (when (and name (listp *unpacked-stores*) (string= name "%cp-unpacked-set!"))
	   ;; what's stored, and where (WITH-UNPACKED-LOOPS)
	   (push (cons (fourth args) (third types)) *unpacked-stores*))
	 (when name
	   (setq *after-facts* (append (call-facts name args) *after-facts*)))
	 (let ((test (and *emitting* name (simpler-guile-test name types))))
	   (cond ((null test))
		 ((string= test "") (return-from ty-call (values (car types) (car args2))))
		 (t (setq op2 (sym test)))))
	 (let ((decided (and name
			     (cond ((string= name "%cp-fixnum-step?") (decided-step args types))
				   ((decided-comparison name args types))
				   (t (decided-predicate name args types))))))
	   (when decided
	     (return-from ty-call
	       (values (if (scheme-true-p decided) +true+ +false+) (cp-quote decided)))))
	 (values (cond (name (bounded-step-type name args
						      (or (integer-result-type name args types)
							  (primitive-result-type name types))))
		       ((and (symbolp op) (gethash op *known*)) (gethash op *rtypes* +all+))
		       (t +all+))
		 (cond ((and *emitting* name) (cons op2 (emit-argument-types name args2 types)))
		       ((and *emitting* (symbolp op) (gethash op *known*))
			(cons op2 (emit-call-types (gethash op *known*) args2)))
		       (t (cons op2 args2)))))))))

;;; ------------------------------------------------------------------
;;; Emitting

(defparameter *emitted-types*
  `((,+index+ "index") (,+fix+ "fixnum") (,+flo+ "flonum") (,+cflo+ "complex") (,+pair+ "pair") (,+int+ "integer")
    (,+vec+ "vector"))
  "Types worth telling SBCL, by the name of their %cp-the- primitive, a
part of another before it.")

(defun emitted-type (bits)
  (and (/= bits 0) (second (assoc-if (lambda (type) (subtype-p bits type)) *emitted-types*))))

(defparameter *typed-operations*
  '("car" "cdr" "+" "-" "*" "=" "<" ">" "<=" ">=" "zero?" "positive?" "negative?"
    "quotient" "remainder" "modulo" "abs" "max" "min" "vector-ref" "vector-set!" "vector-length")
  "Primitives whose arguments are worth wrapping in what a test narrowed.")

(defun emit-argument-types (name args types)
  (if (member name *typed-operations* :test #'string=)
      (mapcar (lambda (a type)
		(let ((narrowed (and (typed-variable-p a) (nth-value 1 (gethash a *facts*))
				     (emitted-type (gethash a *facts*)))))
		  (if (and narrowed (not (equal narrowed (emitted-type (base-type a)))))
		      (progn (incf *emit-count*)
			     (list (sym (concatenate 'string "%cp-assume-" narrowed)) a))
		      (emit-expression-type a type))))
	      args types)
      args))

(defun emit-expression-type (e type)
  "E, an expression (not a variable or constant) of TYPE, wrapped to tell
SBCL its type if that's a flonum or a fixnum: the result of a generic
operation (+, *, inexact, ...) that cptypes found is one, given to
another, or bound by a let (docs/optimizations.md, \"Plan\", item 3)."
  (let ((name (emitted-type type)))
    (if (and (member name '("flonum" "fixnum" "index" "complex" "vector") :test #'equal)
	     (consp e) (not (constant-p e)) (not (marker-wrapper-p e))
	     (not (cp-lambda-p e))
	     ;; a call, or a let (a flonum version's call, its arguments bound)
	     (or (and (symbolp (car e)) (not (cp-keyword (car e))))
		 (cp-lambda-p (car e))))
	(progn (incf *emit-count*)
	       (list (sym (concatenate 'string "%cp-assume-" name)) e))
	e)))

(defun emit-call-types (lambda args)
  "ARGS of a call of known procedure LAMBDA, each one that's a parameter of
a useful type wrapped to say so: as every call says it, SBCL knows the
parameter's type (and a loop variable's, where the translator makes a
self-call an assignment)."
  (loop for p in (cadr lambda) for a in args
	collect (let ((type (and (not (constant-p a)) (nth-value 1 (gethash p *ptypes*))
				 (emitted-type (gethash p *ptypes*)))))
		  (if (and type (not (equal (typed-name a)
					    (concatenate 'string "%cp-assume-" type))))
		      (progn (incf *emit-count*)
			     (list (sym (concatenate 'string "%cp-assume-" type)) a))
		      a))))

(defun emit-parameter-types (lambda)
  "LAMBDA with its parameters that have useful types rebound to themselves
declared so."
  (let ((typed (loop for p in (formals-list (cadr lambda))
		     for type = (and (proper-list-p (cadr lambda)) (not (assigned-p p))
				     (nth-value 1 (gethash p *ptypes*))
				     (emitted-type (gethash p *ptypes*)))
		     when type collect (list p (fresh-variable p) type))))
    (if (null typed)
	lambda
	(let* ((body (cddr lambda))
	       (marker (and (null (cdr body)) (consp (car body)) (eq (cp-keyword (car (car body))) :begin)
			    (name-marker-p (cadr (car body))) (cadr (car body))))
	       (inner (if marker (make-sequence-form (cddr (car body))) (make-sequence-form body)))
	       (rebound `((,(sym "lambda") ,(mapcar #'first typed) ,inner)
			  ,@(mapcar (lambda (x) (list (sym (concatenate 'string "%cp-the-" (third x))) (second x)))
				    typed))))
	  (incf *emit-count* (length typed))
	  (list (car lambda)
		(sublis (mapcar (lambda (x) (cons (first x) (second x))) typed) (cadr lambda))
		(if marker (list (sym "begin") marker rebound) rebound))))))

;;; ------------------------------------------------------------------
;;; Known procedures, and clones of the ones that escape

(defparameter *clone-size-limit* 2000
  "The biggest escaping procedure, in conses, cloned for its calls.")

(defun known-candidates (form)
  "A table of the variables of FORM bound once and for all to a lambda of
fixed arity, to the lambda; and a table of each one's references that
aren't calls with that many arguments."
  (let ((lambdas (make-hash-table :test 'eq))
	(escapes (make-hash-table :test 'eq)))
    (labels ((candidate (v init)
	       (when (and (not (assigned-p v)) (cp-lambda-p init) (proper-list-p (cadr init)))
		 (setf (gethash v lambdas) init)))
	     (walk (e)
	       (cond ((symbolp e) (setf (gethash e escapes) t))
		     ((atom e))
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:quote :primitive))
			((:set! :define) (walk (caddr e)))
			(:lambda (mapc #'walk (cddr e)))
			(:case-lambda (dolist (c (cdr e)) (mapc #'walk (cdr c))))
			((:letrec :letrec*)
			 (when (vi-lambda-letrec (vi (car (car (cadr e)))))
			   (dolist (b (cadr e)) (candidate (car b) (cadr b))))
			 (dolist (b (cadr e)) (walk (cadr b)))
			 (mapc #'walk (cddr e)))
			(t (mapc #'walk (cdr e)))))
		     (t
		      (when (and (cp-lambda-p (car e)) (proper-list-p (cadr (car e)))
				 (= (length (cadr (car e))) (length (cdr e))))
			(loop for v in (cadr (car e)) for a in (cdr e) do (candidate v a)))
		      (if (symbolp (car e))
			  ;; a call: an escape only with the wrong count
			  (let ((l (gethash (car e) lambdas)))
			    (when (and l (/= (length (cadr l)) (length (cdr e))))
			      (setf (gethash (car e) escapes) t)))
			  (walk (car e)))
		      (mapc #'walk (cdr e))))))
      (walk form))
    (values lambdas escapes)))

(defun alpha-copy (e)
  "E with every variable it binds renamed afresh."
  (let ((renames (make-hash-table :test 'eq)))
    (labels ((bind (v) (setf (gethash v renames) (fresh-variable v)))
	     (formals (f) (cond ((null f) nil)
				((symbolp f) (bind f))
				(t (cons (bind (car f)) (formals (cdr f))))))
	     (walk (e)
	       (cond ((symbolp e) (or (gethash e renames) e))
		     ((atom e) e)
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:quote :primitive) e)
			((:set! :define) (list (car e) (walk (cadr e)) (walk (caddr e))))
			(:lambda (let ((f (formals (cadr e)))) (list* (car e) f (mapcar #'walk (cddr e)))))
			(:case-lambda (cons (car e) (mapcar (lambda (c) (let ((f (formals (car c))))
									  (cons f (mapcar #'walk (cdr c)))))
							    (cdr e))))
			((:letrec :letrec*)
			 (let ((names (mapcar (lambda (b) (bind (car b))) (cadr e))))
			   (list* (car e) (mapcar (lambda (n b) (list n (walk (cadr b)))) names (cadr e))
				  (mapcar #'walk (cddr e)))))
			(t (cons (car e) (mapcar #'walk (cdr e))))))
		     (t (mapcar #'walk e)))))
      (walk e))))

(defun add-clones (form lambdas escapes)
  "FORM with each escaping known procedure of a letrec outside any
procedure cloned, the clone's calls made calls of the clone.  Second
value: the clones, (clone . original) each."
  (let ((clones '()) (budget (tree-size form)))
    (labels ((rewrite-letrec (e)
	       (let ((extra '()))
		 (dolist (b (cadr e))
		   (let ((v (car b)))
		     (when (and (gethash v lambdas) (gethash v escapes)
				(<= (tree-size (cadr b)) (min *clone-size-limit* budget)))
		       (decf budget (tree-size (cadr b)))
		       (let ((clone (fresh-variable v)))
			 (push (cons clone v) clones)
			 (push (list clone (alpha-copy (cadr b))) extra)))))
		 (list* (car e) (append (cadr e) (nreverse extra)) (cddr e))))
	     (walk (e)
	       ;; outside procedures: through lets, begins, ifs
	       (cond ((atom e) e)
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:letrec :letrec*)
			 (let ((e (if (vi-lambda-letrec (vi (car (car (cadr e))))) (rewrite-letrec e) e)))
			   (list* (car e) (cadr e) (mapcar #'walk (cddr e)))))
			((:begin :if) (cons (car e) (mapcar #'walk (cdr e))))
			((:set! :define) (list (car e) (cadr e) (walk (caddr e))))
			(t e)))
		     ((cp-lambda-p (car e))
		      (cons (list* (car (car e)) (cadr (car e)) (mapcar #'walk (cddr (car e))))
			    (mapcar #'walk (cdr e))))
		     (t (mapcar #'walk e)))))
      (let ((form (walk form)))
	(if (null clones)
	    (values form '())
	    (let ((redirect (make-hash-table :test 'eq)))
	      (dolist (c clones) (setf (gethash (cdr c) redirect) (car c)))
	      (values (map-calls (lambda (e)
				   (if (and (symbolp (car e)) (gethash (car e) redirect)
					    (= (length (cdr e)) (length (cadr (gethash (car e) lambdas)))))
				       (cons (gethash (car e) redirect) (cdr e))
				       e))
				 form
				 ;; an original calls originals: its arguments
				 ;; are of unknown types, and would spoil the clones'
				 (lambda (v) (gethash v redirect)))
		      clones)))))))

(defun map-calls (f e &optional skip)
  "E with F applied to each call in it (its parts done first), except in
the inits of letrec variables SKIP is true of."
  (labels ((walk (e)
	     (cond ((atom e) e)
		   ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		    (case (cp-keyword (car e))
		      ((:quote :primitive) e)
		      ((:set! :define) (list (car e) (cadr e) (walk (caddr e))))
		      (:lambda (list* (car e) (cadr e) (mapcar #'walk (cddr e))))
		      (:case-lambda (cons (car e) (mapcar (lambda (c) (cons (car c) (mapcar #'walk (cdr c)))) (cdr e))))
		      ((:letrec :letrec*)
		       (list* (car e) (mapcar (lambda (b)
						(list (car b) (if (and skip (funcall skip (car b))) (cadr b) (walk (cadr b)))))
					      (cadr e))
			      (mapcar #'walk (cddr e))))
		      (t (cons (car e) (mapcar #'walk (cdr e))))))
		   (t (funcall f (mapcar #'walk e))))))
    (walk e)))

(defun drop-clones (form drop)
  "FORM without the clones DROP ((clone . original) ...), their calls
made calls of the originals again."
  (let ((back (make-hash-table :test 'eq)))
    (dolist (c drop) (setf (gethash (car c) back) (cdr c)))
    (labels ((walk (e)
	       (cond ((symbolp e) (gethash e back e))
		     ((atom e) e)
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:quote :primitive) e)
			((:set! :define) (list (car e) (cadr e) (walk (caddr e))))
			(:lambda (list* (car e) (cadr e) (mapcar #'walk (cddr e))))
			(:case-lambda (cons (car e) (mapcar (lambda (c) (cons (car c) (mapcar #'walk (cdr c)))) (cdr e))))
			((:letrec :letrec*)
			 (list* (car e)
				(loop for b in (cadr e) unless (gethash (car b) back)
				      collect (list (car b) (walk (cadr b))))
				(mapcar #'walk (cddr e))))
			(t (cons (car e) (mapcar #'walk (cdr e))))))
		     (t (mapcar #'walk e)))))
      (walk form))))

(defun useful-clone-p (clone lambdas &optional flonums)
  "Whether CLONE's procedure, or a known one inside it, has a parameter
of an emitted type; or, if FLONUMS, one of flonums or complex numbers."
  (labels ((useful-type-p (type)
	     (let ((name (emitted-type type)))
	       (if flonums (member name '("flonum" "complex") :test #'equal) name)))
	   (useful-lambda-p (l)
	     (some (lambda (p) (and (not (assigned-p p)) (nth-value 1 (gethash p *ptypes*))
				    (useful-type-p (gethash p *ptypes*))))
		   (cadr l)))
	   (inside (e)
	     (cond ((atom e) nil)
		   ((quote-p e) nil)
		   ((and (cp-lambda-p e) (gethash e *known-lambdas*)) (or (useful-lambda-p e) (some #'inside (cddr e))))
		   (t (loop for x on e thereis (and (consp x) (inside (car x))))))))
    (let ((l (gethash clone lambdas)))
      ;; called at all (a clone whose calls cp0 inlined isn't), and of use
      (and l
	   (some (lambda (p) (/= 0 (gethash p *ptypes* 0))) (cadr l))
	   (inside l)))))

(defun useful-clones (clones lambdas)
  "Those of CLONES, variables, that are worth it: the useful ones
(USEFUL-CLONE-P), and those that lead to one that takes flonums, since an
original calls originals: (define (run n) (loop n 0.5)), itself with no
argument of a type worth knowing, called from outside every procedure."
  (let* ((useful (remove-if-not (lambda (c) (useful-clone-p c lambdas)) clones))
	 (leads (remove-if-not (lambda (c) (useful-clone-p c lambdas t)) useful)))
    (labels ((calls-p (e)
	       (cond ((atom e) nil)
		     ((quote-p e) nil)
		     (t (or (and (symbolp (car e)) (member (car e) leads))
			    (loop for x on e thereis (and (consp x) (calls-p (car x)))))))))
      (when leads
	(loop
	  (let ((more (remove-if-not (lambda (c)
				       (and (not (member c leads)) (gethash c lambdas)
					    (calls-p (cddr (gethash c lambdas)))))
				     clones)))
	    (unless more (return))
	    (setq leads (append more leads)
		  useful (union more useful))))))
    useful))

;;; ------------------------------------------------------------------
;;; The entry point

(defparameter *cptypes-iterations* 24
  "How many turns the types may take to settle; past that, nothing's known.")

(defun infer-types (form)
  "*KNOWN*, *PTYPES* and *RTYPES* filled in for FORM, from the empty
types to a fixed point; FORM's known-procedure candidates returned."
  (multiple-value-bind (lambdas escapes) (known-candidates form)
    (dolist (table (list *known* *ptypes* *vtypes* *facts* *rtypes* *known-lambdas*))
      (clrhash table))
    (loop for v being the hash-keys of lambdas using (hash-value l)
	  unless (gethash v escapes)
	    do (setf (gethash v *known*) l (gethash l *known-lambdas*) v (gethash v *rtypes*) 0)
	       (dolist (p (cadr l)) (setf (gethash p *ptypes*) 0)))
    (let ((converged nil))
      (loop repeat *cptypes-iterations*
	    do (let ((*ptypes-next* (make-hash-table :test 'eq))
		     (*rtypes-next* (make-hash-table :test 'eq)))
		 (clrhash *vtypes*)
		 (ty form)
		 (let ((changed nil))
		   (loop for table in (list *ptypes* *rtypes*)
			 for next in (list *ptypes-next* *rtypes-next*)
			 do (loop for p being the hash-keys of table using (hash-value old)
				  do (let ((new (logior old (gethash p next 0))))
				       (unless (= new old) (setf changed t (gethash p table) new)))))
		   (unless changed (setq converged t) (return)))))
      (unless converged
	(loop for p being the hash-keys of *ptypes* do (setf (gethash p *ptypes*) +all+))
	(loop for v being the hash-keys of *rtypes* do (setf (gethash v *rtypes*) +all+))))
    lambdas))

(defun cptypes (form)
  "FORM, cp0's output, with the types found told to SBCL (see above)."
  (setq form (with-unpacked-loops form))	; src/cpunpack.lisp
  (multiple-value-bind (lambdas escapes) (known-candidates form)
    (multiple-value-bind (form clones) (add-clones form lambdas escapes)
      ;; the clones' variables, and the known procedures again
      (clrhash *vi*)
      (analyze form)
      (let ((*known* (make-hash-table :test 'eq))
	    (*ptypes* (make-hash-table :test 'eq))
	    (*vtypes* (make-hash-table :test 'eq))
	    (*facts* (make-hash-table :test 'eq))
	    (*rtypes* (make-hash-table :test 'eq))
	    (*known-lambdas* (make-hash-table :test 'eq))
	    (*bounds* '())
	    (*after-facts* '())
	    (*emit-count* 0))
	(let ((lambdas (infer-types form)))
	  ;; useless clones go
	  (let* ((useful (useful-clones (mapcar #'car clones) lambdas))
		 (drop (remove-if (lambda (c) (member (car c) useful)) clones)))
	    (when drop
	      (setq form (drop-clones form drop))
	      (dolist (c drop) (remhash (car c) *known*)))))
	;; flonum versions, and the types again with them
	(let ((candidates (and (flonum-versions-p) (flonum-version-candidates form))))
	  (when candidates
	    (setq form (add-typed-versions form candidates :flonum))
	    (clrhash *vi*)
	    (analyze form)
	    (infer-types form)))
	(when (flonum-expressions-p)
	  (let ((new (add-flonum-expressions form)))
	    (unless (eq new form)
	      (setq form new)
	      (clrhash *vi*)
	      (analyze form)
	      (infer-types form))))
	(let ((candidates (and (fixnum-versions-p) (fixnum-version-candidates form))))
	  (when candidates
	    (setq form (add-typed-versions form candidates :fixnum))
	    (clrhash *vi*)
	    (analyze form)
	    (infer-types form)))
	(clrhash *vtypes*)
	(let ((*emitting* t) (*ptypes-next* (make-hash-table :test 'eq))
	      (*rtypes-next* (make-hash-table :test 'eq)))
	  (find-flonum-results form)
	  (mark-flonum-results (nth-value 1 (ty form))))))))

;;; ------------------------------------------------------------------
;;; Flonum versions
;;;
;;; A known procedure with a parameter used in arithmetic with a flonum,
;;; but not known to be one -- the loop of
;;;
;;;   (define (run n) (let loop ((i n) (sum 0.)) (if (< i 0.) sum (loop (- i 1.) (+ i sum)))))
;;;
;;; whose n comes from outside -- gets a copy, its flonum version, for
;;; calls with flonums there.  Each call of the procedure tests those
;;; arguments, (flonum? x), and calls the version if they all are, else
;;; the procedure itself.  In the version, a call whose arguments are
;;; surely flonums (the loop's own calls, here) is emitted without the
;;; test (DECIDED-PREDICATE), so that a loop once in stays in, its
;;; variables unboxed; in the procedure, a call tests each time, and goes
;;; over to the version when the arguments become flonums.  Hawk's
;;; tracing JIT specializes a trace on the types it sees at run time;
;;; this is that ahead of time, for flonums, whose boxing costs most.

(defparameter *flonum-version-size-limit* 1500
  "The biggest procedure, in conses, given a flonum version.")

(defvar *flonum-versions* :unset
  "Whether to make flonum versions: QUASISCHEME_FLONUM_VERSIONS=0 says not.")

#+sbcl (pushnew (lambda () (setq *flonum-versions* :unset)) sb-ext:*init-hooks*)

(defun flonum-versions-p ()
  (when (eq *flonum-versions* :unset)
    (setq *flonum-versions* (not (equal (uiop:getenv "QUASISCHEME_FLONUM_VERSIONS") "0"))))
  (and *flonum-versions* (primitive-symbol-p (sym "%cp-flonum?"))))

(defparameter *flonum-expression-limit* 40
  "The most operations of an expression made twice.")

(defvar *flonum-expressions* :unset
  "Whether to make them: QUASISCHEME_FLONUM_EXPRESSIONS=0 says not.")

(defvar *flonum-expression-count* 0 "How many were made twice, for the tests.")

#+sbcl (pushnew (lambda () (setq *flonum-expressions* :unset)) sb-ext:*init-hooks*)

(defun flonum-expressions-p ()
  (when (eq *flonum-expressions* :unset)
    (setq *flonum-expressions* (not (equal (uiop:getenv "QUASISCHEME_FLONUM_EXPRESSIONS") "0"))))
  (and *flonum-expressions* (primitive-symbol-p (sym "%cp-flonum?"))))

(defparameter *flonum-arithmetic* '("+" "-" "*" "/" "<" ">" "<=" ">=" "=" "max" "min"))

(defun flonum-operand-p (e)
  "Whether E is a flonum constant or a variable known to hold flonums."
  (or (typep (constant-value e) 'double-float)
      (and (typed-variable-p e) (/= (base-type e) 0) (subtype-p (base-type e) +flo+))))

(defun flonum-evidence-p (p body)
  "Whether variable P is an operand of arithmetic in BODY beside a flonum."
  (labels ((walk (e)
	     (cond ((atom e) nil)
		   ((quote-p e) nil)
		   ((and (member (typed-name e) *flonum-arithmetic* :test #'equal)
			 (member p (cdr e))
			 (some #'flonum-operand-p (cdr e)))
		    t)
		   (t (loop for x on e thereis (and (consp x) (walk (car x))))))))
    (walk body)))

(defun letrec-bound-variables (form)
  "The variables FORM's letrecs bind, each with what it's bound to."
  (let ((bound (make-hash-table :test 'eq)))
    (labels ((scan (e)
	       (cond ((atom e))
		     ((quote-p e))
		     (t (when (and (symbolp (car e)) (member (cp-keyword (car e)) '(:letrec :letrec*)))
			  (dolist (b (cadr e)) (when (consp b) (setf (gethash (car b) bound) (cadr b)))))
			(loop for x on e while (consp x) do (scan (car x)))))))
      (scan form))
    bound))

(defun flonum-version-candidates (form)
  "((v lambda params) ...): FORM's known procedures worth a flonum
version (see above), each with the parameters its calls test; only a
letrec's, beside which the version goes.  One that escapes (a module's
exported procedure, every definition of a Guile file) is worth it too, for
the calls of it that are in FORM: the parameters of what escapes may be
anything."
  (let ((candidates '())
	(letrec-bound (letrec-bound-variables form))
	(likely (if (flonum-expressions-p)
		    (nth-value 2 (find-flonum-expressions form))
		    (make-hash-table))))
    (maphash (lambda (v l)
	       (when (and (<= (tree-size l) *flonum-version-size-limit*)
			  (gethash v letrec-bound))
		 (let ((params (remove-if-not
				(lambda (p)
				  (let ((type (gethash p *ptypes* 0)))
				    (and (not (assigned-p p))
					 (logtest type +flo+) (not (subtype-p type +flo+))
					 (or (gethash p likely) (flonum-evidence-p p (cddr l))))))
				(cadr l))))
		   (when params (push (list v l params) candidates)))))
	     *known*)
    (let ((called nil))
      (maphash (lambda (v l)
		 (when (and (not (gethash v *known*)) (not (assigned-p v))
			    (cp-lambda-p l) (listp (cadr l)) (cadr l) (null (cdr (last (cadr l))))
			    (<= (tree-size l) *flonum-version-size-limit*))
		   (let ((params (remove-if-not
				  (lambda (p) (and (not (assigned-p p))
						   (or (gethash p likely) (flonum-evidence-p p (cddr l)))))
				  (cadr l))))
		     (when params
		       (unless called
			 (setq called (make-hash-table :test 'eq))
			 (map-calls (lambda (e)
				      (when (symbolp (car e)) (setf (gethash (car e) called) t))
				      e)
				    form))
		       (when (gethash v called) (push (list v l params) candidates))))))
	       letrec-bound))
    candidates))

;;; Flonum expressions
;;;
;;; (- (* wr (vector-ref v j)) (* wi (vector-ref v k))) works on what may
;;; be any numbers, so each of its results is boxed.  Where it's likely
;;; that they're all flonums, the expression is made twice, its operands
;;; evaluated first:
;;;
;;;   (let ((a (vector-ref v j)) (b (vector-ref v k)))
;;;     (if (if (flonum? wr) ... #f)
;;;         (- (* wr a) (* wi b))		; all on flonums: one box, the result's
;;;         (- (* wr a) (* wi b))))		; as before
;;;
;;; It's likely if an operand is a flonum constant, or known to be a
;;; flonum, or what sqrt, sin and the like return, or is an operand in
;;; another expression where it's likely: (vector-ref v j) again, or the
;;; same variable; and if it's the argument of sqrt or the like, or a sum
;;; of two products or more, or of two operations in a program that has
;;; flonums in it.  An expression grows to twice its size, with no copies
;;; of what is around it.
;;;
;;; The value of (let ((t (- (* wr a) (* wi b)))) ...) is needed boxed only
;;; if something other than another such expression uses it.  If nothing
;;; does, T is two variables: fg, #f where the expression's operands were
;;; all flonums and its value where they weren't, and ff, the flonum, which
;;; the host can keep in a register:
;;;
;;;   (let ((fg (if (if (flonum? a) ...) #f (- (* wr a) (* wi b)))))
;;;     (let ((ff (if fg 0.0 (- (* wr a) (* wi b)))))
;;;       ... (if (if (flonum? c) (not fg) #f) (+ c ff) (+ c (if fg fg ff)))))

(defun arithmetic-node-p (e)
  "Whether E is a call of +, -, * or / on one argument or more, or of abs or square."
  (and (consp e) (cdr e) (proper-list-p e)
       (or (member (typed-name e) '("+" "-" "*" "/") :test #'equal)
	   (and (null (cddr e)) (member (typed-name e) '("abs" "square") :test #'equal)))))

(defun comparison-node-p (e)
  (and (consp e) (proper-list-p e)
       (or (and (= (length e) 3)
		(member (typed-name e) '("<" ">" "<=" ">=" "=") :test #'equal))
	   (and (= (length e) 2)
		(member (typed-name e) '("zero?" "positive?" "negative?") :test #'equal)))))

(defun expression-operands (e)
  "The operands of arithmetic expression E, in order, and how many
operations it is; NIL and 0 if an operand that may have an effect comes
after an operation is done, which might have been an error first."
  (let ((operands '()) (operations 0) (done nil))
    (labels ((walk (x)
	       (if (or (arithmetic-node-p x) (and (eq x e) (comparison-node-p x)))
		   (progn (mapc #'walk (cdr x))
			  (incf operations (max 1 (- (length x) 2)))
			  (setq done t))
		   (progn (when (and done (not (quiet-p x)))
			    (return-from expression-operands (values '() 0)))
			  (push x operands)))))
      (walk e))
    (values (nreverse operands) operations)))

(defun quiet-p (e)
  "Whether E has no effect, though it may be an error."
  (cond ((atom e) t)
	((quote-p e) t)
	(t (let ((name (typed-name e)))
	     (and (or (primitive-in-p name :pure) (primitive-in-p name :fold)
		      (member name '("vector-ref" "car" "cdr" "cadr" "cddr" "caddr" "vector-length" "string-ref"
				     "string-length" "sqrt" "sin" "cos" "tan" "atan" "exp" "log" "abs"
				     "r7rs:record-ref" "%cp-record-field" "fl+" "fl-" "fl*" "fl/")
			      :test #'equal))
		  (every #'quiet-p (cdr e)))))))

(defun operand-type (x)
  "What's known of operand X's type."
  (cond ((typed-variable-p x) (base-type x))
	((constant-p x) (datum-type (constant-value x)))
	((atom x) +all+)
	(t (let ((name (typed-name x)))
	     (if name
		 (primitive-result-type name (mapcar #'operand-type (cdr x)))
		 +all+)))))

(defun flonum-type-p (type) (and (/= type 0) (subtype-p type +flo+)))

(defun let-p (e)
  "Whether E is ((lambda (v ...) body ...) init ...)."
  (and (consp e) (cp-lambda-p (car e)) (proper-list-p e) (proper-list-p (cadr (car e)))
       (= (length (cadr (car e))) (length (cdr e)))))

(defun find-flonum-expressions (form &optional weakly)
  "Three tables: FORM's likely flonum expressions, each with its operands;
the variables to keep in two halves, each with the halves' names; and what
is likely a flonum.  WEAKLY: two operations on unknown operands are
enough, in a form that has a flonum in it.  *PTYPES* and *VTYPES* are
FORM's."
  (let ((expressions '())
	(operands-of (make-hash-table :test 'eq))
	(lets '())				; (variable . init)
	(uses (make-hash-table :test 'eq))	; let variable -> number of occurrences
	(likely (make-hash-table :test 'equal))
	(chosen (make-hash-table :test 'eq))	; expression -> its operands
	(splits (make-hash-table :test 'eq))	; let variable -> (generic flonum)
	(constants nil))			; whether FORM has a flonum in it
    (labels ((find-in (e)
	       (cond ((symbolp e) (when (gethash e uses) (incf (gethash e uses))))
		     ((constant-p e) (when (typep (constant-value e) 'double-float) (setq constants t)))
		     ((or (atom e) (quote-p e)))
		     ((or (arithmetic-node-p e) (comparison-node-p e))
		      (multiple-value-bind (operands operations) (expression-operands e)
			(cond ((<= 1 operations *flonum-expression-limit*)
			       (push (cons e operands) expressions)
			       (setf (gethash e operands-of) operands)
			       (mapc #'find-in operands))
			      (t (mapc #'find-in (cdr e))))))
		     (t (when (and (member (typed-name e) '("sqrt" "sin" "cos" "tan" "atan" "exp" "log")
					   :test #'equal)
				   (consp (cdr e)))
			  (setf (gethash (cadr e) likely) t))
			(when (let-p e)
			  (loop for v in (cadr (car e)) for init in (cdr e)
				when (typed-variable-p v)
				  do (push (cons v init) lets)
				     (setf (gethash v uses) -1))) ; its binding is one
			(loop for x on e while (consp x) do (find-in (car x))))))
	     (evidence-p (x)
	       (or (gethash x likely)
		   (flonum-type-p (operand-type x))
		   (member (typed-name x)
			   '("sqrt" "sin" "cos" "tan" "atan" "exp" "log" "inexact" "exact->inexact")
			   :test #'equal)))
	     (sum-of-products-p (e)
	       ;; as of coordinates and matrices
	       (and (member (typed-name e) '("+" "-") :test #'equal)
		    (<= 2 (count-if (lambda (x) (and (arithmetic-node-p x) (equal (typed-name x) "*")
						     (notany #'constant-p (cdr x))))
				    (cdr e)))))
	     (any-operands-p (operands)
	       ;; nothing that says integers
	       (every (lambda (o) (or (evidence-p o)
				      (and (not (constant-p o)) (not (subtype-p (operand-type o) +int+)))))
		      operands))
	     (maybe-flonum-p (x) (logtest (operand-type x) +flo+))
	     (tested-p (o)
	       (let ((type (operand-type o)))
		 (not (or (constant-p o) (flonum-type-p type) (subtype-p type +int+)))))
	     (worth-it-p (operands)
	       (and (every (lambda (o) (or (constant-p o) (subtype-p (operand-type o) +int+) (maybe-flonum-p o)))
			   operands)
		    (<= 1 (count-if #'tested-p operands) 12)))
	     (mark (x)
	       (when (and (not (constant-p x)) (maybe-flonum-p x) (not (gethash x likely)))
		 (setf (gethash x likely) t))))
      (find-in form)
      (loop with changed = t
	    while changed
	    do (setq changed nil)
	       (loop for x in expressions
		     for (e . operands) = x
		     when (and (not (gethash e chosen))
			       (or (gethash e likely) (sum-of-products-p e) (some #'evidence-p operands)
				   (and weakly constants (> (nth-value 1 (expression-operands e)) 1)
					(any-operands-p operands))))
		       do (setf (gethash e chosen) operands changed t)
			  (mapc #'mark operands))
	       (loop for (v . init) in lets
		     do (cond ((gethash v likely)
			       (let ((operands (gethash init operands-of)))
				 (when (and operands (not (gethash init chosen)))
				   (setf (gethash init chosen) operands changed t)
				   (mapc #'mark operands))))
			      ((and (gethash init chosen) (arithmetic-node-p init) (mark v))
			       (setq changed t)))))
      (maphash (lambda (e operands) (unless (worth-it-p operands) (remhash e chosen))) chosen)
      ;; a variable that holds one's value, and is an operand of others
      ;; only, is kept unboxed
      (maphash (lambda (e operands)
		 (declare (ignore e))
		 (dolist (o operands) (when (and (symbolp o) (gethash o uses)) (decf (gethash o uses)))))
	       chosen)
      (loop for (v . init) in lets
	    when (and (eql (gethash v uses) 0) (gethash init chosen) (arithmetic-node-p init))
	      do (setf (gethash v splits) (list (make-lexical "fg") (make-lexical "ff")))))
    (values chosen splits likely)))

(defun add-flonum-expressions (form)
  "FORM with its likely flonum expressions made twice, or FORM itself if
there are none.  *PTYPES* and *VTYPES* are FORM's."
  (multiple-value-bind (chosen splits) (find-flonum-expressions form t)
    (labels ((all-of (tests)
	       (if (cdr tests)
		   (list (sym "if") (car tests) (all-of (cdr tests)) (cp-quote qs:false))
		   (car tests)))
	     (split (e operands continue)
	       ;; CONTINUE is given the test, E on flonums and E as it was
	       (incf *flonum-expression-count*)
	       (let* ((bindings '()) (tests '())
		      (replaced
			(loop for o in operands
			      for halves = (and (symbolp o) (gethash o splits))
			      collect
			      (cond ((constant-p o) (cons o o))
				    (halves
				     (pushnew (list (sym "not") (first halves)) tests :test #'equal)
				     ;; the sum with -0.0 is a value of its own, boxed
				     ;; here, so SBCL keeps the variable unboxed
				     (cons (second halves)
					   `(,(sym "if") ,(first halves) ,(first halves)
					     (,(sym "%cp-flonum-result") ,(second halves)))))
				    (t (let ((name (if (typed-variable-p o)
						       o
						       (let ((tmp (make-lexical "fe")))
							 (push (list tmp (rewrite o)) bindings)
							 tmp))))
					 (if (tested-p* o)
					     (progn
					       (pushnew (list (sym "%cp-flonum?") name) tests :test #'equal)
					       (cons (list (sym "%cp-assume-flonum") name) name))
					     (cons name name)))))))
		      (rest nil))
		 (labels ((rebuild (x)
			    (if (or (arithmetic-node-p x) (and (eq x e) (comparison-node-p x)))
				(cons (car x) (mapcar #'rebuild (cdr x)))
				(pop rest)))
			  (with (replaced) (setq rest replaced) (rebuild e)))
		   (let ((body (funcall continue (all-of (nreverse tests))
					(with (mapcar #'car replaced)) (with (mapcar #'cdr replaced)))))
		     (setq bindings (nreverse bindings))
		     (if bindings
			 `((,(sym "lambda") ,(mapcar #'first bindings) ,body) ,@(mapcar #'second bindings))
			 body)))))
	     (tested-p* (o)
	       (let ((type (operand-type o)))
		 (not (or (flonum-type-p type) (subtype-p type +int+)))))
	     (rewrite (e)
	       (cond ((or (atom e) (quote-p e)) e)
		     ((gethash e chosen)
		      (split e (gethash e chosen)
			     (lambda (test flonums any) `(,(sym "if") ,test ,flonums ,any))))
		     ((and (let-p e) (some (lambda (v) (gethash v splits)) (cadr (car e))))
		      ;; one binding at a time, in order: every variable is
		      ;; bound once, so no init sees another's
		      (car (split-let (cadr (car e)) (cdr e) (cddr (car e)))))
		     (t (rewrite-rest e))))
	     (split-let (vars inits body)
	       ;; the forms of a let's body
	       (if (null vars)
		   (rewrite-rest body)
		   (flet ((others () (split-let (cdr vars) (cdr inits) body)))
		     (list
		      (if (gethash (car vars) splits)
			  (destructuring-bind (generic flonum) (gethash (car vars) splits)
			    (split (car inits) (gethash (car inits) chosen)
				   (lambda (test flonums any)
				     `((,(sym "lambda") (,generic)
					((,(sym "lambda") (,flonum) ,@(others))
					 (,(sym "if") ,generic ,(cp-quote 0d0) ,flonums)))
				       (,(sym "if") ,test ,(cp-quote qs:false) ,any)))))
			  `((,(sym "lambda") (,(car vars)) ,@(others)) ,(rewrite (car inits))))))))
	     (rewrite-rest (l)
	       (if (consp l)
		   (let ((a (rewrite (car l))) (d (rewrite-rest (cdr l))))
		     (if (and (eq a (car l)) (eq d (cdr l))) l (cons a d)))
		   l)))
      (rewrite form))))

;;; Fixnum versions, likewise, of loops and recursive procedures that
;;; step a parameter by a constant:
;;;
;;;   (define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
;;;
;;; In the version n is a fixnum, tested before the call: (- n 1)'s test,
;;; (%cp-fixnum-step? n -1), is that n is a fixnum and not the least one,
;;; which goes too where a test of n has shown it (FIXNUM-STEP-P), as
;;; (< n 2) does here, so that n is never tested in fib's version.  The
;;; procedure itself doesn't go to its version again: it's for numbers
;;; that aren't fixnums.

(defparameter *fixnum-version-size-limit* 300
  "The biggest procedure, in conses, given a fixnum version.")

(defvar *fixnum-versions* :unset
  "Whether to make fixnum versions: QUASISCHEME_FIXNUM_VERSIONS=0 says not.")

#+sbcl (pushnew (lambda () (setq *fixnum-versions* :unset)) sb-ext:*init-hooks*)

(defun fixnum-versions-p ()
  (when (eq *fixnum-versions* :unset)
    (setq *fixnum-versions* (not (equal (uiop:getenv "QUASISCHEME_FIXNUM_VERSIONS") "0"))))
  (and *fixnum-versions* (primitive-symbol-p (sym "%cp-fixnum?"))))

(defun step-of (e)
  "CONSTANT-STEP of the expression E."
  (let ((name (and (consp e) (typed-name e))))
    (if name (constant-step name (cdr e)) nil)))

(defun self-calls (v l)
  "The calls of V in its own lambda L that aren't tail calls, and those
that are."
  (let ((calls '()))
    (labels ((walk (e)
	       (unless (or (atom e) (quote-p e))
		 (when (eq (car e) v) (push e calls))
		 (loop for x on e while (consp x) do (walk (car x)))))
	     (tail-calls (e)
	       (cond ((or (atom e) (quote-p e)) '())
		     ((eq (car e) v) (list e))
		     ((cp-lambda-p (car e)) (tail-calls (car (last (car e)))))
		     ((or (not (symbolp (car e))) (vi (car e))) '())
		     (t (case (cp-keyword (car e))
			  (:if (mapcan #'tail-calls (cddr e)))
			  ((:begin :letrec :letrec*) (tail-calls (car (last e))))
			  (t '()))))))
      (walk (cons nil (cddr l)))
      (let ((tail-calls (tail-calls (car (last l)))))
	(values (set-difference calls tail-calls :test #'eq) tail-calls)))))

(defun stepped-parameters (v l)
  "The parameters of V's lambda L that a call of V in it gives
themselves, a small constant more or less, and every such call one of
these again, such a step, or a fixnum: what needs only the test before a
step in a version of V.  None of a procedure that's a loop and recursive
as well: its version would leave for V in a tail call, and SBCL's
returns are slower then (QS-ONE-SELF-CALL-P in src/sbcl-vops.lisp)."
  (multiple-value-bind (calls tail-calls) (self-calls v l)
    (let* ((params (cadr l))
	   (all (append calls tail-calls))
	   (stepped (and (or (null calls) (null tail-calls))
			 (loop for c in all always (= (length (cdr c)) (length params)))
			 (loop for p in params for i from 1
			       when (loop for c in all thereis (eq p (step-of (nth i c))))
				 collect p))))
      (loop for kept = (loop for p in params for i from 1
			     when (and (member p stepped)
				       (loop for c in all for a = (nth i c)
					     always (or (member (step-of a) stepped)
							(member a stepped)
							(typep (constant-value a) 'fixnum))))
			       collect p)
	    until (= (length kept) (length stepped))
	    do (setq stepped kept))
      stepped)))

(defun fixnum-version-candidates (form)
  "FLONUM-VERSION-CANDIDATES for fixnum versions.  Of nested ones only
the innermost: a version is a copy, with all that's in it."
  (let ((candidates '())
	(letrec-bound (letrec-bound-variables form)))
    (maphash (lambda (v l)
	       (when (and (<= (tree-size l) *fixnum-version-size-limit*)
			  (gethash v letrec-bound))
		 (let ((params (remove-if-not
				(lambda (p)
				  (let ((type (gethash p *ptypes* 0)))
				    (and (logtest type +fix+) (not (subtype-p type +fix+)))))
				(stepped-parameters v l))))
		   (when params (push (list v l params) candidates)))))
	     *known*)
    (labels ((holds-another-p (e l)
	       (and (consp e)
		    (or (and (not (eq e l)) (find e candidates :key #'second :test #'eq))
			(loop for x on e while (consp x) thereis (holds-another-p (car x) l))))))
      (remove-if (lambda (c) (holds-another-p (second c) (second c))) candidates))))

(defun add-typed-versions (form candidates kind)
  "FORM with each of CANDIDATES given its version, KIND :FLONUM or
:FIXNUM, beside it in its letrec, and each call of it testing its
arguments (see above)."
  (let* ((versions (make-hash-table :test 'eq))
	 (fixnum (eq kind :fixnum))
	 (type-p (sym (if fixnum "%cp-fixnum?" "%cp-flonum?")))
	 (assume (sym (if fixnum "%cp-assume-fixnum" "%cp-assume-flonum")))
	 (if-name (sym "if")))
    (dolist (c candidates)
      (destructuring-bind (v l params) c
	(let ((version (fresh-variable v)))
	  (setf (gethash version *typed-versions*) t
		(gethash v versions)
		(list version (length (cadr l))
		      (mapcar (lambda (p) (position p (cadr l))) params))))))
    (labels ((test-of (a)
	       (multiple-value-bind (v k) (and fixnum (step-of a))
		 (if v
		     (list (sym "%cp-fixnum-step?") v (cp-quote k))
		     (list type-p a))))
	     (tested (e)
	       ;; a call of a procedure with a version: its arguments tested
	       (let ((entry (and (symbolp (car e)) (gethash (car e) versions))))
		 (if (or (null entry) (/= (length (cdr e)) (second entry))
			 ;; a constant that isn't for the version
			 (loop for i in (third entry) for a = (nth i (cdr e))
			       thereis (and (constant-p a)
					    (not (typep (constant-value a) (if fixnum 'fixnum 'double-float))))))
		     e
		     (let* ((bindings '())
			    (positions (third entry))
			    (args (loop for a in (cdr e) for i from 0
					collect (if (or (constant-p a) (typed-variable-p a)
							(and fixnum (member i positions) (step-of a)))
						    a
						    (let ((tmp (make-lexical "fv")))
						      (push (list tmp a) bindings)
						      tmp))))
			    (test `(,if-name
				    ,(reduce (lambda (pos rest)
					       (let ((test (test-of (nth pos args))))
						 (if rest `(,if-name ,test ,rest ,(cp-quote qs:false)) test)))
					     positions :from-end t :initial-value nil)
				    ,(cons (first entry)
					   (loop for a in args for i from 0
						 collect (if (and (member i positions) (not (constant-p a)))
							     (list assume a)
							     a)))
				    ,(cons (car e) args))))
		       (if bindings
			   (let ((bindings (nreverse bindings)))
			     `((,(sym "lambda") ,(mapcar #'first bindings) ,test) ,@(mapcar #'second bindings)))
			   test)))))
	     (untested (e version)
	       ;; E with VERSION's calls and their tests gone
	       (cond ((atom e) e)
		     ((quote-p e) e)
		     ((and (eq (car e) if-name) (consp (third e)) (eq (car (third e)) version))
		      (untested (fourth e) version))
		     (t (loop for x on e while (consp x) collect (untested (car x) version)))))
	     (add (e)
	       ;; each letrec with a versioned procedure: the version added
	       (cond ((atom e) e)
		     ((quote-p e) e)
		     ((and (symbolp (car e)) (member (cp-keyword (car e)) '(:letrec :letrec*)))
		      (let ((bindings (mapcar (lambda (b) (list (car b) (add (cadr b)))) (cadr e))))
			(list* (car e)
			       (loop for (v init) in bindings
				     for version = (first (gethash v versions))
				     collect (list v (if (and version fixnum (cp-lambda-p init)) (untested init version) init))
				     when (and version (cp-lambda-p init))
				       collect (list version (alpha-copy init)))
			       (mapcar #'add (cddr e)))))
		     (t (let ((a (add (car e))) (d (if (consp (cdr e)) (add (cdr e)) (cdr e))))
			  (if (and (eq a (car e)) (eq d (cdr e))) e (cons a d)))))))
      (add (map-calls #'tested form)))))

;;; ------------------------------------------------------------------
;;; The primitives the emitted code calls

(defun install-cptypes-primitives ()
  (let ((names '()))
    (loop for (name type) in `(("index" (integer 0 ,(1- +index-limit+))) ("fixnum" fixnum) ("flonum" double-float) ("complex" (complex double-float))
			       ("pair" cons) ("integer" integer) ("vector" simple-vector))
	  do (dolist (kind '("the" "assume"))
	       (let* ((full (concatenate 'string "%cp-" kind "-" name))
		      (type type)
		      (op (if (string= kind "the") 'the #+sbcl 'sb-ext:truly-the #-sbcl 'the)))
		 (push full names)
		 (host-set! full (lambda (x) x))
		 (set-compiler-macro (location (sym full))
		       (lambda (form env)
			 (declare (ignore env))
			 (if (and (consp form) (not (eq (car form) 'funcall)) (= (length form) 2))
			     `(,op ,type ,(second form))
			     form))))))
    ;; X, a flonum, as an operand (MARK-FLONUM-RESULTS): X + -0.0 is X, for
    ;; every flonum, and SBCL leaves it so
    (push "%cp-flonum-result" names)
    (host-set! "%cp-flonum-result" (lambda (x) x))
    (set-compiler-macro (location (sym "%cp-flonum-result"))
	  (lambda (form env)
	    (declare (ignore env))
	    (if (and (consp form) (not (eq (car form) 'funcall)) (= (length form) 2))
		#+sbcl `(+ (sb-ext:truly-the double-float ,(second form)) -0d0)
		#-sbcl `(the double-float ,(second form))
		form)))
    ;; arithmetic on complex numbers of two flonums (COMPLEX-OPERATOR), by
    ;; their parts, as GENERIC+ and so on do it (src/numbers.lisp)
    (macrolet ((def (name lambda-list form)
		 `(progn
		    (push ,name names)
		    (host-set! ,name (lambda ,(mapcar #'first lambda-list) ,form))
		    (set-compiler-macro (location (sym ,name))
			  (lambda (form env)
			    (declare (ignore env))
			    (if (and (consp form) (not (eq (car form) 'funcall)) (= (length form) ,(1+ (length lambda-list))))
				(let ,(loop for (v) in lambda-list collect `(,v (gensym)))
				  (list 'let (list ,@(loop for (v type) in lambda-list for i from 1
							   collect `(list ,v (list #+sbcl 'sb-ext:truly-the #-sbcl 'the ',type (nth ,i form)))))
					(sublis (list ,@(loop for (v) in lambda-list collect `(cons ',v ,v))) ',form)))
				form))))))
      (macrolet ((c (name lambda-list form)
		   `(def ,name ,(mapcar (lambda (v k) (list v (if (eql k #\c) '(complex double-float) 'double-float)))
					lambda-list (coerce (subseq name 4) 'list))
		      ,form)))
	(c "%cp-cc+" (x y) (complex (+ (realpart x) (realpart y)) (+ (imagpart x) (imagpart y))))
	(c "%cp-cf+" (x y) (complex (+ (realpart x) y) (imagpart x)))
	(c "%cp-fc+" (x y) (complex (+ x (realpart y)) (imagpart y)))
	(c "%cp-cc-" (x y) (complex (- (realpart x) (realpart y)) (- (imagpart x) (imagpart y))))
	(c "%cp-cf-" (x y) (complex (- (realpart x) y) (imagpart x)))
	(c "%cp-fc-" (x y) (complex (- x (realpart y)) (- (imagpart y))))
	(c "%cp-cc*" (x y) (complex (- (* (realpart x) (realpart y)) (* (imagpart x) (imagpart y)))
				    (+ (* (realpart x) (imagpart y)) (* (imagpart x) (realpart y)))))
	(c "%cp-cf*" (x y) (* x y))
	(c "%cp-fc*" (x y) (* x y)))
      (def "%cp-real-part" ((x (complex double-float))) (realpart x))
      (def "%cp-imag-part" ((x (complex double-float))) (imagpart x))
      (def "%cp-make-rectangular" ((x double-float) (y double-float)) (complex x y)))
    ;; a symbol's name for a primitive that only reads it (cp0's
    ;; *STRING-READERS*): SYMBOL->STRING's value, not copied when it's ours
    (push "%cp-symbol-name" names)
    (let ((symbol->string (host-ref "symbol->string")))
      (declare (type function symbol->string))
      (host-set! "%cp-symbol-name"
		 (lambda (x)
		   (or (and x (symbolp x) (qs:kept-symbol-name x))
		       (if (and (symbolp x) (eq (symbol-package x) qs:scheme-package))
			   (qs:scheme-symbol-name x)
			   (funcall symbol->string x)))))
      (set-compiler-macro (location (sym "%cp-symbol-name"))
	    (lambda (form env)
	      (declare (ignore env))
	      (if (and (consp form) (not (eq (car form) 'funcall)) (= (length form) 2))
		  (let ((x (gensym "X")))
		    `(let ((,x ,(second form)))
		       (or (and ,x (symbolp ,x) (qs:kept-symbol-name ,x))
			   (locally (declare (notinline ,(car form))) (,(car form) ,x)))))
		  form))))
    ;; cp0's APPEND-OF-SUBSTRINGS
    (push "%cp-append-parts" names)
    (host-set! "%cp-append-parts" (lambda (&rest parts) (apply #'qs::append-parts "string-append" parts)))
    (set-compiler-macro (location (sym "%cp-append-parts"))
	  (lambda (form env)
	    (declare (ignore env))
	    (if (eq (car form) 'funcall) form `(qs::append-parts "string-append" ,@(cdr form)))))
    ;; the tests of a typed version's calls (ADD-TYPED-VERSIONS)
    (flet ((test (name function code)
	     (let ((global (location (sym name))))
	       (push name names)
	       (host-set! name function)
	       ;; for (truep (%cp-flonum? x)): the test itself, not its boolean
	       (setf (get global 'inline-primitive) t)
	       (set-compiler-macro global
		     (lambda (form env)
		       (declare (ignore env))
		       (if (and (consp form) (not (eq (car form) 'funcall)))
			   `(if ,(apply code (cdr form)) t ',qs:false)
			   form))))))
      (test "%cp-flonum?" (lambda (x) (if (typep x 'double-float) t qs:false))
	    (lambda (x) `(typep ,x 'double-float)))
      (test "%cp-fixnum?" (lambda (x) (if (typep x 'fixnum) t qs:false))
	    (lambda (x) `(typep ,x 'fixnum)))
      (test "%cp-fixnum-step?" (lambda (x k) (if (and (typep x 'fixnum) (typep (+ x k) 'fixnum)) t qs:false))
	    ;; X a variable, K a quoted constant
	    (lambda (x k)
	      (let ((k (if (consp k) (second k) k)))	; Lisp's quote
		`(and (typep ,x 'fixnum)
		      ,(if (minusp k)
			   `(>= ,x ,(- most-negative-fixnum k))
			   `(<= ,x ,(- most-positive-fixnum k))))))))
    (register-primitive-names names)))

;;; ------------------------------------------------------------------
;;; Unboxed loop variables (docs/optimizations.md, "Plan", item 3)
;;;
;;; The translator makes a loop (a named let, a procedure calling itself
;;; in tail position) a PROG whose variables are assigned at each
;;; iteration.  They are of type T, so a flonum in one is boxed at every
;;; assignment.  In the translated Lisp, a PROG variable every assignment
;;; of which is of one type -- a literal, a value cptypes marked
;;; (%cp-assume-flonum x), or what a primitive of that result type
;;; returns (fl+, fx+, vector-length, ...) -- is declared so, and starts
;;; out as a value of the type instead of NIL; then SBCL keeps a flonum
;;; one in a register.

(defparameter *flonum-result-primitives*
  '("fl+" "fl-" "fl*" "fl/" "flabs" "flmax" "flmin" "flfloor" "flceiling" "flround"
    "fltruncate" "flsqrt" "fixnum->flonum" "f64vector-ref" "chez:flvector-ref" "%cp-unpacked-ref" "%cp-assume-flonum" "%cp-the-flonum"
    "%cp-flonum-result" "%cp-real-part" "%cp-imag-part"))

(defparameter *complex-result-primitives*
  '("%cp-cc+" "%cp-cf+" "%cp-fc+" "%cp-cc-" "%cp-cf-" "%cp-fc-" "%cp-cc*" "%cp-cf*" "%cp-fc*"
    "%cp-make-rectangular" "%cp-assume-complex" "%cp-the-complex"))

(defparameter *fixnum-result-primitives*
  '("length" "vector-length" "%cp-unpacked-length" "string-length" "bytevector-length" "char->integer"
    "fx+" "fx-" "fx*" "fxquotient" "fxremainder" "fxmodulo" "fxand" "fxior" "fxxor" "fxnot"
    "fxabs" "fxmax" "fxmin" "fxdiv" "fxmod" "fxarithmetic-shift" "fxarithmetic-shift-left"
    "fxarithmetic-shift-right" "bytevector-u8-ref" "%cp-assume-fixnum" "%cp-the-fixnum"
    "%cp-assume-index" "%cp-the-index"))

(defun lisp-expression-type (x)
  "DOUBLE-FLOAT, FIXNUM or COMPLEX (of doubles) if Lisp expression X, translated Scheme, is
known to return one, else NIL."
  (cond ((atom x) (lisp-expression-type-of-datum x))
	((eq (car x) 'quote) (lisp-expression-type-of-datum (cadr x)))
	((and (member (car x) '(the #+sbcl sb-ext:truly-the)) (consp (cdr x)))
	 (cond ((eq (cadr x) 'double-float) 'double-float)
	       ((or (eq (cadr x) 'fixnum) (equal (cadr x) `(integer 0 ,(1- +index-limit+)))) 'fixnum)))
	((eq (car x) 'if)
	 (let ((a (lisp-expression-type (caddr x))) (b (lisp-expression-type (cadddr x))))
	   (and (eq a b) a)))
	((and (symbolp (car x)) (symbol-package (car x)))
	 (let ((name (symbol-name (car x))))
	   (cond ((member name *flonum-result-primitives* :test #'string-equal) 'double-float)
		 ((member name *complex-result-primitives* :test #'string-equal) 'complex)
		 ((member name *fixnum-result-primitives* :test #'string-equal) 'fixnum))))))

(defun lisp-expression-type-of-datum (d)
  (cond ((typep d 'double-float) 'double-float)
	((typep d 'fixnum) 'fixnum)
	((and (complexp d) (typep (realpart d) 'double-float)) 'complex)))

(defun declare-loop-types (lisp)
  "LISP with the PROG variables of a known type declared so (see above)."
  (labels ((assignments (body v)
	     ;; the values assigned to V in BODY, or :ANY if it's assigned
	     ;; some way not seen here
	     (let ((values '()))
	       (labels ((scan (x)
			  (cond ((atom x))
				((eq (car x) 'quote))
				((member (car x) '(setq psetq))
				 (loop for (place value) on (cdr x) by #'cddr
				       do (when (eq place v) (push value values))
					  (scan value)))
				((and (member (car x) '(setf multiple-value-setq)) (tree-mentions-p (cadr x) v))
				 (return-from assignments :any))
				(t (loop for y on x while (consp y) do (scan (car y)))))))
		 (scan body))
	       values))
	   (walk (x)
	     (cond ((atom x) x)
		   ((eq (car x) 'quote) x)
		   ((and (eq (car x) 'prog) (consp (cdr x)) (listp (cadr x))
			 (every #'symbolp (cadr x)))
		    (let* ((body (mapcar #'walk (cddr x)))
			   (typed (loop for v in (cadr x)
					for vals = (assignments body v)
					for type = (and (listp vals) vals
							(let ((ts (mapcar #'lisp-expression-type vals)))
							  (and (first ts) (every (lambda (u) (eq u (first ts))) ts) (first ts))))
					when type collect (cons v type))))
		      (if typed
			  `(prog ,(mapcar (lambda (v)
					    (let ((ty (cdr (assoc v typed))))
					      (case ty (double-float `(,v 0d0)) (fixnum `(,v 0)) (complex `(,v #c(0d0 0d0))) (t v))))
					  (cadr x))
			     (declare ,@(mapcar (lambda (p) `(type ,(if (eq (cdr p) 'complex) '(complex double-float) (cdr p)) ,(car p))) typed))
			     ,@body)
			  `(prog ,(cadr x) ,@body))))
		   (t (let ((a (walk (car x))) (d (walk (cdr x))))
			(if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
    (walk lisp)))
