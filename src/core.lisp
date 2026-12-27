; -*- Mode: Lisp; Syntax: Common-Lisp; Package: PS; -*-
; File core.lisp / Copyright (c) 1991 Jonathan Rees / See file COPYING

;;;; Quasischeme run-time system

(in-package "QS")

(defvar *installation-directory* nil
  "The source tree selected at startup by the saved executable.")

(defun installation-directory ()
  (or *installation-directory* (asdf:system-source-directory :quasischeme)))

(defun installed-file (relative-path)
  (merge-pathnames relative-path (installation-directory)))

; The Scheme booleans
;   - must be self-evaluating
;   - must have invertible read/print syntax
;   - must be uniquely created
;   - can't be symbols without slowing down Scheme's SYMBOL? predicate
;   - similarly for numbers, pairs, etc.
; What values are self-evaluating Common Lisp objects with a read/print
; syntax that aren't used for anything in Scheme?  ...
; There aren't any.
; So, we use symbols, and slow down the SYMBOL? predicate.

(defparameter false 'false)  ;You can set this to 'nil if you want
(defparameter true  't)

;; what follows a call that only errors, so that the host's compiler knows it
;; goes no further (the inline f64vector-ref in src/psyntax.lisp)
(declaim (ftype (function () nil) not-reached))
(defun not-reached ()
  (error "A call that should have raised an error returned."))

(declaim (inline truep true? scheme-symbol-p))

;; FALSE's value as these are compiled into the code that uses them (they
;; are inline), so a test is one comparison with a constant rather than a
;; read of the special variable, with its check that it's bound.
(defmacro false-value () '(load-time-value false t))

; Convert Scheme boolean to Lisp boolean.
;  E.g. (cl:if (truep foo) ...)

(defun truep (scheme-test)
  (not (eq scheme-test (false-value))))

; Convert Lisp boolean to Scheme boolean.
;  E.g. (cons (true? (cl:numberp x)) ...)
; This assumes that the argument is never the empty list.

(defun true? (cl-test) (or cl-test (false-value)))

(declaim (inline scheme-symbol-p))
(defun scheme-symbol-p (x)
  ;; a symbol but true, false and () (marked NOT-A-SYMBOL below): by
  ;; identity, not by reading the symbol's property list each time
  (and x (symbolp x)
       (not (eq x (load-time-value true t)))
       (not (eq x (false-value)))))

(setf (get true  'not-a-symbol) t)
(setf (get false 'not-a-symbol) t)
(setf (get nil   'not-a-symbol) t)	;used for Scheme's empty list

;

(defparameter scheme-package (find-package "SCHEME"))

; Symbol case.  Scheme symbols are CL symbols in the SCHEME package,
; named by INVERTING case, as CL's :INVERT readtable case does: a name
; written all in lower case is the upper-case CL symbol (so `car' is
; SCHEME::CAR, which is what the translator's own sources -- read by the
; host's upcasing reader -- and every .qso file already use), one
; written all in upper case is the lower-case CL symbol, and a name of
; mixed case is kept as is.  Inversion is its own inverse, so this is a
; bijection: Scheme symbols are case-sensitive, as R6RS and R7RS
; require, with no change to how standard names are spelled in CL.
; R5RS-style case folding is a reader mode (*FOLD-CASE*, also set by
; R7RS's #!fold-case).

(defun invert-case (string)
  (let ((upper nil) (lower nil))
    (loop for c across string
	  do (cond ((upper-case-p c) (setq upper t))
		   ((lower-case-p c) (setq lower t))))
    (cond ((and upper lower) string)
	  (upper (string-downcase string))
	  (lower (string-upcase string))
	  (t string))))

(defvar *scheme-name-key* (make-symbol "SCHEME-NAME")
  "The property a symbol keeps its Scheme name under, once made.")

(declaim (inline kept-symbol-name))
(defun kept-symbol-name (symbol)
  "SYMBOL's Scheme name if it has been made and is easily found, else NIL."
  (let ((plist				; most have no other property
	 ;; SYMBOL-PLIST itself, which SBCL doesn't open-code
	 #+sbcl (let ((info (sb-kernel:symbol-%info symbol)))
		  (if (listp info) (car info) nil))
	 #-sbcl (symbol-plist symbol)))
    (and (consp plist) (eq (car plist) (load-time-value *scheme-name-key* t))
	 (cadr (the cons plist)))))

(defun scheme-symbol-name (symbol)
  "The Scheme name of SYMBOL: made once and kept, as a symbol's name is
(the browse benchmark spent a third of its time making it again).  Not
to be changed: SYMBOL->STRING gives a program a copy."
  (or (kept-symbol-name symbol) (get symbol *scheme-name-key*)
      (let ((scheme (invert-case (symbol-name symbol)))
	    (package (symbol-package symbol)))
	;; kept only on symbols of our own (a keyword's or CL's plist isn't)
	(if (or (null package) (eq package scheme-package))
	    ;; of the type that STRING-REF and the others open-code
	    (setf (get symbol *scheme-name-key*) (coerce scheme '(simple-array character (*))))
	    scheme))))

(defun intern-scheme-symbol (string)
  "The Scheme symbol named STRING (STRING->SYMBOL).  The inverted name is
made on the stack and looked up, and copied only for a new symbol:
readers intern every symbol they read, nearly all of them existing ones."
  (when (typep string '(simple-array character (*)))
    (return-from intern-scheme-symbol (intern-scheme-symbol-simple string)))
  (let ((upper nil) (lower nil))
    (loop for c across string
	  do (cond ((upper-case-p c) (setq upper t))
		   ((lower-case-p c) (setq lower t))))
    (if (eq upper lower)		; mixed, or no letters: as it is
	(values (intern string scheme-package))
	(let* ((n (length string))
	       (name (make-string n)))
	  (declare (dynamic-extent name))
	  (dotimes (i n)
	    (setf (schar name i) (if upper (char-downcase (char string i)) (char-upcase (char string i)))))
	  (multiple-value-bind (symbol status) (find-symbol name scheme-package)
	    (if status symbol (values (intern (copy-seq name) scheme-package))))))))

(#+sbcl sb-ext:defglobal #-sbcl defvar **intern-buffer** nil
  "A string INTERN-SCHEME-SYMBOL-SIMPLE inverts names into, while no call
of it has taken it.")

(declaim (inline take-intern-buffer))
(defun take-intern-buffer (n)
  "A string of at least N characters to use and give back: the shared
one, if no other call has it and it is long enough, else a new one."
  #+sbcl
  (let ((b **intern-buffer**))
    (if (and b (>= (length (the (simple-array character (*)) b)) n)
	     (eq (sb-ext:compare-and-swap (symbol-value '**intern-buffer**) b nil) b))
	b
	(make-string (max n 64))))
  #-sbcl (make-string n))

(defun intern-scheme-symbol-simple (string)
  "INTERN-SCHEME-SYMBOL of a simple character string: ASCII letters told
by their codes, without Unicode's tables."
  (declare (type (simple-array character (*)) string) (optimize speed))
  (let ((upper nil) (lower nil))
    (loop for c across string
	  for code of-type fixnum = (char-code c)
	  do (cond ((< code 128)
		    (cond ((<= 65 code 90) (setq upper t))
			  ((<= 97 code 122) (setq lower t))))
		   ((upper-case-p c) (setq upper t))
		   ((lower-case-p c) (setq lower t))))
    (if (eq upper lower)
	(values (intern string scheme-package))
	;; the name with its case inverted, in a buffer reused from call
	;; to call (a dynamic-extent string isn't on the stack on arm64:
	;; SBCL puts only boxed vectors there), looked up by its length
	(let* ((n (length string))
	       (name (take-intern-buffer n)))
	  (declare (type (simple-array character (*)) name))
	  (dotimes (i n)
	    (let ((c (schar string i)))
	      (setf (schar name i)
		    (let ((code (char-code c)))
		      (cond ((and upper (<= 65 code 90)) (code-char (+ code 32)))
			    ((and lower (<= 97 code 122)) (code-char (- code 32)))
			    ((< code 128) c)
			    (upper (char-downcase c))
			    (t (char-upcase c)))))))
	  (multiple-value-bind (symbol status)
	      #+sbcl (sb-impl::%find-symbol name n scheme-package)
	      #-sbcl (find-symbol (subseq name 0 n) scheme-package)
	    (prog1 (if status symbol (values (intern (subseq name 0 n) scheme-package)))
	      (setq **intern-buffer** name)))))))

;;; Collecting symbols.  A package never lets go of a symbol, but the
;;; symbols Scheme code makes and drops -- gensyms, macro expanders'
;;; renamings, names read once -- are garbage in Chez and Guile, whose
;;; symbol tables are weak.  A symbol with no value, no function and no
;;; property list means only its name: if nothing refers to it, uninterning
;;; it can't be seen, as the next STRING->SYMBOL of that name makes an
;;; equivalent one.  So now and then SWEEP-SYMBOLS uninterns every such
;;; symbol, collects, and interns again those still referred to.

(defvar *symbol-sweep-threshold* 100000
  "How many symbols SCHEME may gain before MAYBE-SWEEP-SYMBOLS sweeps;
QUASISCHEME_SYMBOL_SWEEP in the environment, if set (0 sweeps every
time: for testing).")

(defvar *symbols-after-sweep* nil "SCHEME's symbol count after the last sweep.")

(defun sweep-symbols (&optional (package scheme-package))
  "Unintern PACKAGE's symbols that are only names and that nothing refers
to.  The number uninterned."
  #+sbcl
  (let ((pointers '()))
    (flet ((only-a-name-p (s)
	     (and (eq (symbol-package s) package) (not (boundp s)) (null (sb-kernel:symbol-%info s)))))
      (let ((candidates '()))
	(do-symbols (s package)
	  (when (only-a-name-p s) (push s candidates)))
	(loop for s in candidates
	      do (unintern s package)
		 (push (sb-ext:make-weak-pointer s) pointers))
	(setq candidates nil))
      (sb-ext:gc :full t)
      (let ((count 0))
	(dolist (w pointers)
	  (let ((s (sb-ext:weak-pointer-value w)))
	    (if s (import s package) (incf count))))
	count)))
  #-sbcl (progn package 0))

(defun maybe-sweep-symbols ()
  "SWEEP-SYMBOLS, if SCHEME has gained *SYMBOL-SWEEP-THRESHOLD* symbols
since the last sweep.  For when a file or library is done."
  #+sbcl
  (let ((n (sb-int:package-internal-symbol-count scheme-package)))
    (cond ((null *symbols-after-sweep*) (setq *symbols-after-sweep* n))
	  ((> (- n *symbols-after-sweep*)
	      (or (ignore-errors (parse-integer (sb-ext:posix-getenv "QUASISCHEME_SYMBOL_SWEEP")))
		  *symbol-sweep-threshold*))
	   (sweep-symbols)
	   (setq *symbols-after-sweep* (sb-int:package-internal-symbol-count scheme-package))))))

(defun list->bytevector (list)
  "For the reader's #u8(...) / #vu8(...): of its elements' data, when the
reader annotates (Chez annotates the literal, not its bytes)."
  (setq list (mapcar #'stripped list))
  (dolist (b list)
    (unless (typep b '(unsigned-byte 8))
      (scheme-error "bytevector literal: not a byte: ~S" b)))
  (make-array (length list) :element-type '(unsigned-byte 8) :initial-contents list))

;;; Chez Scheme's boxes, #&x (src/chez/), and fxvectors, #vfx(...), a
;;; vector of fixnums.  Chez's flvectors are SRFI 4's f64vectors here.

;;; Source annotations, as Chez Scheme has them: an annotation stands
;;; for its expression, from SOURCE (a source object: a source file
;;; descriptor and character positions), with STRIPPED the datum it
;;; stands for without annotations.  psyntax looks through them; the
;;; reader makes them while *ANNOTATING-SFD* is a descriptor.

;;; Each has a keyword constructor too, so that #S reads it back: the
;;; library cache prints compiled code readably (src/library-cache.lisp).
(defstruct (annotation (:constructor make-annotation (expression source stripped options))
		       (:constructor %make-annotation))
  expression source stripped options)
(defstruct (sfd (:constructor make-sfd (path checksum)) (:constructor %make-sfd)) path checksum)
(defstruct (source-object (:constructor make-source-object (sfd bfp efp &optional line column))
			  (:constructor %make-source-object))
  sfd bfp efp line column)
(defmethod make-load-form ((x annotation) &optional env)
  (multiple-value-bind (create init) (make-load-form-saving-slots x :environment env)
    ;; loaded, it is an annotation to strip, though this process's reader
    ;; may have made none
    (values `(progn (setq *annotations-made* t) ,create) init)))
(defmethod make-load-form ((x sfd) &optional env) (make-load-form-saving-slots x :environment env))
(defmethod make-load-form ((x source-object) &optional env) (make-load-form-saving-slots x :environment env))

(defvar *annotations-made* nil "Has an annotation been made?  (Else stripping is a no-op.)")
(defvar *annotating-sfd* nil "While the reader annotates: the descriptor of what it reads.")

;; Lisp booleans: read.qso tests them with (qs:true? ...), which the
;; translator compiles as a plain Lisp test
(defun annotating-p () (and *annotating-sfd* t))
(defun annotated-p (x) (annotation-p x))
(defun call-without-annotating (thunk) (let ((*annotating-sfd* nil)) (funcall thunk)))

(defun reader-position (port)
  (or (ignore-errors (file-position port)) 0))

(defun stripped (x)
  "X with the annotations at its top (in a list or vector the reader just
made of annotated parts) replaced by their stripped data."
  (cond ((annotation-p x) (annotation-stripped x))
	((consp x)
	 (let ((a (stripped (car x))) (d (stripped (cdr x))))
	   (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))
	((simple-vector-p x) (if (some #'annotation-p x) (map 'simple-vector #'stripped x) x))
	(t x)))

(defun reader-annotate (datum port start)
  (setq *annotations-made* t)
  (make-annotation datum (make-source-object *annotating-sfd* start (reader-position port))
		   (stripped datum) :debug-profile))

(defun file-checksum (path)
  "Chez's source file descriptor checksum, here a hash of the file's bytes."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((h 0))
      (loop for b = (read-byte in nil) while b
	    do (setq h (logand (+ (* h 31) b) #xffffffff)))
      h)))

(defstruct (box (:constructor make-box (contents)))
  contents)

(defun make-shared-hash-table (&key (test 'eql) weakness)
  ;; ABCL synchronizes mutations internally. CCL's shared tables do the
  ;; same. SBCL and threaded ECL need the synchronization option.
  (trivial-garbage:make-weak-hash-table
   :test test :weakness weakness
   #+(or sbcl (and ecl threads)) :synchronized
   #+(or sbcl (and ecl threads)) t
   #+ccl :shared #+ccl t))

(defun make-gensym-from-name (name)
  "For the reader's #{name}: an uninterned symbol."
  (make-symbol (invert-case name)))

;;; Chez's gensyms have a pretty name, their symbol name, and a unique
;;; name, made when first asked for; #{pretty unique} reads as the
;;; gensym of that unique name, the same one each time.

(defvar *gensyms-by-unique-name*
  (make-shared-hash-table :test 'equal :weakness :value))

(defun make-gensym-with-unique-name (pretty unique)
  "For the reader's #{pretty unique}: the gensym whose unique name is
UNIQUE, made (named PRETTY) if there is none."
  (or (gethash unique *gensyms-by-unique-name*)
      (let ((symbol (make-symbol (invert-case pretty))))
	(setf (get symbol 'gensym-unique-name) unique
	      (gethash unique *gensyms-by-unique-name*) symbol))))

(defvar *gensym-unique-prefix* nil
  "What this process's unique names begin with, once it has made one.")
(defvar *gensym-unique-counter* 0)

;;; Where a tail call leaves its frame on the stack, one of an unknown
;;; procedure may empty the stack (src/continuations.lisp, "Tail calls on
;;; a Lisp that doesn't make them so").

(defvar *stack-kept* nil
  "True while Lisp code waits for a Scheme procedure it called without
pushing a frame: the stack mustn't be emptied, as the rest of that code
isn't in the continuation.")

(defmacro with-stack-kept (&body body)
  "BODY, Lisp code that calls a Scheme procedure and has more to do after."
  `(let ((*stack-kept* t)) ,@body))

;; compiled files keep unique names, so no two processes may make the same
;; ones: a saved image starts with no prefix
(uiop:register-image-restore-hook (lambda () (setq *gensym-unique-prefix* nil)) nil)

(defun gensym-unique-name (symbol)
  "The unique name of gensym SYMBOL, made now if it has none, as Chez makes
one: 25 digits of base 36, -, a count."
  (or (get symbol 'gensym-unique-name)
      (let ((unique (format nil "~A-~D"
			    (or *gensym-unique-prefix*
				(let ((state (make-random-state t)))
				  (setq *gensym-unique-prefix*
					(coerce (loop repeat 25
						      collect (char "0123456789abcdefghijklmnopqrstuvwxyz" (random 36 state)))
						'string))))
			    (1- (incf *gensym-unique-counter*)))))
	(setf (get symbol 'gensym-unique-name) unique
	      (gethash unique *gensyms-by-unique-name*) symbol)
	unique)))

;;; A gensym in compiled code.  COMPILE-FILE makes a new symbol of an
;;; uninterned one each time the file is loaded, and printing one readably
;;; forgets which it was, but a Chez gensym is the same symbol wherever its
;;; unique name is read (the uid of a nongenerative record type, say, in
;;; two compiled libraries).  So in what is written to a compiled file a
;;; GENSYM-CONSTANT stands for the gensym (src/compiled-files.lisp), and
;;; loads as it.

(defstruct (gensym-constant (:constructor %make-gensym-constant (pretty unique)))
  pretty unique)

(defvar *gensym-constants* (make-shared-hash-table :test 'equal :weakness :value))

(defun gensym-constant (pretty unique)
  "The one GENSYM-CONSTANT for the gensym #{PRETTY UNIQUE}."
  (or (gethash unique *gensym-constants*)
      (setf (gethash unique *gensym-constants*) (%make-gensym-constant pretty unique))))

(defun gensym-load-form (symbol)
  "A form whose value is gensym SYMBOL, in this process or another."
  `(make-gensym-with-unique-name ,(scheme-symbol-name symbol) ,(gensym-unique-name symbol)))

(defmethod make-load-form ((x gensym-constant) &optional environment)
  (declare (ignore environment))
  `(make-gensym-with-unique-name ,(gensym-constant-pretty x) ,(gensym-constant-unique x)))

(defmethod print-object ((x gensym-constant) stream)
  (if *print-readably*
      (format stream "#.(~S ~S ~S)" 'gensym-constant (gensym-constant-pretty x) (gensym-constant-unique x))
      (format stream "#{~A ~A}" (gensym-constant-pretty x) (gensym-constant-unique x))))

(defun fold-symbol-name (string)
  "STRING case-folded, as #!fold-case folds an identifier (string-foldcase)."
  #+sbcl (sb-unicode:casefold string)
  #-sbcl (string-downcase string))

;;; Chez Scheme's stencil vectors, #<mask>vs(...): a mask of up to 58
;;; bits and an element for each bit set, in order from the lowest.

(defstruct (stencil-vector (:constructor %make-stencil-vector (mask elements)))
  (mask 0 :type (integer 0)) (elements #() :type simple-vector))

(defconstant stencil-vector-mask-width 58)

(defun make-stencil-vector (mask elements)
  "For the reader's #<mask>vs(...) and Chez's stencil-vector."
  (unless (and (integerp mask) (<= 0 mask) (< mask (ash 1 stencil-vector-mask-width)))
    (scheme-error "stencil-vector: invalid mask ~S" mask))
  (unless (= (logcount mask) (length elements))
    (scheme-error "stencil-vector: mask ~S doesn't match ~S elements" mask (length elements)))
  (%make-stencil-vector mask (coerce elements 'simple-vector)))

(defun fxvector-p (x)
  (typep x '(simple-array fixnum (*))))

(defun list->fxvector (list)
  "For the reader's #vfx(...) (its elements' data, as LIST->BYTEVECTOR)
and Chez's list->fxvector."
  (setq list (mapcar #'stripped list))
  (dolist (x list)
    (unless (typep x 'fixnum)
      (scheme-error "fxvector: not a fixnum: ~S" x)))
  (make-array (length list) :element-type 'fixnum :initial-contents list))

;;; Homogeneous numeric vectors (SRFI 4, SRFI 160) are CL specialized
;;; vectors: a u8vector is a bytevector, an s16vector a (simple-array
;;; (signed-byte 16) (*)), an f64vector a (simple-array double-float
;;; (*)).  The reader reads #s16(1 2 3) and the writer writes it.

(defparameter numeric-vector-types
  '(("u8" . (unsigned-byte 8)) ("s8" . (signed-byte 8))
    ("u16" . (unsigned-byte 16)) ("s16" . (signed-byte 16))
    ("u32" . (unsigned-byte 32)) ("s32" . (signed-byte 32))
    ("u64" . (unsigned-byte 64)) ("s64" . (signed-byte 64))
    ("f32" . single-float) ("f64" . double-float)
    ("c64" . (complex single-float)) ("c128" . (complex double-float)))
  "SRFI 4/160 tags and the element types of their vectors.")

(defun numeric-vector-element (type x)
  "X as an element of a vector of TYPE (from NUMERIC-VECTOR-TYPES), or
NIL if it can't be one: reals become floats in a float vector."
  (cond ((typep x type) x)
	((not (numberp x)) nil)
	((and (member type '(single-float double-float)) (realp x)) (coerce x type))
	((and (consp type) (eq (car type) 'complex))
	 (let ((part (cadr type)))
	   (complex (coerce (realpart x) part) (coerce (imagpart x) part))))))

(defun list->numeric-vector (tag list)
  "For the reader's #<tag>(...) and SRFI 4's list->s16vector etc."
  (let ((type (cdr (assoc tag numeric-vector-types :test #'string-equal))))
    (unless type (scheme-error "unknown homogeneous vector type ~A" tag))
    (make-array (length list) :element-type type
	        :initial-contents
		(mapcar (lambda (x &aux (x (if (annotation-p x) (annotation-stripped x) x)))
			  (or (numeric-vector-element type x)
			      (scheme-error "#~A(...): not a valid element: ~S" tag x)))
			list))))

(defun numeric-vector-tag (x)
  "The SRFI 4 tag of X (\"u8\", \"f64\", ...) if it's a homogeneous
numeric vector, else NIL."
  (and (typep x '(simple-array * (*)))
       (not (stringp x))
       (not (simple-vector-p x))
       (car (find (array-element-type x) numeric-vector-types
		  :key (lambda (e) (upgraded-array-element-type (cdr e)))
		  :test #'equal))))

(defun numeric-vector-elements (x)
  "The elements of numeric vector X as Scheme numbers (inexact ones are
double floats)."
  (map 'list (lambda (e)
	       (typecase e
		 (single-float (coerce e 'double-float))
		 ((complex single-float) (coerce e '(complex double-float)))
		 (t e)))
       x))

(defvar *fold-case* nil
  "True when the Scheme reader folds symbols and character names to
lower case (R5RS behavior, or after #!fold-case).")

(defvar *fold-case-default* nil
  "If set, a function of no arguments, true when a port with no case
directive of its own is read folding case (Chez's case-sensitive
parameter, false): read as if *FOLD-CASE* were true.")

(defun intern-lisp-keyword (string)
  "The Lisp keyword that Scheme's #:STRING reads as (see
docs/interop.md): named by inverting case, like a Scheme symbol, so
#:test is :TEST."
  (values (intern (invert-case (if *fold-case* (string-downcase string) string))
		  "KEYWORD")))

; ----- Photons

; "A `photon' is an object that PRIN1's as if it had been PRINC'ed."
; 					  -- KMP

(defstruct (photon (:constructor make-photon (string-or-function))
		   (:copier nil)
		   (:print-function print-photon))
  string-or-function)

(defun print-photon (photon stream escape?)
  (declare (ignore escape?))
  (let ((z (photon-string-or-function photon))
	;; a constant of compiled code that is written to a file: as its name
	(name (and *print-readably*
		   (find-if (lambda (v) (and (boundp v) (eq (symbol-value v) photon)))
			    '(unspecific unassigned eof-object bwp-object)))))
    (cond (name (format stream "#.~S" name))
	  ((stringp z) (princ z stream))
	  (t (funcall z stream)))))

; Miscellaneous objects

(defmacro define-object (name form)
  "Define NAME as a variable whose value, FORM's, is never changed or
bound: in SBCL a global one, so that compiled code needn't look for a
thread's own binding, or check that it has a value, at each use."
  `(#+sbcl sb-ext:define-load-time-global #-sbcl defvar ,name ,form))

(define-object unspecific (make-photon "#{Unspecific}"))
(define-object unassigned (make-photon "#{Unassigned}"))

; A letrec variable's value where its init expressions refer to it,
; before it may have been assigned.
(declaim (inline letrec-value))
(defun letrec-value (value name)
  (if (eq value unassigned) (letrec-unassigned name) value))
(defun letrec-unassigned (name)
  (scheme-error "variable used before its initialization:" name))
(define-object eof-object (make-photon "#{End-of-file}"))
;; Chez Scheme's broken weak pointer, #!bwp
(define-object bwp-object (make-photon "#!bwp"))

; PROCEDURE?

(defparameter closures-might-be-conses-p
  (or (consp (eval '#'(lambda (x) x)))
      (consp (let ((g (gensym)))
	       (eval `(progn (defun ,g () 0) #',g))))
      (consp (compile nil '(lambda (x) x))) ;just for kicks
      (consp (funcall (compile nil '(lambda (x)
				      #'(lambda () (prog1 x (incf x)))))
		      0))))

(defun procedurep (obj)
  (and (functionp obj)
       (not (symbolp obj))
       (or (not (consp obj))
	   closures-might-be-conses-p)))

;;; A procedure compiled when it's first called (HOST-EVAL,
;;; src/psyntax.lisp): an object that is a function, and stays the
;;; procedure's identity.  Its own function compiles the procedure and goes
;;; on in it; then it is the compiled one, and so are the functions of the
;;; symbols whose value it is, which calls of a top-level variable go
;;; through.

#+(or sbcl ccl abcl)
(progn
(defclass pending-procedure (#+sbcl sb-mop:funcallable-standard-object
			     #+ccl ccl:funcallable-standard-object
			     #+abcl mop:funcallable-standard-object)
  ((compile :initarg :compile :accessor pending-compile) ; a function of the object, giving the procedure
   (procedure :initform nil :accessor pending-compiled)
   (symbols :initform '() :accessor pending-symbols))
  (:metaclass #+sbcl sb-mop:funcallable-standard-class
              #+ccl ccl:funcallable-standard-class
              #+abcl mop:funcallable-standard-class))

(defun set-pending-function (pending function)
  (#+sbcl sb-mop:set-funcallable-instance-function
   #+ccl ccl:set-funcallable-instance-function
   #+abcl mop:set-funcallable-instance-function
   pending function))

(defun make-pending-procedure (compile)
  (let ((pending (make-instance 'pending-procedure :compile compile)))
    (set-pending-function pending (lambda (&rest args) (apply (the function (compile-pending pending)) args)))
    pending))

(declaim (notinline compile-pending))
(defun compile-pending (pending)
  "PENDING's procedure, compiled now if it wasn't.  Two threads may both
compile it: either's will do."
  (let ((compile (pending-compile pending)))
    (or (pending-compiled pending)
	(let ((f (funcall (the function compile) pending)))
	  (set-pending-function pending f)
	  (setf (pending-compiled pending) f
		(pending-compile pending) nil)
	  (dolist (symbol (pending-symbols pending))
	    (when (and (fboundp symbol) (eq (symbol-function symbol) pending))
	      (setf (symbol-function symbol) f)))
	  f)))))

(defun compiled-procedure (f)
  "F, or, for a procedure to be compiled when first called, the compiled
one (compiled now, if it wasn't): what F's lambda list and name are to be
asked of."
  #+(or sbcl ccl abcl) (if (typep f 'pending-procedure) (compile-pending f) f)
  #-(or sbcl ccl abcl) f)

(defun procedure-display-name (f)
  "The name to show procedure F by, a string, or FALSE: a Scheme
procedure's (a definition's, or psyntax's gensym's source name), a host
procedure's (car, as REVISED^4-SCHEME::CAR or .CAR)."
  (let ((name #+sbcl (ignore-errors
			(let ((f (compiled-procedure f)))
			  (sb-kernel:%fun-name (if (sb-kernel:closurep f) (sb-kernel:%closure-fun f) f))))
	      #-sbcl (ignore-errors (nth-value 2 (function-lambda-expression (compiled-procedure f))))))
    (when (and (consp name) (member (car name) '(labels flet :racket)) (consp (cdr name)))
      (setq name (cadr name)))
    (or (and name (symbolp name)
	     (let ((scheme (find-package "SCHEME"))
		   (source (get name :source-name)))
	       (cond (source (string source))
		     ((find #\$ (symbol-name name)) nil)
		     ((eq (symbol-package name) scheme) (scheme-symbol-name name))
		     ;; the host's: Lisp symbols, .NAME for one DEFUNE defines
		     (t (let ((s (string-left-trim "." (symbol-name name))))
			  (cond ((zerop (length s)) nil)
				((string= s (string-upcase s)) (string-downcase s))
				(t s)))))))
	false)))

; Mumble

(declaim (inline booleanp char-whitespace-p char-numeric-p output-port-p))

(defun booleanp (obj)
  (or (eq obj true)
      (eq obj false)))

(defun char-whitespace-p (char)
  ;; Unicode's White_Space property.
  (let ((code (char-code char)))
    (or (<= 9 code 13) (= code 32) (= code #x85) (= code #xA0)
	(and (>= code #x1680)
	     (or (= code #x1680) (<= #x2000 code #x200A)
		 (= code #x2028) (= code #x2029) (= code #x202F)
		 (= code #x205F) (= code #x3000))))))

;; DIGIT-CHAR-P recognizes the Unicode decimal digits (Nd) on SBCL and
;; ECL; elsewhere it may know only ASCII's.  Each script's ten digits are
;; consecutive characters, so their zeros say everything.
#-(or sbcl ecl)
(defparameter *unicode-zeros*
  (coerce '(1632 1776 1984 2406 2534 2662 2790 2918 3046 3174 3302 3430
	    3558 3664 3792 3872 4160 4240 6112 6160 6470 6608 6784 6800 6992
	    7088 7232 7248 42528 43216 43264 43472 43504 43600 44016 65296
	    66720 68912 68928 69734 69872 69942 70096 70384 70736 70864 71248
	    71360 71376 71386 71472 71904 72016 72688 72784 73040 73120 73184
	    73552 90416 92768 92864 93008 93552 118000 120782 120792 120802
	    120812 120822 123200 123632 124144 124401 125264 130032)
	  'simple-vector)
  "The code points of the decimal digits zero past ASCII, in order.")

(defun decimal-digit-value (char)
  "CHAR's value as a decimal digit of any script, or NIL."
  #+(or sbcl ecl) (digit-char-p char)
  #-(or sbcl ecl)
  (let ((code (char-code char)))
    (if (< code 128)
	(digit-char-p char)
	(let ((zero (find code *unicode-zeros* :test #'>= :from-end t)))
	  (and zero (< (- code zero) 10) (- code zero))))))

(defun char-numeric-p (char)
  ;; R7RS's char-numeric? is #t, not the digit's weight
  (and (decimal-digit-value char) t))

(defun input-port-p (obj)
  (and (streamp obj)
       (input-stream-p obj)
       t))

(defun output-port-p (obj)
  (and (streamp obj)
       (output-stream-p obj)
       t))

;; REALP is part of ANSI Common Lisp (CLtL II); only define it ourselves
;; on implementations that predate the standard.
;; (Evergreen has it, but not the feature that says so.)
#-(or ansi-cl common-lisp)
(defun realp (obj)
  (and (numberp obj)
       (not (complexp obj))))


; Auxiliary for SET!

(defun set!-aux (name value CL-sym)
  (case (get CL-sym 'defined)
    ((:assignable))
    ((:not-assignable)
     (cerror "Assign it anyhow"
	     "Variable ~S isn't supposed to be SET!"
	     (or name CL-sym)))
    ((nil)
     (warn "SET! of undefined variable ~S" (or name CL-sym))))
  (setf (symbol-value CL-sym) value)
  (set-function-cell CL-sym value)
  unspecific)

(defmacro set-function-cell-form (cl-sym value)
  ;; The fdefn operations avoid updating compiler metadata on every
  ;; Scheme global assignment. Some SBCL builds omit these operations.
  #+sbcl
  (flet ((exported-function (name)
           (multiple-value-bind (symbol status) (find-symbol name "SB-KERNEL")
             (and (eq status :external) (fboundp symbol) symbol))))
    (let ((find-fdefn (exported-function "FIND-OR-CREATE-FDEFN"))
          (fdefn-fun (exported-function "FDEFN-FUN"))
          (unbind-fdefn (exported-function "FDEFN-MAKUNBOUND"))
          (cell (gensym "FDEFN")))
      (when (and find-fdefn fdefn-fun unbind-fdefn
                 (fboundp (list 'setf fdefn-fun)))
        (return-from set-function-cell-form
          `(let ((,cell (,find-fdefn ,cl-sym)))
             (if (procedurep ,value)
                 (unless (eq (,fdefn-fun ,cell) ,value)
                   (setf (,fdefn-fun ,cell) ,value))
                 (when (,fdefn-fun ,cell)
                   (,unbind-fdefn ,cell))))))))
  ;; SBCL 2.6.10 has no FDEFN-MAKUNBOUND: what the symbol has is
  ;; looked at, and only a change goes the long way (0.2 us).  A variable
  ;; assigned again and again holds data, most often, before and after.
  #+sbcl
  (multiple-value-bind (symbol-function status) (find-symbol "%SYMBOL-FUNCTION" "SB-KERNEL")
    (when (and (eq status :external) (fboundp symbol-function))
      (return-from set-function-cell-form
	`(if (procedurep ,value)
	     (unless (eq (,symbol-function ,cl-sym) ,value)
	       (setf (symbol-function ,cl-sym) ,value))
	     (when (,symbol-function ,cl-sym)
	       (fmakunbound ,cl-sym))))))
  `(if (procedurep ,value)
       (setf (symbol-function ,cl-sym) ,value)
       (fmakunbound ,cl-sym)))

(defun set-function-cell (cl-sym value)
  "Set CL-SYM's function to VALUE if it is a procedure, otherwise unbind it."
  #+(or sbcl ccl abcl)
  (when (typep value 'pending-procedure)
    (return-from set-function-cell (really-set-function cl-sym value)))
  (set-function-cell-form cl-sym value))

(defun set!-check (name CL-sym)
  "SET!-AUX's check that CL-SYM may be assigned, when it isn't defined."
  (case (get CL-sym 'defined)
    ((:not-assignable)
     (cerror "Assign it anyhow" "Variable ~S isn't supposed to be SET!" (or name CL-sym)))
    ((nil)
     (warn "SET! of undefined variable ~S" (or name CL-sym)))))

;;; A SET! of a known global, in line: the variable declared special
;;; where it is assigned, so SBCL stores it without SET's checks (its
;;; package lock, its being a constant, its declared type), which took a
;;; tenth of the compiler benchmark
(define-compiler-macro set!-aux (&whole whole name value CL-sym)
  (if (and (consp CL-sym) (eq (car CL-sym) 'quote) (consp (cdr CL-sym))
	   (symbolp (cadr CL-sym)) (cadr CL-sym) (not (constantp (cadr CL-sym))))
      (let ((sym (cadr CL-sym)) (v (gensym "VALUE")) (d (gensym "DEFINED")))
	`(let ((,v ,value))
	   (let ((,d (get ',sym 'defined)))
	     (unless (or (eq ,d t) (eq ,d :assignable))
	       (set!-check ,name ',sym)))
	   (locally (declare (special ,sym)) (setq ,sym ,v))
	   (set-function-cell ',sym ,v)
	   unspecific))
      whole))

; NEWLINE and WRITE-CHAR return no value worth printing, as in Scheme

(defmacro at-top-level (&rest forms)
  `(progn ,@forms))

(defmacro maybe-fix-&rest-parameter (rest-var)
  (progn rest-var ;ignored
	 `nil))

(defvar *scheme-read*)
(defvar *scheme-write*)
(defvar *scheme-display*)
(defvar *abbreviate-quotes* nil
  "Whether Chez mode's write gives (quote a) as 'a, as Chez's pretty-print
does (and display always).")
(defvar *scheme-write-shared*)
(defvar *scheme-write-simple*)

(defvar *define-syntax!*
  #'(lambda (name+exp) (declare (ignore name+exp)) 'define-syntax))

(defmacro %define-syntax! (name+exp)
  `(eval-when (load)
     (funcall *define-syntax!* ,name+exp)))



; These also appear in loadit.lisp
(defun filename-preferred-case (name)
  #+unix (string-downcase name)
  #-unix (string-upcase name)
  )
(defvar *translated-file-type* (filename-preferred-case "qso"))

; Prelude on all translated files

(defmacro begin-translated-file ()
  `(progn (eval-when (eval compile load)
	    (setq *readtable* cl-readtable))
	  (check-target-package)))

(defparameter cl-readtable (copy-readtable nil))

(defvar *target-package* nil)

(defun check-target-package ()
  (when (and *target-package*
	     (not (eq *target-package* *package*)))
    (warn "Translate-time package ~A differs from attempted load-time package ~A"
	  (package-name *package*)
	  (package-name *target-package*))))

; Auxiliaries for top-level DEFINE

(defun set-value-from-function (CL-sym &optional name) ;Follows a DEFUN
  (setf (symbol-value CL-sym) (symbol-function CL-sym))
  (after-define CL-sym name))

(defun really-set-function (CL-sym value)
  (cond #+(or sbcl ccl abcl)
	((typep value 'pending-procedure)
	 ;; its calls go straight to the compiled procedure, once it is
	 (push CL-sym (pending-symbols value))
	 (setf (symbol-function CL-sym) (or (pending-compiled value) value)))
	((procedurep value)
	 (setf (symbol-function CL-sym) value))
	(t
	 (fmakunbound CL-sym))))

(defun set-function-from-value (CL-sym &optional name) ;Follows a SETQ
  (let ((value (symbol-value CL-sym)))
    (really-set-function CL-sym value)
    (after-define CL-sym name)))

; Follows (SETQ *FOO* ...)

(defun set-forwarding-function (CL-sym &optional name)
  (setf (symbol-function CL-sym)
	#'(lambda (&rest args)
	    (apply (symbol-value CL-sym) args)))
  (after-define CL-sym name))

(defun after-define (CL-sym name)
  (setf (get CL-sym 'defined) t)
  (when name
    (make-photon #'(lambda (port)
		     (let ((*package* scheme-package))
		       (format port "~S defined." name))))))

;; EQV? is EQL, but that every NaN is EQV? to every other, as in Chez,
;; Guile and Racket: EQL compares their bits, and amd64's (/ 0. 0.) has a
;; sign that +nan.0 hasn't.  Only a NaN is tested further, so the rest
;; costs EQL and, where that fails, a look at the first object's type.

(declaim (inline float-nan-p*))
(defun float-nan-p* (x)
  (declare (type double-float x))
  #+sbcl (/= x x) #-sbcl (float-features:float-nan-p x))

(defun nan-eqv-p (a b)
  "Whether A and B, not EQL, are EQV? for the NaNs in them."
  (typecase a
    (double-float (and (typep b 'double-float) (float-nan-p* a) (float-nan-p* b)))
    ((complex double-float)
     (and (typep b '(complex double-float))
	  (flet ((same (x y) (or (eql x y) (nan-eqv-p x y))))
	    (and (same (realpart a) (realpart b)) (same (imagpart a) (imagpart b))))))))

(declaim (inline scheme-eqv-p scheme-memv scheme-assv nan-key))
(defun scheme-eqv-p (a b)
  ;; B first: it's the constant, as case expands
  (or (eql a b)
      (and (typep b '(or double-float (complex double-float)))
	   (typep a '(or double-float (complex double-float)))
	   (nan-eqv-p a b))))

(defun scheme-memv (obj list)
  (if (typep obj '(or double-float (complex double-float)))
      (member obj list :test #'scheme-eqv-p)
      (member obj list)))

(defun scheme-assv (obj list)
  (if (typep obj '(or double-float (complex double-float)))
      (assoc obj list :test #'scheme-eqv-p)
      (assoc obj list)))

;; (memv x '(datum ...)), as case expands, whose data hold no such number:
;; EQL alone, and no test of X
(flet ((plain-constant-p (list key)
	 (and (consp list) (eq (car list) 'quote) (listp (second list))
	      (ignore-errors (notany (lambda (d) (typep (funcall key d) '(or double-float (complex double-float))))
				     (second list))))))
  (setf (compiler-macro-function 'scheme-memv)
	(lambda (form env)
	  (declare (ignore env))
	  (if (and (eq (car form) 'scheme-memv) (= (length form) 3) (plain-constant-p (third form) #'identity))
	      `(member ,(second form) ,(third form))
	      form))
	(compiler-macro-function 'scheme-assv)
	(lambda (form env)
	  (declare (ignore env))
	  (if (and (eq (car form) 'scheme-assv) (= (length form) 3) (plain-constant-p (third form) #'car))
	      `(assoc ,(second form) ,(third form))
	      form))))

(defun one-nan (x)
  (typecase x
    (double-float (if (float-nan-p* x) float-features:double-float-nan x))
    (t (complex (one-nan (realpart x)) (one-nan (imagpart x))))))

(defun nan-key (x)
  "X as the key of an EQL table: one NaN for all."
  (if (typep x '(or double-float (complex double-float))) (one-nan x) x))

; EQUAL?

; Differs from Common Lisp EQUAL in that it descends into vectors.
; This is here instead of in rts.lisp because it's an auxiliary for
; open-coding MEMBER and ASSOC, and the rule is that all auxiliaries
; are in the PS package (not REVISED^4-SCHEME).

;; EQUAL? must terminate even on circular structure (R6RS 11.5, R7RS
;; 6.1).  Plain recursion handles the usual case; once it has looked at
;; *EQUAL-BUDGET* nodes it starts again with union-find (Adams and
;; Dybvig, "Efficient nondestructive equality checking for trees and
;; graphs", ICFP 2008): two pairs or vectors already in the same class
;; are taken to be equal, and comparing two others first merges their
;; classes.  That is a bisimulation check, which is what EQUAL? means for
;; graphs, in time linear in their size, shared substructure included.

;; no more: a cycle through cars is recursion as deep, and the stack 64 MB
(defvar *equal-budget* 100000)

(defvar *bytevector-type* nil
  "NIL, or a function giving a bytevector's element type: bytevectors of
different types aren't EQUAL? (the Guile mode's SRFI 4 vectors are
bytevectors tagged with their type).")

(defvar *equal-extension* nil
  "NIL, or a function of two objects that EQUAL-STEP knows nothing of
and the function comparing their parts: true if they are EQUAL?.  The
Guile mode compares its structs with it.")

(defvar *record-equal-hook* nil
  "NIL, or a function of two structure objects and the function comparing
their parts: whether they are EQUAL?, or :PASS to leave them to
*EQUAL-EXTENSION*.  The Chez mode compares records with it, by the
procedures of record-type-equal-procedure.")

(defun structure-equal (obj1 obj2 recur)
  (let ((r (if *record-equal-hook* (funcall *record-equal-hook* obj1 obj2 recur) :pass)))
    (cond ((not (eq r :pass)) r)
	  (*equal-extension* (funcall *equal-extension* obj1 obj2 recur)))))

;;; File names.  Lisp's pathname syntax has wildcards; a Scheme program's
;;; string is the file system's own name, whatever characters are in it.
;;; (A leading ~ is still the home directory, where the host has it so.)

(defun file-pathname (name)
  "The pathname of the file that string NAME names."
  (merge-pathnames
   (if (and (stringp name) (plusp (length name)) (char/= (char name 0) #\~))
       #+sbcl (sb-ext:parse-native-namestring name)
       #-sbcl (if (find-if (lambda (c) (find c "*?[\\")) name) (uiop:parse-native-namestring name) name)
       name)))

(defun file-present-p (name)
  "Whether there's a file, or a directory, that string NAME names."
  #+sbcl
  (when (and (stringp name) (plusp (length name)) (char/= (char name 0) #\~)
	     (or (char= (char name 0) #\/) (equal (namestring *default-pathname-defaults*) "")))
    ;; one system call, where PROBE-FILE makes one for each part of the name
    (return-from file-present-p (and (sb-unix:unix-access (plain-string name) sb-unix:f_ok) t)))
  (and (probe-file (file-pathname name)) t))

(defun scheme-equal-p (obj1 obj2)
  ;; two strings of characters first: an equal? table's keys, often
  (when (and (typep obj1 '(simple-array character (*))) (typep obj2 '(simple-array character (*))))
    (return-from scheme-equal-p (character-strings-equal obj1 obj2)))
  (let ((budget *equal-budget*))
    (declare (fixnum budget))
    (block bounded
      (labels ((walk (a b)
		 ;; round the loop for a cdr, not a call: a list's elements
		 ;; are most often settled by EQ or their types
		 (loop
		   (when (eq a b) (return t))
		   (when (minusp (decf budget)) (return-from bounded nil))
		   (cond ((consp a)
			  (unless (and (consp b)
				       (let ((x (car a)) (y (car b))) (or (eq x y) (walk x y))))
			    (return nil))
			  (setq a (cdr a) b (cdr b)))
			 ((simple-vector-p a)
			  (return
			    (and (simple-vector-p b) (= (length a) (length b))
				 (loop for x across a for y across b
				       always (or (eq x y) (walk x y))))))
			 ((typep a 'double-float) (return (scheme-eqv-p a b)))
			 ((and (typep a '(simple-array character (*))) (typep b '(simple-array character (*))))
			  (return (character-strings-equal a b)))
			 ;; not EQ (a fixnum may be an object elsewhere: ABCL's are)
			 ((or (typep a '(or fixnum character symbol)) (typep b '(or fixnum character symbol)))
			  (return #+sbcl nil #-sbcl (eql a b)))
			 (t (return (equal-step a b #'walk)))))))
	(return-from scheme-equal-p (walk obj1 obj2))))
    (let ((parents (make-hash-table :test 'eq)))
      (labels ((class-root (x)
		 (let ((p (gethash x parents)))
		   (if (null p)
		       x
		       (let ((root (class-root p)))
			 (setf (gethash x parents) root)
			 root))))
	       (walk (a b)
		 (if (and (or (consp a) (simple-vector-p a) (typep a 'structure-object))
			  (or (consp b) (simple-vector-p b) (typep b 'structure-object)))
		     (let ((ra (class-root a)) (rb (class-root b)))
		       (or (eq ra rb)
			   (progn (setf (gethash ra parents) rb)
				  (equal-step a b #'walk))))
		     (equal-step a b #'walk))))
	(walk obj1 obj2)))))

(defun equal-step (obj1 obj2 recur)
  (cond ((scheme-eqv-p obj1 obj2) t)
	;; boxes are equal? when their contents are, as in Chez and Racket
	((box-p obj1)
	 (and (box-p obj2) (funcall recur (box-contents obj1) (box-contents obj2))))
	;; the extension's objects are structure instances, and may be
	;; EQUAL? to vectors (a Guile array to the vector it views)
	((and (or *equal-extension* *record-equal-hook*)
	      (or (typep obj1 'structure-object) (typep obj2 'structure-object)))
	 (structure-equal obj1 obj2 recur))
        ((consp obj1)			;pair?
         (and (consp obj2)
	      (funcall recur (car obj1) (car obj2))
	      (funcall recur (cdr obj1) (cdr obj2))))
	((stringp obj1)			;string?
	 (and (stringp obj2) (strings-equal obj1 obj2)))
	((simple-vector-p obj1)
	 (and (simple-vector-p obj2)
	      (let ((z (length (the simple-vector obj1))))
		(declare (fixnum z))
		(and (= z (length (the simple-vector obj2)))
		     (do ((i 0 (+ i 1)))
			 ((= i z) t)
		       (declare (fixnum i))
		       (when (not (funcall recur
					   (aref (the simple-vector obj1) i)
					   (aref (the simple-vector obj2) i)))
			 (return nil)))))))
	;; R7RS bytevectors
	((typep obj1 '(array (unsigned-byte 8) (*)))	; a slice is displaced
	 (and (typep obj2 '(array (unsigned-byte 8) (*)))
	      (equalp obj1 obj2)
	      (or (null *bytevector-type*)
		  (equal (funcall *bytevector-type* obj1) (funcall *bytevector-type* obj2)))))
	((bit-vector-p obj1)
	 (and (bit-vector-p obj2) (equal obj1 obj2)))
	;; SRFI 4 vectors: the same type, and elements EQV?
	((numeric-vector-tag obj1)
	 (and (typep obj2 '(simple-array * (*)))
	      (equal (array-element-type obj1) (array-element-type obj2))
	      (= (length obj1) (length obj2))
	      (every #'scheme-eqv-p obj1 obj2)))
	(*equal-extension* (funcall *equal-extension* obj1 obj2 recur))
        (t nil)))


; Handy things.

; ERROR, WARN, SYNTAX-ERROR (nonstandard)

(defun scheme-error (message &rest irritants)
  (signal-scheme-condition #'error message irritants))

(defun scheme-warn (message &rest irritants)
  (signal-scheme-condition #'warn message irritants))

;;; The reader's errors are Lisp READER-ERRORs, which Scheme handlers see
;;; as &lexical conditions, so that R7RS's read-error? is true of them.

(define-condition scheme-reader-error (reader-error simple-condition) ()
  (:report (lambda (c stream)
	     (apply #'format stream (simple-condition-format-control c)
		    (simple-condition-format-arguments c)))))

(defun scheme-reading-error (port message &rest irritants)
  (signal-scheme-condition
   (lambda (control &rest arguments)
     (error 'scheme-reader-error :stream port
	    :format-control control :format-arguments arguments))
   message irritants))

;;; State the reader keeps across one datum, or for a port.

(defvar *port-fold-case*
  (make-shared-hash-table :weakness :key :test 'eq)
  "Ports from which a #!fold-case or #!no-fold-case directive was read,
and whether it was #!fold-case.  Other ports fold as *FOLD-CASE* says.")

(defvar *datum-labels* '()
  "The datum labels (R7RS 2.4) defined so far in the datum being read:
an alist from label numbers to placeholders.")

(defvar *chez-reader* nil
  "Does the reader read as Chez Scheme's does (quasischeme --chez)?
Then tokens that begin like numbers but aren't, such as 2.a, are
symbols, not errors, and #!r6rs restricts a port to R6RS syntax.")

(defun chez-reader-p () *chez-reader*)

(defun skip-whitespace (port)
  "Read the ASCII whitespace (read.scm's ascii-whitespaces) next on PORT:
each of its characters went through the translated reader's dispatch
and a call of itself, and half of a source file is whitespace."
  (declare (optimize speed))
  (loop for c = (look-at-char port nil)
	while (and c (member (char-code c) '(32 10 9 12 13)))
	do (take-char port nil))
  unspecific)

;;; The reader's tokens (read.scm, SUB-READ-SYMBOL-TOKEN), read here while
;;; they hold no escape: a token was a list of its characters, consed one
;;; by one through the translated reader's calls, half of reading a data
;;; file of numbers.

(defun read-plain-token (c port terminating)
  "From C, a token's first character (read already, not \\): the token's
characters up to a terminating one (TERMINATING, the reader's vector of
which ASCII characters are; Unicode whitespace too) or the end of the
file, both left unread.  The token, (string), if it holds no \\ (nor, in
Chez mode, |); else (l . n), its characters so far last first and how
many, the \\ or | next."
  (declare (optimize speed) (simple-vector terminating))
  (let* ((short (make-string 32)) (buffer short) (n 1) (chez *chez-reader*))
    (declare (fixnum n) (type (simple-array character (*)) short buffer) (dynamic-extent short))
    (setf (schar buffer 0) c)
    (loop
      (let ((p (look-at-char port nil)))
	;; Chez's | before the terminating characters, which hold it
	(when (and p chez (char= p #\|))
	  (return (cons (nreverse (coerce (subseq buffer 0 n) 'list)) n)))
	(when (or (null p)
		  (let ((code (char-code p)))
		    (if (< code 128)
			(not (eq (svref terminating code) false))
			(char-whitespace-p p))))
	  (return (list (subseq buffer 0 n))))
	(when (char= p #\\)
	  (return (cons (nreverse (coerce (subseq buffer 0 n) 'list)) n)))
	(take-char port nil)
	(when (= n (length buffer))
	  (let ((new (make-string (* 2 n))))
	    (replace new buffer)
	    (setq buffer new)))
	(setf (schar buffer n) p)
	(incf n)))))

; Chez Scheme's #!name data other than #!eof, as (name . object): the
; Chez mode's #!base-rtd (src/chez/chez.lisp)
(defvar *sharp-bang-data* '())

(defun sharp-bang-datum (name)
  "The object #!NAME reads as, or #f if it's a directive or a comment."
  (let ((entry (and *chez-reader* (assoc name *sharp-bang-data* :test #'string=))))
    (if entry (cdr entry) false)))


;;; Chez Scheme's record syntax, #[name field ...]: read by
;;; src/read.scm and written by src/write.scm in --chez mode, through
;;; these hooks, which src/chez/host.lisp sets (record-reader and
;;; record-writer).

(defvar *record-literal-hook* nil
  "NIL, or a function of #[...]'s elements, a list: the record.")

(defun read-record-literal (elements)
  (if *record-literal-hook*
      (funcall *record-literal-hook* elements)
      (scheme-error "#[...]: no record reader")))

(defvar *write-extension* nil
  "NIL, or a function of an object, a port and the writer of its parts:
true if it wrote the object.")

;;; A Lisp boolean: the writer (write.qso) tests it with OR, where an
;;; object it doesn't know is printed (PRIN1) if this is NIL.
(defun write-extension (obj port recur)
  (and *write-extension* (funcall *write-extension* obj port recur) t))

;;; Chez Scheme's #!r6rs: after it, a port's syntax must be R6RS's
;;; (src/read.scm), in --chez mode; #!chezscheme lifts that.

(defvar *port-r6rs* (make-shared-hash-table :weakness :key :test 'eq))

(defun set-port-r6rs (port r6rs)
  (when *chez-reader*
    (setf (gethash port *port-r6rs*) r6rs)))

(defun port-r6rs-p (port)
  ;; asked of every symbol read: the table only holds ports in --chez mode
  (and *chez-reader* (values (gethash port *port-r6rs*))))

(defvar *char-category-function* nil
  "A function from a character to its Unicode general category, a string
such as \"Lu\" (src/r6rs/enums.lisp sets it).")

(defun r6rs-identifier-p (string)
  "Is STRING an R6RS identifier (R6RS 4.2.4), escapes aside?"
  (flet ((category (c) (and *char-category-function* (funcall *char-category-function* c)))
	 (subsequent-ascii-p (c) (or (alphanumericp c) (find c "!$%&*/:<=>?^_~+-.@"))))
    (flet ((initial-p (c)
	     (if (< (char-code c) 128)
		 (or (alpha-char-p c) (find c "!$%&*/:<=>?^_~"))
		 (member (category c) '("Lu" "Ll" "Lt" "Lm" "Lo" "Mn" "Nl" "No" "Pd" "Pc"
					"Po" "Sc" "Sm" "Sk" "So" "Co")
			 :test #'equal)))
	   (subsequent-p (c)
	     (if (< (char-code c) 128)
		 (subsequent-ascii-p c)
		 (member (category c) '("Lu" "Ll" "Lt" "Lm" "Lo" "Mn" "Nl" "No" "Pd" "Pc" "Po"
					"Sc" "Sm" "Sk" "So" "Co" "Nd" "Mc" "Me")
			 :test #'equal))))
      (or (member string '("+" "-" "...") :test #'string=)
	  (and (> (length string) 0)
	       (or (initial-p (char string 0))
		   (and (> (length string) 1) (string= string "->" :end1 2)))
	       (every #'subsequent-p (subseq string 1)))))))

(defvar *forward-labels* nil
  "Was a datum label referred to before its definition, as Chez Scheme
allows anywhere in the datum being read?")

(defstruct (label-placeholder (:constructor make-label-placeholder ()))
  (datum nil) (defined nil))

(defvar *port-keywords*
  (make-shared-hash-table :weakness :key :test 'eq)
  "Ports from which a #!srfi-88 directive was read: foo: is a keyword.")

(defvar *keywords* nil "Is foo: a keyword (SRFI 88) here?")

(defvar *neoteric* nil
  "Are neoteric expressions read here (SRFI 105: within curly braces)?")

;;; Alternative readers (SRFIs 49, 110, 119): after a directive such as
;;; #!sweet, a port is read by a Scheme procedure of the port, which
;;; *READER-DIRECTIVES* gives for the directive's name.  It reads with
;;; the ordinary reader itself, which then reads as usual.

(defvar *port-readers*
  (make-shared-hash-table :weakness :key :test 'eq)
  "Ports read by an alternative reader, and the reader.")

(defvar *reader-directives* '()
  "(name . function): FUNCTION, of no arguments, returns the reader
directive #!name gives a port.  (src/r7rs/front.lisp)")

(defvar *in-alternative-reader* nil)

(defun reader-directive (port name)
  "For #!NAME read from PORT: the alternative reader it selects, made
PORT's; else #f."
  (let ((entry (assoc name *reader-directives* :test #'string-equal)))
    (if entry
	(setf (gethash port *port-readers*) (funcall (cdr entry)))
	false)))

(defun call-alternative-reader (reader port)
  (let ((*in-alternative-reader* t))
    (funcall reader port)))

(defun call-with-reader-state (port thunk)
  "Read one datum from PORT by calling THUNK: case folding and keywords as
PORT's directives left them, no datum labels yet, and outside curly
braces; or with PORT's alternative reader, if it has one."
  (let ((reader (and (not *in-alternative-reader*)
		     (not (zerop (hash-table-count *port-readers*))) ; synchronized, as below
		     (gethash port *port-readers*))))
    (if reader
	(call-alternative-reader reader port)
	(call-with-reader-state-1 port thunk))))

(defun call-with-reader-state-1 (port thunk)
  ;; the tables are weak, so synchronized: looked in only when not empty
  ;; (a fifth of reading a file of numbers was these two lookups)
  (let ((*fold-case* (multiple-value-bind (fold found)
			 (if (zerop (hash-table-count *port-fold-case*))
			     (values nil nil)
			     (gethash port *port-fold-case*))
		       (if found
			   fold
			   (or *fold-case* (and *fold-case-default* (funcall *fold-case-default*))))))
	(*keywords* (if (zerop (hash-table-count *port-keywords*))
			nil
			(values (gethash port *port-keywords*))))
	(*neoteric* nil)
	(*datum-labels* '())
	(*forward-labels* nil))
    (let ((datum (funcall thunk)))
      (if *forward-labels*
	  (resolve-forward-labels port datum)
	  datum))))

(defun set-port-fold-case (port fold)
  (setf (gethash port *port-fold-case*) fold
	*fold-case* fold))

(defun set-port-keywords (port keywords)
  (setf (gethash port *port-keywords*) keywords
	*keywords* keywords))

(defun keywords-p () (if *keywords* t false))

(defun neoteric-p () (if *neoteric* t false))

(defun call-neoterically (thunk)
  (let ((*neoteric* t)) (funcall thunk)))

;;; SRFI 88's keyword objects: interned by name, distinct from symbols
;;; (and from the Lisp keywords #:name reads as).  A compiled constant
;;; is the same object when loaded.

(defstruct (keyword-object (:constructor %make-keyword-object (name)))
  (name "" :type string :read-only t))

(defvar *keyword-objects* (make-shared-hash-table :weakness :value :test 'equal))

(defun intern-keyword-object (name)
  (or (gethash name *keyword-objects*)
      (setf (gethash name *keyword-objects*) (%make-keyword-object (copy-seq name)))))

(defmethod make-load-form ((k keyword-object) &optional environment)
  (declare (ignore environment))
  `(intern-keyword-object ,(keyword-object-name k)))

(defmethod print-object ((k keyword-object) stream)
  (if *print-escape*
      (format stream "~A:" (keyword-object-name k))
      (write-string (keyword-object-name k) stream)))

;;; Array literals (SRFI 163, src/read.scm): made by a procedure of the
;;; rank, the tag (a string), the bounds ((lower . length-or-nil) ...)
;;; and the datum, which *ARRAY-LITERAL-LOADER* returns (src/r7rs/front.lisp:
;;; (srfi 163)'s) the first time one is read.

(defvar *array-literal-constructor* nil)
(defvar *array-literal-loader* nil)

(defun make-array-literal (rank tag bounds datum)
  (unless *array-literal-constructor*
    (unless *array-literal-loader*
      (scheme-reading-error nil "array literals aren't available here"))
    (setq *array-literal-constructor* (funcall *array-literal-loader*)))
  (funcall *array-literal-constructor* rank tag bounds datum))

;;; SRFI 10's #,(tag datum ...): the constructors define-reader-ctor
;;; registers, by tag.  A #,(tag ...) whose tag has none is R6RS's
;;; unsyntax.

(defvar *reader-ctors* (make-hash-table :test 'eq))

(defun reader-ctor (tag) (gethash tag *reader-ctors* false))

(defun define-reader-ctor (tag procedure)
  (setf (gethash tag *reader-ctors*) procedure)
  unspecific)

(defvar *labels-being-defined* '()
  "The datum labels whose data are being read.")

(defun read-labelled-datum (port n thunk)
  "#N=<datum>: the datum THUNK reads, in which #N# refers to itself."
  (let ((placeholder (let ((old (cdr (assoc n *datum-labels*))))
		       ;; a label defined, or being defined, already
		       (when (and old (or (label-placeholder-defined old) (member n *labels-being-defined*)))
			 (scheme-reading-error port "duplicate datum label" n))
		       (or old (make-label-placeholder)))))
    (push (cons n placeholder) *datum-labels*)
    (let ((datum (let ((*labels-being-defined* (cons n *labels-being-defined*)))
		   (funcall thunk))))
      (when (eq datum placeholder)
	(scheme-reading-error port "datum label refers only to itself" n))
      (setf (label-placeholder-datum placeholder) datum
	    (label-placeholder-defined placeholder) t)
      (replace-placeholder datum placeholder)
      datum)))

(defun datum-label-reference (port n)
  "#N#: the datum labelled N, or its placeholder while it is being read."
  (let ((placeholder (cdr (assoc n *datum-labels*))))
    (cond ((null placeholder)
	   ;; Chez Scheme's forward reference: resolved once the datum is read
	   (let ((placeholder (make-label-placeholder)))
	     (setq *forward-labels* t)
	     (push (cons n placeholder) *datum-labels*)
	     placeholder))
	  ((label-placeholder-defined placeholder)
	   (label-placeholder-datum placeholder))
	  (t placeholder))))

(defun resolve-forward-labels (port datum)
  "DATUM, its labels' placeholders replaced by what they label."
  (dolist (entry *datum-labels*)
    (unless (label-placeholder-defined (cdr entry))
      (scheme-reading-error port "undefined datum label" (car entry))))
  (flet ((value (x) (if (label-placeholder-p x) (label-placeholder-datum x) x)))
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (x)
		 ;; a record's parts are its fields' own vector
		 (let ((x (or (datum-label-parts x) x)))
		 (when (and (or (consp x) (simple-vector-p x))
			    (not (gethash x seen)))
		   (setf (gethash x seen) t)
		   (if (consp x)
		       (progn (setf (car x) (value (car x))) (walk (car x))
			      (setf (cdr x) (value (cdr x))) (walk (cdr x)))
		       (dotimes (i (length x))
			 (setf (svref x i) (value (svref x i)))
			 (walk (svref x i))))))))
	(let ((datum (value datum)))
	  (walk datum)
	  datum)))))

(defun replace-placeholder (datum placeholder)
  "Replace PLACEHOLDER by the datum it stands for, in pairs and vectors
(and the Chez mode's records)."
  (let ((seen (make-hash-table :test 'eq))
	(value (label-placeholder-datum placeholder)))
    (labels ((walk (x)
	       ;; a record's parts are its fields' own vector
	       (let ((x (or (datum-label-parts x) x)))
	       (when (and (or (consp x) (simple-vector-p x))
			  (not (gethash x seen)))
		 (setf (gethash x seen) t)
		 (if (consp x)
		     (progn
		       (if (eq (car x) placeholder) (setf (car x) value) (walk (car x)))
		       (if (eq (cdr x) placeholder) (setf (cdr x) value) (walk (cdr x))))
		     (dotimes (i (length x))
		       (if (eq (svref x i) placeholder)
			   (setf (svref x i) value)
			   (walk (svref x i)))))))))
      (walk datum))))

(defun signal-scheme-condition (fun message irritants)
  (if (or (not (stringp message))
	  (find #\~ message))
      (apply fun message irritants)
      (apply fun
	     (apply #'concatenate
		    'string
		    (if (stringp message) "~a" "~s")
		    (mapcar #'(lambda (irritant)
				(declare (ignore irritant))
				"~%  ~s")
			    irritants))
	     message
	     irritants)))

;;; Datum labels for the writer (R7RS 6.13.3): write and display label
;;; the pairs and vectors on a cycle, write-shared every one reached more
;;; than once, write-simple none.

(defvar *write-labels* nil
  "While writing, a table from the objects that need labels to their
label numbers (NIL until written), or NIL if none do.")
(defvar *write-label-count* 0)

(defvar *datum-label-parts* nil
  "NIL, or a function giving the parts, a simple vector, of an object
other than a pair or vector that may be on a cycle (the Chez mode's
records), or NIL.")

(defun datum-label-parts (x)
  (and *datum-label-parts* (not (consp x)) (not (simple-vector-p x))
       (funcall *datum-label-parts* x)))

(defun datum-labels (object shared)
  "A table of the pairs and vectors in OBJECT that need labels: those
reached more than once if SHARED, else those on a cycle.  NIL if none."
  (let ((state (make-hash-table :test 'eq))
	(labels nil))
    (labels ((need (x)
	       (unless labels (setq labels (make-hash-table :test 'eq)))
	       (setf (gethash x labels) nil))
	     (visit (x)
	       ;; True if X is new and should be walked.
	       (case (gethash x state)
		 ((nil) (setf (gethash x state) :active) t)
		 (:active (need x) nil)
		 (t (when shared (need x)) nil)))
	     (walk (x)
	       ;; Down the cdrs by iteration, so long lists don't recurse.
	       (let ((spine '()))
		 (loop
		   (cond ((consp x)
			  (unless (visit x) (return))
			  (push x spine)
			  (walk (car x))
			  (setq x (cdr x)))
			 ((and (simple-vector-p x) (plusp (length x)))
			  (when (visit x)
			    (loop for e across x do (walk e))
			    (setf (gethash x state) :done))
			  (return))
			 (t (let ((parts (datum-label-parts x)))
			      (when (and parts (visit x))
				(loop for e across parts do (walk e))
				(setf (gethash x state) :done)))
			    (return))))
		 (dolist (p spine) (setf (gethash p state) :done)))))
      (walk object))
    labels))

(defun small-tree-p (object)
  "Can OBJECT, a pair or vector, be walked to its ends in a few hundred
steps, all of them pairs, vectors and atoms?  Then nothing in it is on a
cycle, and finding that out took no table."
  (let ((left 300))
    (declare (fixnum left))
    (labels ((walk (x)			; true if it ran out
	       (loop
		 (when (minusp (decf left)) (return t))
		 (cond ((consp x) (when (walk (car x)) (return t)) (setq x (cdr x)))
		       ((simple-vector-p x) (return (some #'walk x)))
		       (t (return (and (datum-label-parts x) t)))))))
      (not (walk object)))))

(defun call-with-write-labels (object mode thunk)
  "Write OBJECT by calling THUNK, labelling as MODE says: 0, nothing; 1,
what is on a cycle; 2, whatever is shared."
  (let ((*write-labels* (and (or (consp object) (simple-vector-p object) (datum-label-parts object))
			     (/= mode 0)
			     (not (and (= mode 1) (small-tree-p object)))
			     (datum-labels object (= mode 2))))
	(*write-label-count* 0))
    (funcall thunk)))

(defun write-labelled-p (object)
  (and *write-labels* (nth-value 1 (gethash object *write-labels*))))

(defun write-label-reference (object)
  "OBJECT's label number if it has been written already, else #f."
  (or (and *write-labels* (gethash object *write-labels*)) false))

(defun write-label-definition (object)
  "A new label number for OBJECT if it needs one and has none, else #f."
  (if (and (write-labelled-p object) (null (gethash object *write-labels*)))
      (prog1 (setf (gethash object *write-labels*) *write-label-count*)
	(incf *write-label-count*))
      false))

;;; Symbols that wouldn't read back as themselves are written |like this|.

(defun symbol-needs-bars-p (name)
  (or (zerop (length name))
      (string= name ".")
      (find-if (lambda (c)
		 (or (member c '(#\( #\) #\[ #\] #\" #\; #\' #\` #\, #\| #\\))
		     (char-whitespace-p c)
		     (not (graphic-char-p c))))
	       name)
      (char= (char name 0) #\#)
      (digit-char-p (char name 0))
      ;; +5, -.5, +i, +inf.0 ...
      (and (member (char name 0) '(#\+ #\- #\.))
	   (> (length name) 1)
	   (let ((c (char name 1)))
	     (or (digit-char-p c)
		 (and (char= c #\.) (> (length name) 2) (digit-char-p (char name 2)))
		 (member (string-downcase name) '("+i" "-i" "+inf.0" "-inf.0" "+nan.0" "-nan.0")
			 :test #'string=))))))

; PP (nonstandard)

(defun pp (obj &optional (port *standard-output*))
  (let ((*print-pretty* t)
	(*print-length* nil)
	(*print-level* nil))
    (format port "~&")
    (print obj port)
    (values)))

; CALL-WITH-CURRENT-CONTINUATION: escaping only.  CATCH/THROW with a fresh
; tag rather than BLOCK/RETURN-FROM: calling the escape procedure once its
; extent has ended then signals a CONTROL-ERROR (CL requires THROW to),
; where RETURN-FROM to a dead block is undefined and can corrupt the image.

(defun call-with-escape (proc)
  (let ((tag (list 'continuation)))
    (catch tag
      (funcall proc (lambda (&rest vals)
		      (if (and vals (eq (car vals) :quasischeme-continuation-query))
			  (cons tag nil)	; its identity (src/continuations.lisp)
			  ;; its catch gone (its extent over, or the stack rebuilt
			  ;; by a re-entry without it): an error, not a throw to
			  ;; nowhere
			  (handler-case (throw tag (values-list vals))
			    (control-error ()
			      (error "an escape continuation was invoked outside its extent")))))))))

;;; Checks that name their procedure, for the error: builtin.scm's car,
;;; vector-ref and the others, inline, check their arguments with these,
;;; and a mode's error conversion asks CONDITION-WHO who failed, as
;;; Chez's "car: ..." and Racket's "vector-ref: ..." say.

(define-condition who-type-error (type-error)
  ((who :initarg :who :reader who-type-error-who))
  (:documentation "A value of the wrong type, and the name of the procedure that checked it."))

(defun signal-who-type-error (who type value)
  (error 'who-type-error :who who :datum value :expected-type type))

(defmacro the-who (type who form &environment env)
  "FORM's value, if it is of TYPE, else a type error that names WHO.
Compiled, it is SBCL's own check, which carries WHO in its context at
no cost; under SBCL's interpreter (a top-level form run once), which
keeps no contexts, an explicit test signals a WHO-TYPE-ERROR."
  #+sbcl (if (typep env 'sb-kernel:lexenv)
	     `(sb-c::the* (,type :context (:who . ,who)) ,form)
	     (let ((v (gensym "V")))
	       `(let ((,v ,form))
		  (if (typep ,v ',type) ,v (signal-who-type-error ,who ',type ,v)))))
  #-sbcl (let ((v (gensym "V")))
	   `(let ((,v ,form))
	      (if (typep ,v ',type) ,v (signal-who-type-error ,who ',type ,v)))))

(defmacro checked-svref (who vector index)
  "VECTOR's element INDEX, VECTOR's type checked by THE-WHO; the index
by SBCL's own bounds check, which names no procedure (an explicit one
cost puzzle a third more instructions)."
  `(svref (the-who simple-vector ,who ,vector) ,index))

(defmacro checked-svset (who vector index value)
  `(setf (svref (the-who simple-vector ,who ,vector) ,index) ,value))

(defmacro checked-schar (who string index)
  `(string-char (the-who string ,who ,string) ,index))

(defun condition-who (c)
  "The name (a string) of the procedure whose check signalled Lisp
condition C, if a check that names it did, else NIL."
  (typecase c
    (who-type-error (who-type-error-who c))
    #+sbcl
    (type-error (let ((context (ignore-errors (sb-kernel::type-error-context c))))
		  (and (consp context) (eq (car context) :who) (cdr context))))))

;;; A check SBCL knows will fail ((car 5), once cp0 has inlined a
;;; procedure) is compiled as a call of SB-C::%COMPILE-TIME-TYPE-ERROR,
;;; whose condition doesn't keep the context: given THE-WHO's, it
;;; signals a WHO-TYPE-ERROR instead.
#+sbcl
(sb-int:encapsulate
 'sb-c::%compile-time-type-error 'who
 (lambda (f &rest args)
   (let ((context (car (last args))))
     (if (and (consp context) (eq (car context) :who) (consp (first args)))
	 (signal-who-type-error (cdr context) (second args) (car (first args)))
	 (apply f args)))))
