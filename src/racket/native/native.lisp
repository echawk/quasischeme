; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-RACKET -*-

;;;; The native runtime: Racket's primitives written in Lisp, for SBCL.
;;;;
;;;; Two strategies use it:
;;;;   B  as rumble's replacement: each native procedure is a primitive
;;;;      of its instance (#%kernel unless said otherwise), and a host
;;;;      global named racket:NAME, which compiled linklets call;
;;;;   C  as overrides of rumble: a native procedure that has a :RUMBLE
;;;;      name replaces rumble's procedure of that name after rumble
;;;;      loads (hybrid/overrides.lisp), so schemify's output and
;;;;      rumble's own callers get it.
;;;; So one definition serves both, and the two stay comparable.
;;;;
;;;; A primitive whose Racket meaning is the host's own (car, +, ...) is
;;;; in *HOST-SHARED* rather than written again: compiled code calls the
;;;; host's, which the translator open-codes.

(in-package "QUASISCHEME-RACKET")

(defstruct (native (:constructor make-native (name function &key instance rumble leaf)))
  name function (instance "#%kernel") rumble
  leaf)					; calls no Racket procedure: not a continuation capture site

(defvar *natives* (make-hash-table :test 'equal) "Racket name -> NATIVE.")

(defmacro defnative (name lambda-list (&key (instance "#%kernel") rumble leaf) &body body)
  "Define native procedure NAME (Racket's name) in INSTANCE.  RUMBLE is
the name rumble defines it under, if C may override it.  LEAF: it calls
no Racket procedure (so the continuation transformation needn't treat a
call of it as a capture site)."
  `(setf (gethash ,name *natives*)
	 (make-native ,name (lambda ,lambda-list ,@body) :instance ,instance :rumble ,rumble :leaf ,leaf)))

(defun native-host-name (name)
  "The host global compiled code refers to primitive NAME by, if it has
one: every primitive the instances have that isn't host-shared."
  (and (nth-value 1 (primitive name)) (concatenate 'string "racket:" name)))

(defparameter *host-shared*
  '(;; pairs and lists
    "car" "cdr" "cons" "caar" "cadr" "cdar" "cddr" "caddr" "cdddr" "cadddr"
    "list" "append" "reverse"
    "null?" "pair?" "list?"
    ;; equivalence, booleans
    "eq?" "eqv?" "not" "boolean?"
    ;; numbers
    "+" "-" "*" "/" "=" "<" ">" "<=" ">=" "zero?" "positive?" "negative?" "odd?" "even?"
    "abs" "max" "min" "quotient" "remainder" "modulo" "gcd" "lcm" "exp" "log" "sqrt"
    "sin" "cos" "tan" "asin" "acos" "atan" "floor" "ceiling" "round" "truncate"
    "number?" "integer?" "rational?" "real?" "complex?" "exact?" "inexact?"
    "exact->inexact" "inexact->exact"
    "numerator" "denominator"
    ;; characters, strings, symbols
    "char?" "char=?" "char<?" "char>?" "char->integer" "integer->char" "char-upcase" "char-downcase"
    "char-alphabetic?" "char-numeric?" "char-whitespace?"
    "string?" "string" "make-string" "string-length" "string-ref" "string-set!" "substring"
    "string-append" "string-copy" "list->string"
    "string->symbol" "symbol->string" "symbol?" "string-upcase" "string-downcase"
    ;; vectors, bytevectors (Racket's bytes are the host's bytevectors)
    "vector" "vector?" "vector-ref" "vector-set!" "vector-length"
    "list->vector"
    ;; control
    "procedure?" "apply" "values" "call-with-values" "map" "for-each"
    "dynamic-wind")
  "Racket primitives that are the host's procedures of the same name and
behaviour.")

(defun install-natives ()
  "B: make each native procedure a primitive of its instance, and a host
global; the host-shared ones primitives too."
  (dolist (name *host-shared*)
    (let ((f (ignore-errors (qsx:host-ref name))))
      (if (functionp f)
	  (define-primitive "#%kernel" name f)
	  (warn "--racket: *host-shared* names ~A, which the host doesn't have" name))))
  (let ((leaves '()))
    (maphash (lambda (name n)
	       (define-primitive (native-instance n) name (native-function n))
	       (when (native-leaf n) (push (concatenate 'string "racket:" name) leaves)))
	     *natives*)
    (qsx::register-primitive-names leaves))
  (install-host-aliases)
  (install-compiler-helpers))

(defun install-host-globals ()
  "Each instance's primitives as host globals racket:NAME, for compiled
linklets (after every instance is filled: #%linklet's too)."
  (maphash (lambda (instance table)
	     (declare (ignore instance))
	     (maphash (lambda (name value)
			(unless (or (member name *host-shared* :test #'string=) (host-alias name))
			  (qsx:host-set! (concatenate 'string "racket:" name) value)))
		      table))
	   *primitive-instances*))

;;; ------------------------------------------------------------------
;;; What compiled linklets call (compiler.lisp)

(defun install-compiler-helpers ()
  (qsx:defhost "racket:variable-ref" (v) (variable-ref v))
  (qsx:defhost "racket:variable-set!" (v value) (variable-set v value))
  ;; a definition of a variable never set! (LOWER-SET)
  (qsx:defhost "racket:variable-define!" (v value) (variable-define v value))
  ;; a native override of a definition (ADD-NATIVE-OVERRIDES), constant or not
  (qsx:defhost "racket:variable-override!" (v value) (setf (linklet-variable-value v) value) *void*)
  ;; a reference to a procedure that can't capture (SAFE-CELLS)
  (qsx:defhost "racket:safe-variable-ref" (v) (variable-ref v))
  ;; an import that can't capture if the procedures passed it at these
  ;; positions can't (SAFE-EXPORTS)
  (qsx:defhost "racket:arg-safe-ref" (positions v) (declare (ignore positions)) (variable-ref v))
  ;; a whole linklet's struct procedure, which can't capture (SAFE-STRUCT-PROCEDURES)
  (qsx:defhost "racket:safe-ref" (v) v)
  (setf (compiler-macro-function (qsx::location (qsx::sym "racket:safe-ref")))
	(lambda (form env)
	  (declare (ignore env))
	  (if (and (consp form) (not (eq (car form) 'funcall)) (= (length form) 2)) (second form) form)))
  ;; a whole linklet's variable, where it may not have its value yet
  (qsx:defhost "racket:checked-ref" (x name)
    (if (eq x qs:unassigned)
	(raise-variable-error name "cannot reference an identifier before its definition")
	x))
  (qsx:defhost "racket:checked-local" (x name)	; and a letrec's
    (if (eq x qs:unassigned) (raise-variable-error name "cannot use before initialization") x))
  ;; whether an import is a constant (variable-reference-constant?)
  (qsx:defhost "racket:variable-constant?" (v) (bool (linklet-variable-constant v)))
  (qsx:defhost "racket:variable-reference" (instance name)
    (make-variable-reference instance name))
  (qsx:defhost "racket:unknown-primitive" (name)
    (racket-error (rname name) "undefined;~% cannot reference an identifier before its definition"))
  (qsx::host-set! "racket:empty-string" (immutable! (make-string 0)))
  (qsx:defhost "racket:assign-error" (name)
    (racket-error "set!" "assignment disallowed;~% cannot assign a primitive or imported variable: ~A" (rname name)))
  (qsx:defhost "racket:with-arity" (mask f &optional name)
    (setf (gethash f *arity-masks*) mask)
    (when name (setf (gethash f *renamed-procedures*) name))
    f)
  ;; a top-level definition's procedure, with its name (OBJECT-NAMED)
  (qsx:defhost "racket:named" (name f)
    (unless (gethash f *renamed-procedures*) (setf (gethash f *renamed-procedures*) name))
    f)
  (qsx:defhost "racket:arity-error" (args)
    (racket-arity-error "#<procedure>" (length args)))
  (qsx:defhost "racket:note-split-function" (i f)
    (setf (svref *loading-split-functions* i) f))
  (qsx:defhost "racket:call-with-mark" (key value thunk)
    (qs-r6rs::call-with-mark key value thunk))
  ;; port operations that take no procedure: they call the program's
  ;; code only through a custom port's procedures, from Lisp, where a
  ;; continuation captured can't be re-entered anyway, so a call of one
  ;; needn't be a capture site
  (qsx::register-primitive-names
   (loop for n in '("read-char" "read-byte" "read-bytes" "peek-bytes" "read-string" "peek-string"
		    "peek-char" "peek-byte" "read-line" "read-bytes-line" "read-bytes!" "read-string!"
		    "char-ready?" "byte-ready?" "write-char" "newline" "write-byte" "write-string"
		    "write-bytes" "flush-output" "port-count-lines!" "port-next-location" "file-position*"
		    "close-input-port" "close-output-port" "get-output-string" "get-output-bytes"
		    "open-input-file" "open-output-file" "open-input-output-file")
	 when (nth-value 1 (primitive n)) collect (concatenate 'string "racket:" n)))
  ;; natives that call the program's procedures only from Lisp, not in
  ;; tail position (a prop:equal+hash's equal procedure, a
  ;; prop:custom-write's write procedure): a continuation captured in one
  ;; can't be re-entered, a site or not (the native's frame is Lisp's),
  ;; so a call of one needn't be a capture site
  (qsx::register-primitive-names
   (loop for n in '("equal?" "equal-always?" "write" "display" "print" "writeln" "displayln" "println"
		    "printf" "fprintf" "eprintf" "format")
	 when (nth-value 1 (primitive n)) collect (concatenate 'string "racket:" n)))
  ;; natives that raise a non-continuable exception: a handler can't
  ;; return to their caller, so a call of one isn't a capture site
  ;; (compiler.lisp, *RAISING-NATIVES*)
  (qsx::register-primitive-names
   (remove-if-not (lambda (n) (nth-value 1 (primitive (subseq n 7)))) *raising-natives*))
  ;; #%linklet's that call nothing of the program's (racket/private/reverse
  ;; asks variable-reference-from-unsafe? at each call)
  (qsx::register-primitive-names
   '("racket:checked-ref" "racket:checked-local" "racket:variable-constant?" "racket:variable-reference?" "racket:variable-reference-from-unsafe?"
     "racket:variable-reference-constant?" "racket:variable-reference->instance"
     "racket:correlated?" "racket:correlated-e" "racket:correlated-source" "racket:correlated-line"
     "racket:correlated-column" "racket:correlated-position" "racket:correlated-span"
     "racket:correlated->datum" "racket:instance-name" "racket:instance?"))
  (qsx::register-primitive-names
   '("racket:variable-ref" "racket:safe-variable-ref" "racket:safe-ref" "racket:arg-safe-ref" "racket:named" "racket:variable-set!" "racket:variable-define!" "racket:variable-override!" "racket:variable-reference"
     "racket:unknown-primitive" "racket:assign-error" "racket:arity-error" "racket:with-arity")))

;;; ------------------------------------------------------------------
;;; Numbers and the like, where Racket's differ from the host's

;;; Racket's pairs are immutable; mutable pairs and boxes are their own types
(defstruct (rbox (:constructor make-rbox (&key value))) value)
;; An immutable box (box-immutable) is its own type, so that set-box! can tell
;; without a table to look in (IMMUTABLE-P).
(defstruct (immutable-rbox (:include rbox) (:constructor make-immutable-rbox (value))))
(defstruct (mpair (:constructor make-mpair (&key car cdr))) car cdr)

(defnative "add1" (z) (:leaf t) (qs:scheme+ z 1))
(defnative "sub1" (z) (:leaf t) (qs:scheme- z 1))
(defnative "void" (&rest args) (:leaf t) (declare (ignore args)) *void*)
(defnative "void?" (x) (:leaf t) (bool (eq x *void*)))
(defnative "box" (x) (:leaf t) (make-rbox :value x))
(defnative "unbox" (b) (:leaf t) (rbox-value b))
(defnative "set-box!" (b x) (:leaf t) (setf (rbox-value b) x) *void*)
(defnative "box?" (x) (:leaf t) (bool (rbox-p x)))
(defnative "mcons" (a d) (:leaf t) (make-mpair :car a :cdr d))
(defnative "mcar" (p) (:leaf t) (mpair-car p))
(defnative "mcdr" (p) (:leaf t) (mpair-cdr p))
(defnative "mpair?" (x) (:leaf t) (bool (mpair-p x)))


