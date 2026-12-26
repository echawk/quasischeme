; -*- Mode: Lisp; Syntax: Common-Lisp; Package: REVISED^4-SCHEME; -*-
; File rts.lisp / Copyright (c) 1991 Jonathan Rees / See file COPYING

;;;; Revised^4 Scheme run-time system

(in-package "REVISED^4-SCHEME") ;should already exist.

(defmacro defune (name bvl &body body)
  (let ((new-name
	 (intern (let ((string (symbol-name name)))
		   ;; Cf. perhaps-rename in p-utils.scm
		   (if (multiple-value-bind (sym status)
			   (find-symbol string (find-package "QS-LISP"))
			 (declare (ignore sym))
			 (eq status :external))
		       (concatenate 'string "." string)
		       string))
		 *package*)))
    `(progn
	    (defun ,new-name ,bvl ,@body)
	    (qs:set-value-from-function ',new-name)
	    ',name)))

; Definitions for CAR and CDR for when they are *not* open-coded: the
; same check as builtin.scm's inline one, which names its procedure.

(defune car (pair) (car (qs:the-who cons "car" pair)))

(defune cdr (pair) (cdr (qs:the-who cons "cdr" pair)))

; Non-open-coded standard Scheme procedures, in alphabetical order (almost)

; DYNAMIC-WIND, sort of.

(defune dynamic-wind (in body out)
  (funcall in)
  (unwind-protect (funcall body)
    (funcall out)))

; MAKE-PROMISE (auxiliary for DELAY macro)

(defstruct (promise (:print-function print-promise)
		    (:predicate promisep)
		    (:constructor make-promise (thunk-or-value)))
  (forced-yet-p nil)
  thunk-or-value)

(defun print-promise (obj stream escapep)
  (declare (ignore escapep))
  (if (promise-forced-yet-p obj)
      (format stream "#{Forced ~S}" (promise-thunk-or-value obj))
      (format stream "#{Delayed}")))

; FORCE

(defune force (obj)
  (cond ((promisep obj)
         (let ((tv (promise-thunk-or-value obj)))
           (cond ((promise-forced-yet-p obj) tv)
                 (t (let ((val (funcall tv)))
                      (setf (promise-thunk-or-value obj) val)
                      (setf (promise-forced-yet-p obj) t)
                      val)))))
        (t obj)))

; LIST?

(defune list? (l)			;New in R4RS
  (do ((l l (cddr l))
       (lag l (cdr lag)))
      ((not (consp l)) (qs:true? (null l)))
    (when (not (consp (cdr l)))
      (return (qs:true? (null (cdr l)))))
    (when (eq (cdr l) lag)
      (return qs:false))))

; LOAD -- forward reference to not-yet-existing EVAL module

(defune load (filespec &rest optional-args)
  (apply #'qs:scheme-load filespec optional-args))

(defune eval (form env)
  (qs:scheme-eval form env))

; MAKE-STRING

(defune make-string (size &optional (fill #\?))
  (cond (fill (make-string size :initial-element fill))
        (t (make-string size))))

; MAKE-VECTOR

(defune make-vector (size &optional (fill qs:unspecific))
  (make-sequence 'vector size :initial-element fill))

; NOT

(defune not (obj)
  (qs:true? (eq obj qs:false)))

; NUMBER->STRING

(defune number->string (num &optional (radix 10))
  (let ((radix (if (equal radix '(scheme::heur)) 10 radix)))
    (qs:format-scheme-number num radix)))

; READ

(defune read (&optional (port *standard-input*))
  (funcall qs:*scheme-read* port))

; READ-CHAR

(defune read-char (&optional (port *standard-input*))
  (qs::take-char port qs:eof-object))

(defune peek-char (&optional (port *standard-input*))
  (qs::look-at-char port qs:eof-object))

; STRING

(defune string (&rest chars)
  (coerce chars 'string))

; STRING->NUMBER

(defune string->number (string &optional (radix 10))
  (or (and (cl:eql radix 10) (qs::parse-plain-decimal string))
      (qs:parse-scheme-number string radix)
      qs:false))

(cl:defun decimal-integer-string-p (string)
  "Whether STRING is an optional sign then decimal digits: an exact integer
PARSE-INTEGER reads as Scheme does."
  (cl:and (cl:stringp string)
	  (cl:let ((n (cl:length string)) (start 0))
	    (cl:when (cl:and (cl:> n 0) (cl:member (cl:char string 0) '(#\+ #\-))) (cl:setq start 1))
	    (cl:and (cl:> n start)
		    (cl:loop for i from start below n always (cl:char<= #\0 (cl:char string i) #\9))))))

; STRING-APPEND

(defune string-append (&optional (a nil a-p) (b nil b-p) (c nil c-p) &rest more)
  (cond (more (qs::append-any-strings "string-append" (cl:list* a b c more)))
	(c-p (qs::append-3-strings "string-append" a b c))
	(b-p (qs::append-2-strings "string-append" a b))
	(a-p (qs::append-any-strings "string-append" (list a)))
	(t (make-string 0))))

; SYMBOL->STRING
;  The hair here is all to make printers written in Scheme produce
;  informative output, which wouldn't be the case if symbol->string were
;  the same as symbol-name.

(defune symbol->string (symbol)
  ;; Case is inverted between Scheme names and CL symbol names; see
  ;; INVERT-CASE in core.lisp.  The translator's own internals name CL
  ;; symbols and packages with QS-LISP:SYMBOL-NAME directly
  ;; (classify.scm's NAME->STRING, module.scm, emit.scm, reify.scm,
  ;; p-utils.scm), never through this.
  (let ((package (symbol-package symbol)))
    (cond ((or (eq package qs:scheme-package)
	       ;; Uninterned (GENSYM/MAKE-SYMBOL) symbols, e.g. hygienic
	       ;; renames, have no package to qualify with.
	       (null package)
	       ;; #:name keywords (docs/interop.md): their name
	       (keywordp symbol))
	   ;; a copy: the name is kept (SCHEME-SYMBOL-NAME), and a program
	   ;; may change the string it gets (R6RS's mutable-strings test)
	   (cl:let ((name (qs:scheme-symbol-name symbol)))
	     (cl:typecase name
	       ((cl:simple-array cl:character (cl:*)) (cl:copy-seq name))
	       (cl:simple-base-string (cl:copy-seq name))
	       (cl:t (cl:copy-seq name)))))
	  ((not (qs:scheme-symbol-p symbol))
	   (error "symbol->string: invalid argument - ~S"
		  symbol))
	  (t (multiple-value-bind (sym-again status)
		 (find-symbol (symbol-name symbol) package)
	       (declare (ignore sym-again))
	       (let ((fakename
		      (concatenate 'string
				   (if (keywordp symbol)
				       ""
				       (package-name package))
				   (if (eq status :external)
				       ":"
				       "::")
				   (symbol-name symbol))))
		 ;; A Lisp symbol (Scheme code can have them, see
		 ;; docs/interop.md): its qualified name.
		 fakename))))))

; VECTOR?

(proclaim '(inline vector?))
(defune vector? (obj)
  (qs:true? (simple-vector-p obj)))

; WRITE
; Do a real printer some time.
; It seems sensible to respect *print-pretty*, in any case.

(defune write (obj &optional (port *standard-output*))
  (funcall qs:*scheme-write* obj port)
  qs:unspecific)

(defune display (obj &optional (port *standard-output*))
  (funcall qs:*scheme-display* obj port)
  qs:unspecific)

; String ports (not required by R5RS itself, but widely provided as an
; extension, and relied on by chibi's R5RS/R7RS test suites).
;
; MAKE-STRING-OUTPUT-STREAM &co. aren't in PS's curated re-export of
; Common Lisp (see pack.lisp), so they're named with explicit package
; prefixes here rather than widening that shared allow-list.

(defune open-output-string ()
  (cl:make-string-output-stream))

(defune get-output-string (port)
  (qs::made-string (cl:get-output-stream-string port)))

(defune open-input-string (string)
  (cl:make-string-input-stream (qs::string-storage string)))

(defune call-with-output-string (proc)
  (let ((port (cl:make-string-output-stream)))
    (funcall proc port)
    (qs::made-string (cl:get-output-stream-string port))))

(defune with-output-to-string (thunk)
  (let ((port (cl:make-string-output-stream)))
    (let ((*standard-output* port))
      (funcall thunk))
    (qs::made-string (cl:get-output-stream-string port))))

(defune flush-output (&optional (port *standard-output*))
  (cl:force-output port)
  qs:unspecific)

; CASE-AUX
;  Usually this should be open-coded, but sometimes it may not be.

(defune case-aux (key key-lists else-thunk &rest clause-thunks)
  (do ((ks key-lists (cdr ks))
       (ts clause-thunks (cdr ts)))
      ((null ks) (funcall else-thunk))
    (if (member key (car ks))
	(return (funcall (car ts))))))

; RATIONALIZE - implementation from IEEE Scheme standard

(defune rationalize (x e)
  ;; Inexact if either argument is (R7RS 6.2.6).
  (flet ((nanp (x) (qs:nan-p x))
	 (infp (x) (qs:infinite-p x)))
    (cond ((or (nanp x) (nanp e)) (if (nanp x) x e))
	  ((infp e) (if (infp x) (- e e) 0d0))
	  ((infp x) x)
	  (t (let* ((e (abs e))
		    (r (simplest-rational (cl:rational (- x e)) (cl:rational (+ x e)))))
	       (if (or (cl:floatp x) (cl:floatp e)) (cl:float r 1d0) r))))))

(defun simplest-rational (x y)
  (labels ((simplest-rational-internal
	    (x y)
	    (multiple-value-bind (fx x-fx)
		(floor x)
	      (multiple-value-bind (fy y-fy)
		  (floor y)
		(if (not (< fx x))
		    fx
		    (if (= fx fy)
			(+ fx
			   (/ 1
			      (simplest-rational-internal
			       (/ 1 y-fy)
			       (/ 1 x-fx))))
			(+ 1 fx)))))))
    (if (not (< x y))
	(if (rationalp x)
	    x
	    (error "(rationalize <irrational> 0) - ~S" x))
	(if (plusp x)
	    (simplest-rational-internal x y)
	    (if (minusp y)
		(- 0
		   (simplest-rational-internal (- 0 y)
					       (- 0 x)))
		0)))))

(defune interaction-environment ()
  (declare (special qs:*current-rep-environment*))
  qs:*current-rep-environment*)

(defune scheme-report-environment (n)
  (declare (special qs:scheme-report-environment))
  (case n
    ((4 5) qs:scheme-report-environment)
    (otherwise (error "invalid scheme report: ~S" n))))

; NULL-ENVIRONMENT is specified to contain only the R5RS syntactic
; keywords, with none of the procedure bindings SCHEME-REPORT-ENVIRONMENT
; provides. This implementation doesn't distinguish the two: there's
; only one environment object here, and EVAL doesn't enforce what may
; be called in it either way, so returning the fuller environment is a
; superset, not a divergent one, of what the standard specifies.

(defune null-environment (n)
  (declare (special qs:scheme-report-environment))
  (case n
    ((4 5) qs:scheme-report-environment)
    (otherwise (error "invalid scheme report: ~S" n))))

(defune syntax-error (message &rest irritants)
  (apply #'qs:scheme-warn message irritants))
