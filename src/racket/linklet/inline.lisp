; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-RACKET -*-

;;;; Racket's primitives compiled inline, as src/psyntax.lisp's
;;;; *INLINE-PRIMITIVES* are the host's: a compiler macro on the host
;;;; global racket:NAME does the usual case where it's called, and calls
;;;; the primitive for any other (its error, a chaperone's redirection).
;;;;
;;;; And what the compiler emits for a struct's procedures, whose shape it
;;;; knows (compiler.lisp, STRUCT-OPERATIONS): the tests and field
;;;; accesses of a plain instance (native/structs.lisp).

(in-package "QUASISCHEME-RACKET")

(defmacro %plain-rstruct-p (x)
  "Whether X, a variable, is a plain instance: of exactly RSTRUCT's
layout, so neither a chaperone (CSTRUCT) nor applicable."
  #+sbcl
  `(and (sb-kernel:%instancep ,x)
	(eq (sb-kernel:%instance-layout ,x)
	    (load-time-value (sb-kernel:find-layout 'rstruct) t)))
  ;; elsewhere nothing is known to be one, and every operation is the call
  #-sbcl `(progn ,x nil))

(defmacro %plain-rstruct-type (x)
  #+sbcl `(sb-kernel:%instance-ref ,x sb-vm:instance-data-start)
  #-sbcl `(rstruct-type ,x))
(defmacro %plain-rstruct-field (x i)
  #+sbcl `(sb-kernel:%instance-ref ,x (+ ,i +rstruct-fields-start+))
  #-sbcl `(struct-field ,x ,i))
(defmacro %known (type x)
  "X, whose type is known to be TYPE."
  #+sbcl `(sb-ext:truly-the ,type ,x)
  #-sbcl `(the ,type ,x))
(defmacro %vector-element (v i)
  "Element I of V, known to be a simple vector that long."
  `(locally (declare (optimize (speed 1) (safety 0))) (svref (%known simple-vector ,v) ,i)))
(defmacro %maybe-instance-p (x)
  "False only if X is no structure at all."
  #+sbcl `(sb-kernel:%instancep ,x)
  #-sbcl `(progn ,x t))

(defmacro %plain-rbox-p (x)
  "Whether X, a variable, is a mutable box and no chaperone: of exactly
RBOX's layout, neither a CBOX nor an IMMUTABLE-RBOX."
  #+sbcl
  `(and (sb-kernel:%instancep ,x)
	(eq (sb-kernel:%instance-layout ,x)
	    (load-time-value (sb-kernel:find-layout 'rbox) t)))
  #-sbcl `(and (rbox-p ,x) (not (cbox-p ,x)) (not (immutable-rbox-p ,x))))

(defparameter *racket-inline-primitives*
  `(("add1" (z) (typecase z (fixnum (+ z 1)) (double-float (+ z 1d0)) (t :call)))
    ("sub1" (z) (typecase z (fixnum (- z 1)) (double-float (- z 1d0)) (t :call)))
    ("void" () *void*)
    ("void?" (x) (if (eq x *void*) t qs:false))
    ("box?" (x) (if (rbox-p x) t qs:false))
    ("unbox" (b) (if (and (rbox-p b) (not (cbox-p b))) (rbox-value b) :call))
    ("unsafe-unbox*" (b) (if (and (rbox-p b) (not (cbox-p b))) (rbox-value b) :call))
    ,@(loop for name in '("set-box!" "set-box*!" "unsafe-set-box!" "unsafe-set-box*!")
	    collect `(,name (b x) (if (%plain-rbox-p b)
				      (progn (setf (rbox-value (%known rbox b)) x) *void*)
				      :call)))
    ("mpair?" (x) (if (mpair-p x) t qs:false))
    ("checked-ref" (x name) (if (eq x qs:unassigned) :call x))
    ("checked-local" (x name) (if (eq x qs:unassigned) :call x))
    ("variable-constant?" (v) (if (linklet-variable-constant (%known linklet-variable v)) t qs:false))
    ("mcar" (p) (if (mpair-p p) (mpair-car p) :call))
    ("mcdr" (p) (if (mpair-p p) (mpair-cdr p) :call))
    ("unsafe-mcar" (p) (if (mpair-p p) (mpair-car p) :call))
    ("unsafe-mcdr" (p) (if (mpair-p p) (mpair-cdr p) :call))
    ("fxvector-ref" (v k)
     (if (and (fxvector-p v) (typep k 'fixnum) (< -1 k (length (fxvector-items v))))
	 (svref (fxvector-items v) k)
	 :call))
    ("unsafe-fxvector-ref" (v k)
     (if (and (fxvector-p v) (typep k 'fixnum) (< -1 k (length (fxvector-items v))))
	 (svref (fxvector-items v) k)
	 :call))
    ("fxvector-set!" (v k x)
     (if (and (fxvector-p v) (typep k 'fixnum) (< -1 k (length (fxvector-items v))) (typep x 'fixnum))
	 (progn (setf (svref (fxvector-items v) k) x) *void*)
	 :call))
    ("unsafe-fxvector-set!" (v k x)
     (if (and (fxvector-p v) (typep k 'fixnum) (< -1 k (length (fxvector-items v))) (typep x 'fixnum))
	 (progn (setf (svref (fxvector-items v) k) x) *void*)
	 :call))
    ("fxvector-length" (v) (if (fxvector-p v) (length (fxvector-items v)) :call))
    ("unsafe-fxvector-length" (v) (if (fxvector-p v) (length (fxvector-items v)) :call))

    ,@(loop for name in '("unsafe-struct-ref" "unsafe-struct*-ref")
	    collect `(,name (x k) (if (and (%plain-rstruct-p x) (typep k '(integer 0 1000)))
				      (%plain-rstruct-field x k)
				      :call)))
    ,@(loop for name in '("unsafe-struct-set!" "unsafe-struct*-set!")
	    collect `(,name (x k v) (if (and (%plain-rstruct-p x) (typep k '(integer 0 1000)))
					(progn (setf (%plain-rstruct-field x k) v) *void*)
					:call)))
    ;; A struct type TY's operations.  TY is the variable the type is
    ;; defined in, which may not be set yet: it's no RSTRUCT's type then.
    ("plain-instance?" (x ty depth)	; of TY, which has DEPTH ancestors, or a subtype
     (if (and (%plain-rstruct-p x)
	      (or (eq (%plain-rstruct-type x) ty)
		  (let ((all (struct-type-ancestors (%known struct-type (%plain-rstruct-type x)))))
		    (and (> (length all) depth) (eq (svref all depth) ty)))))
	 t qs:false))
    ("never-instance?" (x ty)
     ;; surely no instance of TY, which X isn't a plain one of: X is no
     ;; instance at all, or a plain one of another type
     (if (and (struct-type-p ty)
	      (if (%maybe-instance-p x) (%plain-rstruct-p x) (not (functionp x))))
	 t qs:false))
    ("plain-ref" (x i) (%plain-rstruct-field x i))
    ("plain-set!" (x i v) (progn (setf (%plain-rstruct-field x i) v) *void*))
    ("simple-type?" (ty n) (if (and (struct-type-p ty) (eql (struct-type-simple ty) n)) t qs:false)))
  "(racket-name lambda-list body), as in QSX::*INLINE-PRIMITIVES*.")

(defparameter *max-inline-fields* 16
  "A constructor of more fields than this is always called.")

(defun install-racket-inline-primitives ()
  ;; the ones only the compiler emits: called, they do the same
  (qsx:defhost "racket:plain-instance?" (x ty depth)
    (declare (ignore depth))
    (bool (and (%plain-rstruct-p x) (subtype-p (%plain-rstruct-type x) ty))))
  (qsx:defhost "racket:never-instance?" (x ty)
    (bool (and (struct-type-p ty) (not (struct-instance-p x)))))
  (qsx:defhost "racket:plain-ref" (x i) (struct-field x i))
  (qsx:defhost "racket:plain-set!" (x i v) (setf (struct-field x i) v) *void*)
  (qsx:defhost "racket:simple-type?" (ty n) (bool (and (struct-type-p ty) (eql (struct-type-simple ty) n))))
  (qsx:defhost "racket:plain-new" (ty &rest fields) (make-rstruct ty (coerce fields 'simple-vector)))
  (let ((names '("racket:plain-instance?" "racket:never-instance?" "racket:plain-ref" "racket:plain-set!"
		 "racket:simple-type?" "racket:plain-new")))
    (qsx::register-primitive-names names)
    (pushnew "racket:void" qsx::*void-names* :test #'string=)
    (qsx::type-primitive-as "racket:make-vector" "make-vector")	; and forgets the table
    (qsx::register-inert-primitives
     (append '("racket:add1" "racket:sub1" "racket:void?" "racket:box?" "racket:mpair?" "racket:mcar"
	       "racket:mcdr" "racket:void" "racket:variable-ref" "racket:safe-ref" "racket:safe-variable-ref")
	     names)))
  (loop for (name . entry) in *racket-inline-primitives*
	do (let ((global (qsx::location (qsx::sym (concatenate 'string "racket:" name)))))
	     (setf (get global 'qsx::inline-primitive) t
		   (compiler-macro-function global) (qsx::inline-primitive-expander global (list entry)))))
  (setf (compiler-macro-function (qsx::location (qsx::sym "racket:plain-new")))
	(lambda (form env)
	  (declare (ignore env))
	  (if (eq (car form) 'funcall)
	      form
	      (let ((ty (gensym "TYPE")) (vars (loop for nil in (cddr form) collect (gensym "F"))))
		`(let (,(list ty (second form)) ,@(mapcar #'list vars (cddr form)))
		   (rstruct* ,ty ,@vars))))))
  ;; an import's, an export's or a split linklet's variable's value: the
  ;; variable object is a parameter, or an element of the vector of them;
  ;; if it's one of a definition that has run by then (MARK-DEFINED-CELLS),
  ;; it has a value
  (flet ((element (form)
	   ;; what a reference by (racket:cell cells i) reads, and whether
	   ;; it's known to be defined
	   (and (consp form) (= (length form) 3) (symbolp (second form)) (constantp (third form))
		(let ((defined (eq (car form) (qsx::location (qsx::sym "racket:defined-cell")))))
		  (and (or defined (eq (car form) (qsx::location (qsx::sym "racket:cell"))))
		       (list `(%vector-element ,(second form) ,(third form)) defined))))))
    (dolist (name '("racket:cell" "racket:defined-cell"))
      (qsx:defhost name (cells i) (svref cells i))
      (qsx::register-primitive-names (list name))
      (qsx::register-inert-primitives (list name))
      (setf (compiler-macro-function (qsx::location (qsx::sym name)))
	    (lambda (form env)
	      (declare (ignore env))
	      (or (first (element form)) form))))
    (dolist (name '("racket:variable-ref" "racket:safe-variable-ref"))
      (let ((global (qsx::location (qsx::sym name))))
	(setf (compiler-macro-function global)
	      (lambda (form env)
		(declare (ignore env))
		(let ((cell (second form)))
		  (if (or (eq (car form) 'funcall) (/= (length form) 2)
			  (not (or (symbolp cell) (element cell))))
		      form
		      (destructuring-bind (cell defined) (or (element cell) (list cell nil))
			(let ((x (gensym "VALUE"))
			      (value `(linklet-variable-value (%known linklet-variable ,cell))))
			  (if defined
			      value
			      `(let ((,x ,value))
				 (if (eq ,x +undefined+) (funcall #',global ,cell) ,x)))))))))))))
