; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-
;;;; cpunpack: loops over vectors of flonums, on unboxed copies
;;;; (docs/flonum-vectors.md), the first thing cptypes does to a form.
;;;;
;;;;   (let outer ((m 2))
;;;;     (when (< m n)
;;;;       (let inner ((i 0))
;;;;         (when (< i n)
;;;;           (vector-set! v i (* 0.5 (+ (vector-ref v i) (vector-ref v (- n i 1)))))
;;;;           (inner (+ i 1))))
;;;;       (outer (* m 2))))
;;;;
;;;; makes a flonum, sixteen bytes, for each store.  A nest of loops like
;;;; this one, that does nothing with some vectors but read and write their
;;;; elements, and stores only flonums, gets a second version that works on
;;;; copies of them that are Lisp vectors of double-floats:
;;;;
;;;;   (let ((w (%cp-unpacking v)))
;;;;     (let outer ((m 2))
;;;;       (if (%cp-unpack? w)
;;;;           (if (%cp-unpack! w)
;;;;               (%cp-unpacked-run w
;;;;                 (lambda ()
;;;;                   (let ((u (%cp-unpacked w 0)))
;;;;                     (let outer ((m m)) ... (%cp-unpacked-set! u i (* 0.5 ...) w) ...))))
;;;;               (outer m))
;;;;           (when (< m n)
;;;;             (let inner ((i 0))
;;;;               (%cp-unpacking-count! w 3)
;;;;               ...)))))
;;;;
;;;; Whether copying pays depends on how often the loops go over the vectors,
;;;; which the compiler can't know.  So the nest starts as it was, and
;;;; counts what it reads and writes.  Once that's more than twice what the
;;;; vectors hold, as after a pass or two over them, the next turn of the outer
;;;; loop goes on in the second version, if the vectors hold only flonums
;;;; (%CP-UNPACK!).  So a nest that goes over a vector once, reading and
;;;; writing each element, never copies it, nor does one that visits a few
;;;; elements of a big one.
;;;;
;;;; Nobody may see a vector while its elements are elsewhere.  In the nest
;;;; there are no calls but its loops' and those of primitives that look at
;;;; no vector, and no other vector is read or written, which might be the
;;;; same one (UNPACKABLE-NEST).  An index out of range, and any other error,
;;;; puts the elements back before it's signaled, and so does leaving the
;;;; nest any other way (%CP-UNPACKED-RUN).  Another thread sees the stores
;;;; only at the end.
;;;;
;;;; That what's stored is a flonum is for cptypes to say: the second version
;;;; is put in, the types are found, and it's taken out again if they don't
;;;; show it (WITH-UNPACKED-LOOPS).
;;;;
;;;; QUASISCHEME_UNPACK=0 turns the pass off.  It's all portable; it pays
;;;; where a vector of double-floats is unboxed.

(in-package "QUASISCHEME-PSYNTAX")

(defvar *unpack* :unset "Whether to do it: QUASISCHEME_UNPACK=0 says not.")

#+sbcl (pushnew (lambda () (setq *unpack* :unset)) sb-ext:*init-hooks*)

(defun unpack-p ()
  (when (eq *unpack* :unset)
    (setq *unpack* (and (not (equal (uiop:getenv "QUASISCHEME_UNPACK") "0"))
			(not (eq (upgraded-array-element-type 'double-float) t)))))
  *unpack*)

(defvar *unpacked-nests* 0 "How many nests have been given such a version, for the tests.")

(defparameter *unpack-size-limit* 1000 "The biggest nest of loops, in conses, to copy.")

(defparameter *unpack-guards* 8 "The most variables to test for flonums.")

(defparameter *unpacking-primitives*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (name (append *foldable-primitives* *pure-primitives*
			  '("sin" "cos" "tan" "atan" "asin" "acos" "exp" "log" "sqrt" "expt" "exact-integer-sqrt"
			    "flsin" "flcos" "fltan" "flatan" "flexp" "fllog" "flsqrt" "flabs" "flmax" "flmin"
			    "fixnum->flonum" "fxquotient" "fxremainder" "fxmodulo" "fxmax" "fxmin"
			    "racket:void" "racket:void?" "racket:add1" "racket:sub1"
			    "%guile-null?" "%guile-not" "%guile-true" "%guile-symbol?"))
		  h)
      (setf (gethash name h) t)))
  "Primitives that neither look into what they're given nor call it.")

(defstruct nest
  letrec				; (letrec ((LOOP (lambda ...))) (LOOP arg ...))
  vectors				; the variables of those it goes over
  setter				; the name of the primitive that writes to them
  others				; the other variables in it that aren't bound in its loops
  (guards '())				; those that must hold flonums
  accesses)				; loop's lambda -> how many reads and writes in its own body

(defun unpacking-name (e)
  "The name of the primitive E calls, or NIL."
  (and (symbolp (car e)) (not (vi (car e)))
       (or (typed-name e) (primitive-name (car e)))))

(defun vector-set-name-p (name)
  (or (string= name "vector-set!") (string= name "chez:vector-set!")))

(defun unpackable-nest (e)
  "The NEST E is, a letrec, or NIL."
  (let ((vectors '()) (others '()) (bound '()) (loops '()) (setter nil) (inner nil)
	(accesses (make-hash-table :test 'eq)))
    (labels ((no () (return-from unpackable-nest nil))
	     (vector-variable (e)
	       (unless (typed-variable-p e) (no))
	       (pushnew e vectors))
	     (scan-loop (l depth)
	       (unless (and (cp-lambda-p l) (proper-list-p (cadr l))) (no))
	       (setq bound (append (cadr l) bound))
	       (setf (gethash l accesses) 0)
	       (dolist (x (cddr l)) (scan x l (1+ depth))))
	     (scan (e in depth)
	       ;; IN is the lambda of the loop E is in, DEPTH how many
	       (cond ((symbolp e) (pushnew e others))
		     ((or (atom e) (quote-p e)))
		     ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		      (case (cp-keyword (car e))
			((:if :begin) (dolist (x (cdr e)) (scan x in depth)))
			((:letrec :letrec*)
			 (dolist (b (cadr e)) (push (car b) loops) (push (car b) bound))
			 (dolist (b (cadr e)) (scan-loop (cadr b) depth))
			 (dolist (x (cddr e)) (scan x in depth)))
			(t (no))))
		     ((let-call-p e)
		      (setq bound (append (cadr (car e)) bound))
		      (dolist (x (cdr e)) (scan x in depth))
		      (scan (caddr (car e)) in depth))
		     ((not (symbolp (car e))) (no))
		     ((member (car e) loops) (dolist (x (cdr e)) (scan x in depth)))
		     (t
		      (let ((name (unpacking-name e)))
			(cond ((null name) (no))
			      ((or (and (string= name "vector-ref") (= (length e) 3))
				   (and (vector-set-name-p name) (= (length e) 4)))
			       (vector-variable (cadr e))
			       (incf (gethash in accesses))
			       (when (vector-set-name-p name) (setq setter name))
			       (when (> depth 1) (setq inner t))
			       (dolist (x (cddr e)) (scan x in depth)))
			      ((and (string= name "vector-length") (= (length e) 2))
			       (vector-variable (cadr e)))
			      ((gethash name *unpacking-primitives*)
			       (dolist (x (cdr e)) (scan x in depth)))
			      (t (no))))))))
      (let ((bindings (cadr e)))
	(unless (and (null (cdr bindings)) (null (cdddr e)) (<= (tree-size e) *unpack-size-limit*)
		     (consp (caddr e)) (eq (car (caddr e)) (car (car bindings)))
		     (not (assigned-p (car (car bindings)))))
	  (no))
	(push (car (car bindings)) loops)
	(scan-loop (cadr (car bindings)) 0))
      (and setter inner
	   ;; neither a vector nor a loop is anywhere else
	   (null (intersection vectors others)) (null (intersection vectors bound))
	   (null (intersection loops others))
	   (notany #'assigned-p bound)
	   (let ((parameters (cadr (cadr (car (cadr e))))))
	     (make-nest :letrec e :vectors (reverse vectors) :accesses accesses :setter setter
			:others (remove-if-not #'typed-variable-p
					       (union (set-difference others bound) parameters))))))))

(defun unpackable-nests (form)
  "The outermost unpackable nests in FORM."
  (let ((nests '()))
    (labels ((walk (e)
	       (cond ((atom e))
		     ((quote-p e))
		     (t (let ((nest (and (symbolp (car e)) (member (cp-keyword (car e)) '(:letrec :letrec*))
					 (consp (cadr e)) (unpackable-nest e))))
			  (if nest
			      (push nest nests)
			      (loop for x on e while (consp x) do (walk (car x)))))))))
      (walk form))
    (nreverse nests)))

(defun unpacked-version (nest)
  "NEST's letrec with its second version in it (see above).  Second value:
the variable that holds the state."
  (let* ((e (nest-letrec nest)) (binding (car (cadr e))) (loop-name (car binding)) (l (cadr binding))
	 (w (make-lexical "unpacking")) (vectors (nest-vectors nest))
	 (copies (mapcar #'fresh-variable vectors))
	 (if-name (sym "if")) (lambda-name (sym "lambda")))
    (labels ((counted (e)
	       ;; E with each inner loop counting what a turn of it does
	       (cond ((atom e) e)
		     ((quote-p e) e)
		     ((and (cp-lambda-p e) (plusp (gethash e (nest-accesses nest) 0)))
		      (list (car e) (cadr e)
			    (list* (sym "begin")
				   (list (sym "%cp-unpacking-count!") w (cp-quote (gethash e (nest-accesses nest))))
				   (mapcar #'counted (cddr e)))))
		     (t (mapcar #'counted e))))
	     (guarded (tests e)
	       ;; E, or if a variable of TESTS isn't a flonum the first version for good
	       (if (null tests)
		   e
		   (list if-name (list (sym "%cp-flonum?") (car tests))
			 (guarded (cdr tests) e)
			 (list (sym "begin") (list (sym "%cp-unpacking-stop!") w) (cons loop-name (cadr l))))))
	     (unpacked (e)
	       (cond ((atom e) e)
		     ((quote-p e) e)
		     (t (let* ((name (unpacking-name e))
			       (new (cdr (assoc name '(("vector-ref" . "%cp-unpacked-ref") ("vector-set!" . "%cp-unpacked-set!")
						       ("chez:vector-set!" . "%cp-unpacked-set!")
						       ("vector-length" . "%cp-unpacked-length"))
						:test #'equal)))
			       (i (and new (position (cadr e) vectors))))
			  (if i
			      `(,(sym new)
				,(nth i copies) ,@(mapcar #'unpacked (cddr e))
				,@(if (string= name "vector-length") '() (list w)))
			      (mapcar #'unpacked e)))))))
      (values
       `((,lambda-name (,w)
	   (,(car e)
	    ((,loop-name
	      (,(car l) ,(cadr l)
		(,if-name (,(sym "%cp-unpack?") ,w)
			  ,(guarded (nest-guards nest)
				    `(,if-name (,(sym "%cp-unpack!") ,w)
					       (,(sym "%cp-unpacked-run") ,w
						(,lambda-name ()
						  ((,lambda-name ,copies
						     ;; the arguments are the first version's parameters
						     ,(let ((copy (alpha-copy (list (car e) (list (list loop-name (unpacked l)))
										    (cp-void)))))
							(list (car copy) (cadr copy)
							      (cons (car (car (cadr copy))) (cadr l)))))
						   ,@(loop for i below (length copies)
							   collect `(,(sym "%cp-unpacked") ,w ,(cp-quote i))))))
					       (,loop-name ,@(cadr l))))
			  ,(if (cdddr l)
			       (cons (sym "begin") (mapcar #'counted (cddr l)))
			       (counted (caddr l)))))))
	    ,(caddr e)))
	 (,(sym "%cp-unpacking") ,(cp-quote (nest-setter nest)) ,@vectors))
       w))))

(defun with-unpacked-loops (form)
  "FORM with an unpacked version of each nest of loops that can have one,
whose stores are surely of flonums."
  (let ((nests (and (unpack-p) (unpackable-nests form))))
    (labels ((with-versions (nests)
	       ;; second value: ((w . nest) ...)
	       (let ((names '()))
		 (labels ((walk (e)
			    (let ((nest (and (consp e) (find e nests :key #'nest-letrec :test #'eq))))
			      (cond (nest (multiple-value-bind (new w) (unpacked-version nest)
					    (push (cons w nest) names)
					    new))
				    ((atom e) e)
				    ((quote-p e) e)
				    ((not (proper-list-p e)) e)	; a lambda list
				    (t (let ((new (mapcar #'walk e)))
					 (if (every #'eq new e) e new)))))))
		   (values (walk form) names))))
	     (flonums-stored (new names)
	       ;; the nests of NAMES that store only flonums in NEW
	       (clrhash *vi*)
	       (analyze new)
	       (infer-types new)
	       (let ((*unpacked-stores* '()) (*ptypes-next* (make-hash-table :test 'eq))
		     (*rtypes-next* (make-hash-table :test 'eq)))
		 (clrhash *vtypes*)
		 (ty new)
		 (loop for (w . nest) in names
		       unless (loop for (w2 . type) in *unpacked-stores*
				      thereis (and (eq w w2) (not (subtype-p type +flo+))))
			 collect nest))))
      (if (null nests)
	  form
	  (let ((*known* (make-hash-table :test 'eq))
		(*ptypes* (make-hash-table :test 'eq))
		(*vtypes* (make-hash-table :test 'eq))
		(*facts* (make-hash-table :test 'eq))
		(*rtypes* (make-hash-table :test 'eq))
		(*known-lambdas* (make-hash-table :test 'eq))
		(*bounds* '())
		(*after-facts* '())
		(*emit-count* 0))
	    (multiple-value-bind (new names) (with-versions nests)
	      (let ((good (flonums-stored new names)))
		;; the others with tests, where that may do
		(when (< (length good) (length nests))
		  (let ((guarded (loop for nest in (set-difference nests good)
				       do (setf (nest-guards nest) (flonum-guards nest))
				       when (nest-guards nest) collect nest)))
		    (when guarded
		      (let ((tried (append good guarded)))
			(multiple-value-setq (new names) (with-versions tried))
			(setq good (flonums-stored new names)
			      nests tried))))
		  (unless (= (length good) (length nests))
		    (setq new (if good (with-versions good) form))))
		(incf *unpacked-nests* (length good))
		(clrhash *vi*)
		(analyze new)
		new)))))))

(defun flonum-guards (nest)
  "The variables that NEST's second version should test for flonums, of
those bound outside its loops and of the outer loop's: what's added to or
multiplied, may be a flonum, as far as the types tell, and isn't used as an
integer.  A wrong guess only leaves the second version unused."
  (let ((operands '()) (integers '()))
    (labels ((variables (e)
	       (cond ((symbolp e) (list e)) ((atom e) '()) ((quote-p e) '()) (t (mapcan #'variables (cdr e)))))
	     (integer-p* (e)
	       (cond ((symbolp e) (and (typed-variable-p e) (subtype-p (var-type e) +int+)))
		     (t (multiple-value-bind (constant value) (constant-p e) (and constant (integerp value))))))
	     (walk (e)
	       (cond ((atom e)) ((quote-p e))
		     (t (let ((name (unpacking-name e)))
			  (cond ((null name))
				((member name '("+" "-" "*" "/") :test #'string=)
				 (dolist (x (cdr e)) (when (symbolp x) (pushnew x operands))))
				((or (string= name "vector-ref") (vector-set-name-p name))
				 (setq integers (append (variables (caddr e)) integers)))
				((and (member name '("<" ">" "<=" ">=" "=") :test #'string=) (some #'integer-p* (cdr e)))
				 (setq integers (append (variables e) integers)))))
			(loop for x on e while (consp x) do (walk (car x)))))))
      (walk (cadr (car (cadr (nest-letrec nest))))))
    (let ((guards (loop for v in (nest-others nest)
			when (and (member v operands) (not (member v integers))
				  (logtest (var-type v) +flo+) (not (subtype-p (var-type v) +flo+)))
			  collect v)))
      (if (> (length guards) *unpack-guards*) '() guards))))

;;; ------------------------------------------------------------------
;;; What the second version runs on

(deftype unpacked-vector () '(simple-array double-float (*)))

(defstruct (unpacking (:constructor make-unpacking (setter vectors limit)))
  (count 0 :type fixnum)		; elements read and written so far
  (limit 0 :type fixnum)		; past which copying pays
  (setter "vector-set!" :type string)	; the name of the primitive that writes to them
  (vectors '() :type list)
  (copies '() :type list))		; theirs, once made; one vector's are one

(defvar *unpackings* 0 "How many times vectors have been unpacked, for the tests.")

(defun start-unpacking (setter &rest vectors)
  (make-unpacking setter vectors
		  (if (every #'simple-vector-p vectors)
		      (max 128 (loop for v in vectors sum (* 2 (length (the simple-vector v)))))
		      most-positive-fixnum)))

(defun unpack-vectors (w)
  "Make W's copies: whether its vectors hold only flonums."
  (declare (optimize speed (safety 0) (debug 0)) (type unpacking w))
  (let ((copies '()) (vectors (unpacking-vectors w)))
    (loop for v of-type simple-vector in vectors
	  do (push (or (loop for v2 in vectors for c in (reverse copies) when (eq v v2) return c)
		       (let ((copy (make-array (length v) :element-type 'double-float)))
			 (when #+sbcl (immutable-constant-p v) #-sbcl nil
			   (setf (unpacking-limit w) most-positive-fixnum)
			   (return-from unpack-vectors qs:false))
			 (dotimes (i (length v) copy)
			   (let ((x (svref v i)))
			     (unless (typep x 'double-float)
			       (setf (unpacking-limit w) most-positive-fixnum)
			       (return-from unpack-vectors qs:false))
			     (setf (aref copy i) x)))))
		   copies))
    (setf (unpacking-copies w) (nreverse copies))
    (setq *unpackings* (logand most-positive-fixnum (1+ (the fixnum *unpackings*))))
    t))

(defun pack-vectors (w)
  "Put what's in W's copies back into the vectors."
  (declare (optimize speed (safety 0) (debug 0)) (type unpacking w))
  (loop for v of-type simple-vector in (unpacking-vectors w)
	for copy of-type unpacked-vector in (unpacking-copies w)
	do (dotimes (i (length v))
	     (let ((x (aref copy i)) (old (svref v i)))
	       (unless (and (typep old 'double-float) (eql old x))
		 (setf (svref v i) x)))))
  w)

(defun run-unpacked (w thunk)
  (unwind-protect
       (handler-bind ((serious-condition (lambda (c) (declare (ignore c)) (pack-vectors w))))
	 (funcall thunk))
    (pack-vectors w)))

(defun packed-vector (w copy)
  "The vector whose COPY is, for the primitive's own error; the elements
are back in it."
  (pack-vectors w)
  (loop for v in (unpacking-vectors w) for c in (unpacking-copies w) when (eq c copy) return v))

(defun install-cpunpack-primitives ()
  (let ((names '()))
    (flet ((primitive (name function &optional code)
	     (push name names)
	     (host-set! name function)
	     (when code
	       (set-compiler-macro (location (sym name))
		     (lambda (form env)
		       (declare (ignore env))
		       (if (and (consp form) (not (eq (car form) 'funcall)))
			   (apply code (cdr form))
			   form))))))
      (primitive "%cp-unpacking" #'start-unpacking)
      (primitive "%cp-unpacking-count!"
		 (lambda (w n) (incf (unpacking-count w) n) qs:unspecific)
		 (lambda (w n)
		   `(let ((w ,w))
		      (setf (unpacking-count w) (logand most-positive-fixnum (+ (unpacking-count w) (the fixnum ,n))))
		      qs:unspecific)))
      (primitive "%cp-unpack?"
		 (lambda (w) (qs:true? (> (unpacking-count w) (unpacking-limit w))))
		 (lambda (w) `(let ((w ,w)) (qs:true? (> (unpacking-count w) (unpacking-limit w))))))
      (primitive "%cp-unpacking-stop!"
		 (lambda (w) (setf (unpacking-limit w) most-positive-fixnum) qs:unspecific))
      (primitive "%cp-unpack!" #'unpack-vectors)
      (primitive "%cp-unpacked" (lambda (w i) (nth i (unpacking-copies w)))
		 (lambda (w i) `(the unpacked-vector (nth ,i (unpacking-copies ,w)))))
      (primitive "%cp-unpacked-run" #'run-unpacked)
      (primitive "%cp-unpacked-length" (lambda (u) (length u))
		 (lambda (u) `(length (the unpacked-vector ,u))))
      (primitive "%cp-unpacked-ref"
		 (lambda (u i w)
		   (if (and (typep i 'fixnum) (< -1 i (length u)))
		       (aref (the unpacked-vector u) i)
		       (funcall (host-ref "vector-ref") (packed-vector w u) i)))
		 (lambda (u i w)
		   `(let ((u ,u) (i ,i))
		      (declare (type unpacked-vector u))
		      (if (and (typep i 'fixnum) (< -1 i (length u)))
			  (aref u i)
			  (progn (unpacked-index-error ,w u i) (qs::not-reached))))))
      (primitive "%cp-unpacked-set!"
		 (lambda (u i x w)
		   (if (and (typep i 'fixnum) (< -1 i (length u)))
		       (progn (setf (aref (the unpacked-vector u) i) x) qs:unspecific)
		       (funcall (host-ref (unpacking-setter w)) (packed-vector w u) i x)))
		 (lambda (u i x w)
		   `(let ((u ,u) (i ,i) (x ,x))
		      (declare (type unpacked-vector u) (double-float x))
		      (if (and (typep i 'fixnum) (< -1 i (length u)))
			  (progn (setf (aref u i) x) qs:unspecific)
			  (progn (unpacked-index-error ,w u i x) (qs::not-reached)))))))
    (register-primitive-names names)))

(declaim (notinline unpacked-index-error))
(defun unpacked-index-error (w copy i &optional (x nil storing))
  "The error of VECTOR-REF, or VECTOR-SET! of X, at I, which is no index."
  (let ((v (packed-vector w copy)))
    (if storing
	(funcall (host-ref (unpacking-setter w)) v i x)
	(funcall (host-ref "vector-ref") v i))))
