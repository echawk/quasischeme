; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-

;;;; Tests of the runtime's SBCL requirements and compiler workarounds.
;;;;
;;;; CLOSURE-INIT's card mark: a LABELS group's closures are made
;;;; one by one, a collection possibly between, and stored in each other
;;;; after; without the mark, a closure promoted meanwhile held siblings
;;;; the next collection freed (Guile's reader, after some 100,000
;;;; reads: heap_scavenge failure).  Checked twice: the code has the mark,
;;;; and groups made under frequent collections, with the collector
;;;; verifying the heap, stay intact.
;;;;
;;;; Usage:  sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-sbcl-tests.lisp

(require :asdf)

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(defun load-system (system)
  (if (find-package "QL")
      (uiop:symbol-call "QL" "QUICKLOAD" system :silent t)
      (asdf:load-system system)))

(let* ((here (make-pathname :name nil :type nil
			    :defaults (or *load-truename* *load-pathname*)))
       (root (merge-pathnames (make-pathname :directory '(:relative :up))
			       here)))
  (pushnew (truename root) asdf:*central-registry* :test #'equal))

(defvar *run* 0)
(defvar *passed* 0)

(defmacro check (name form)
  `(progn (incf *run*)
	  (if ,form
	      (incf *passed*)
	      (format t "~&FAIL ~A~%" ,name))))

(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (load-system :quasischeme/rts)))

(defun function-cell-round-trip (setter)
  (let ((symbol (gensym))
        (first (lambda () :first))
        (second (lambda () :second)))
    (funcall setter symbol first)
    (and (eq (funcall symbol) :first)
         (progn (funcall setter symbol second)
                (eq (funcall symbol) :second))
         (progn (funcall setter symbol 3)
                (not (fboundp symbol)))
         (progn (funcall setter symbol first)
                (eq (funcall symbol) :first)))))

(check "a Scheme procedure assignment updates and clears the Lisp function cell"
       (function-cell-round-trip #'qs::set-function-cell))

#+sbcl
(check "the portable function-cell operations work without the SBCL export"
       (let ((package (find-package "SB-KERNEL")))
         (multiple-value-bind (symbol status) (find-symbol "FDEFN-MAKUNBOUND" package)
           (sb-ext:without-package-locks
             (unwind-protect
                  (progn
                    (when (eq status :external) (unexport symbol package))
                    (function-cell-round-trip
                     (compile nil '(lambda (name value)
                                     (qs::set-function-cell-form name value)))))
               (when (eq status :external) (export symbol package)))))))

;;; QSM-0.16: the size is a C unsigned int.  A 64-bit write cleared the
;;; variable after it, the page size SAVE-LISP-AND-DIE divides by.
#+sbcl
(check "setting the thread stack size leaves the variable after it alone"
       (flet ((next-variable ()
                (ldb (byte 32 32)
                     (sb-alien:extern-alien "thread_control_stack_size"
                                            (sb-alien:unsigned 64)))))
         (let ((size (qs::thread-stack-size))
               (next (next-variable))
               (smaller (* 32 1024 1024)))
           (unwind-protect
                (progn
                  (qs:limit-thread-stack-size smaller)
                  (and (= (qs::thread-stack-size) smaller)
                       (= (next-variable) next)
                       ;; only ever lowered
                       (progn (qs:limit-thread-stack-size size)
                              (= (qs::thread-stack-size) smaller))))
             (setf (qs::thread-stack-size) size)))))

;;; A group of closures that hold each other and many variables, as
;;; %read's do: the delayed CLOSURE-INITs store younger siblings.
(defun make-group (a b c d e f)
  (labels ((p (x) (if (eq x a) #'q (list b c d e f)))
	   (q (x) (if (eq x b) #'r (list a c d e f)))
	   (r (x) (if (eq x c) #'s (list a b d e f)))
	   (s (x) (if (eq x d) #'p (list a b c e f))))
    #'p))

#+(and sbcl arm64)
(check "closure-init marks the card"
       (let ((text (with-output-to-string (*standard-output*)
		     (disassemble (compile nil '(lambda (a b)
						 (labels ((f (x) (if (eq x a) #'g b))
							  (g (y) (if (eq y b) #'f a)))
						   (list #'f #'g))))))))
	 ;; a mark for each closure stored in a sibling (four), at least
	 (>= (loop for start = 0 then (1+ i)
		   for i = (search "CARDTABLE" text :start2 start)
		   while i count t)
	     4)))

#+(and sbcl x86-64 gencgc)
(check "closure-init marks cards for sibling closures on x86-64"
       (let ((text (with-output-to-string (*standard-output*)
                     (disassemble #'make-group))))
         ;; The x86-64 software barrier writes a byte to the card table.
         ;; Unpatched Linux SBCL 2.6.10 emits no byte stores in this group.
         (>= (loop for start = 0 then (1+ i)
                   for i = (search "MOV BYTE PTR [" text :start2 start)
                   while i count t)
             4)))

#+sbcl
(check "closure groups survive collections between their closures"
       (let ((keep (make-array 1024 :initial-element nil))
	     (old (sb-ext:bytes-consed-between-gcs)))
	 (setf (sb-ext:bytes-consed-between-gcs) (* 256 1024))
	 (unwind-protect
	      (dotimes (i 400000)
		(let ((a (list i)) (b (list i)) (c (list i)) (d (list i)))
		  (setf (svref keep (mod i 1024))
			(list a b c d (make-group a b c d (make-string 2) (list i))))))
	   (setf (sb-ext:bytes-consed-between-gcs) old))
	 (sb-ext:gc :full t)
	 ;; without the mark, a sibling's slot comes to hold whatever reused
	 ;; its memory: a type error, or worse
	 (ignore-errors
	  (every (lambda (e)
		   (destructuring-bind (a b c d p) e
		     (let* ((q (funcall p a)) (r (funcall q b)) (s (funcall r c)))
		       (eq (funcall s d) p))))
		 keep))))

;;; ASSIGNMENT-GROUP (src/sbcl-compiler.lisp): SBCL 2.6.10's own takes 30
;;; seconds for this form, the replacement 3 (400 functions: 4 s and 0.8)
#+sbcl
(check "local functions that tail call each other compile in reasonable time"
       (let* ((n 400)
	      (names (coerce (loop for i below n collect (intern (format nil "STATE-~D" i))) 'vector))
	      (form `(lambda (x y v)
		       (declare (fixnum x y) (simple-vector v))
		       (labels ,(loop for i below n
				      collect `(,(svref names i) (a b)
						(if (typep a 'fixnum)
						    (let ((c (logand (+ a ,i) 1023)))
						      (if (typep b 'fixnum)
							  (,(svref names (mod (* 7 (1+ i)) n))
							   (logand (- c b) 4095) (svref v (logand c 7)))
							  (,(svref names (mod (+ 3 i) n)) c 1)))
						    (list a b))))
			 (list ,@(loop for i below n by 5 collect `(function ,(svref names i)))
			       (state-0 x y)))))
	      (start (get-internal-run-time)))
	 (compile nil form)
	 (< (/ (- (get-internal-run-time) start) internal-time-units-per-second) 2.5)))

;;; QSM-0.51: a guardian's search while another thread is in a collection.
;;; SB-EXT:SEARCH-ROOTS ends the process within seconds of this ("No stack
;;; pointer for ...") or signals an error ("Could not stop all threads").
#+(and sbcl sb-thread)
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (load-system :quasischeme/r6rs)))

#+(and sbcl sb-thread)
(check "guardians look for their objects while another thread collects"
       (flet ((call (name &rest args) (apply (find-symbol name "QUASISCHEME-R6RS") args)))
	 (let* ((old (sb-ext:bytes-consed-between-gcs))
		(guardian (call "NEW-GUARDIAN")) (kept (list 'kept)) (stop nil) (garbage nil)
		(end (+ (get-internal-real-time) (* 5 internal-time-units-per-second)))
		;; They stop by the clock too: collecting all the time, they can
		;; keep the thread that would stop them from ever running.
		(threads (loop repeat 3
			       collect (sb-thread:make-thread
					(lambda ()
					  (loop until (or stop (> (get-internal-real-time) end))
						do (setq garbage (make-list 10000)))
					  garbage))))
		(back '()) (rounds 0))
	   ;; a hang says where
	   (sb-thread:make-thread
	    (lambda ()
	      (sleep 120)
	      (unless stop
		(format t "~&The guardians' test hangs, after ~D rounds:~%~S~%" rounds
			(ignore-errors (funcall (find-symbol "BACKTRACE-ALL-THREADS" "SB-DEBUG"))))
		(finish-output)
		(sb-ext:exit :code 1 :abort t))))
	   (flet ((ask ()
		    (call "NOTE-FULL-COLLECTION")
		    (loop for x = (call "GUARDIAN-NEXT" guardian)
			  while (consp x) do (push x back))))
	     (unwind-protect
		  (progn
		    (setf (sb-ext:bytes-consed-between-gcs) (* 512 1024))
		    (call "GUARDIAN-REGISTER" guardian kept)
		    (loop while (< (get-internal-real-time) end)
			  do (incf rounds)
			     (call "GUARDIAN-REGISTER" guardian (list rounds))
			     (sb-thread:thread-yield)
			     (ask)))
	       (setq stop t)
	       (setf (sb-ext:bytes-consed-between-gcs) old)
	       (dolist (thread threads) (sb-thread:join-thread thread :default nil)))
	     ;; an object still held never comes back
	     (sb-ext:gc :full t)
	     (ask)
	     (and back (not (member kept back :test #'eq)))))))

;;; QSM-0.54: the search took 4 ms for each object a guardian held.
#+sbcl
(check "a guardian of 3000 objects gives back the dead ones, in order, in good time"
       (flet ((call (name &rest args) (apply (find-symbol name "QUASISCHEME-R6RS") args)))
	 (let ((guardian (call "NEW-GUARDIAN")) (held (make-array 1000)) (back '()))
	   (dotimes (i 3000)
	     (let ((object (list i)))
	       (when (zerop (mod i 3)) (setf (svref held (floor i 3)) object))
	       (call "GUARDIAN-REGISTER" guardian object i)))
	   (sb-ext:gc :full t)
	   (call "NOTE-FULL-COLLECTION")
	   (let ((start (get-internal-real-time)))
	     (loop for x = (call "GUARDIAN-NEXT" guardian)
		   while (integerp x) do (push x back))
	     (setq back (nreverse back))
	     (and (every (lambda (x) (plusp (mod x 3))) back)
		  (apply #'< back)
		  ;; the stack may still hold one or two
		  (> (length back) 1990)
		  (< (- (get-internal-real-time) start) (* 4 internal-time-units-per-second))
		  (= 3000 (+ (length back) (length (call "GUARDIAN-UNREGISTER" guardian))))
		  (loop for object across held for i from 0 by 3 always (eql (car object) i)))))))

(format t "~&SBCL: ~D of ~D tests passed.~%" *passed* *run*)
(uiop:quit (if (= *passed* *run*) 0 1))
