; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-R6RS -*-

;;;; Guardians, Chez Scheme's and Guile's: an object registered with a
;;;; guardian comes back from it (or a representative does) once nothing
;;;; but guardians references it.
;;;;
;;;; SBCL can't give back an object it has collected, so a guardian holds
;;;; its objects, and asks SBCL's own heap tracer (SB-EXT:SEARCH-ROOTS's)
;;;; which of them are reachable other than through guardians.  That
;;;; walks the whole heap, so it is done only when a guardian is asked
;;;; for an object and there has been a collection since the last search:
;;;; at once after one Scheme asked for (Chez's collect, Guile's gc:
;;;; NOTE-FULL-COLLECTION), after SBCL's own at most once a second, and for
;;;; at most a tenth of the time (it takes longer the larger the heap).  An
;;;; object registered since the last collection isn't a candidate yet.
;;;; An object a stale slot of the stack still
;;;; points to (SBCL scans the stack conservatively) stays reachable, as
;;;; under a conservative collector.
;;;;
;;;; Guardians here are unordered: an object reachable only from another
;;;; guarded object comes back in the same round.  Elsewhere than SBCL,
;;;; nothing comes back.

(in-package "QUASISCHEME-R6RS")

(defstruct (guardian (:constructor %make-guardian (ordered)))
  ordered
  ;; OBJECT, REPRESENTATIVE and COLLECTIONS (*COLLECTIONS* when it was
  ;; registered) of each entry, oldest first, up to COUNT.  One vector and not
  ;; lists: the search looks through all it is told to ignore for each object
  ;; of the heap.
  (entries (vector) :type simple-vector)
  (count 0 :type fixnum)
  (ready '()))		; representatives found inaccessible, to give back

(defvar *guardians* '() "Weak pointers to the guardians.")
(defvar *guardian-lock* (bt:make-lock "guardians"))
(defvar *collections* 0 "Collections, SBCL's own and those Scheme asked for.")
(defvar *guardians-checked-at* 0 "*COLLECTIONS* when guardians were last checked.")
(defvar *asked-collection* nil "Has Scheme asked for a collection since then?")
(defvar *last-search-time* 0 "GET-INTERNAL-REAL-TIME at the end of the last search.")
(defvar *last-search-took* 0 "How long it took, in the same units.")

(defun count-collection () (incf *collections*))
#+sbcl (pushnew 'count-collection sb-ext:*after-gc-hooks*)

(defun note-full-collection ()
  "After a full collection that Scheme asked for: guardians look for
inaccessible objects the next time they're asked."
  (bt:with-lock-held (*guardian-lock*)
    ;; SBCL's hook may not have run yet: that is in its finalizer thread
    (count-collection)
    (setq *asked-collection* t)))

(defun search-due-p ()
  (and (/= *guardians-checked-at* *collections*)
       (or *asked-collection*
	   (> (- (get-internal-real-time) *last-search-time*)
	      (max internal-time-units-per-second (* 10 *last-search-took*))))))

(defun new-guardian (&optional ordered)
  (let ((g (%make-guardian ordered)))
    (bt:with-lock-held (*guardian-lock*)
      (push (tg:make-weak-pointer g) *guardians*))
    g))

(defun heap-object-p (x)
  "Can X be collected (it isn't a fixnum, character, or the like)?"
  (not (or (typep x 'fixnum) (characterp x) (typep x 'single-float))))

(defun guardian-register (g object &optional (representative object))
  (bt:with-lock-held (*guardian-lock*)
    (let ((entries (guardian-entries g)) (count (guardian-count g)))
      (when (= count (length entries))
	(let ((new (make-array (max 12 (* 2 count)) :initial-element 0)))
	  (replace new entries)
	  ;; nothing but the new one is to hold the objects
	  (fill entries 0)
	  (setq entries (setf (guardian-entries g) new))))
      (setf (svref entries count) object
	    (svref entries (+ count 1)) representative
	    (svref entries (+ count 2)) *collections*
	    (guardian-count g) (+ count 3))))
  qs:unspecific)

(defun live-guardians ()
  (setq *guardians* (delete-if-not #'tg:weak-pointer-value *guardians*))
  (mapcar #'tg:weak-pointer-value *guardians*))

(declaim (notinline guarded-weak-pointers))
(defun candidate-p (entries i collections)
  "Could the object of the entry at I have become inaccessible: is it a heap
object, registered before the last of so many COLLECTIONS?"
  (and (heap-object-p (svref entries i)) (< (svref entries (+ i 2)) collections)))

(defun guarded-weak-pointers (guardians collections)
  "A weak pointer to each candidate object the GUARDIANS hold."
  (let ((pointers '()))
    (dolist (g guardians pointers)
      (loop with entries = (guardian-entries g)
	    for i below (guardian-count g) by 3
	    do (when (candidate-p entries i collections)
		 (push (tg:make-weak-pointer (svref entries i)) pointers))))))

;;; SB-EXT:SEARCH-ROOTS stops the other threads and traces the heap from their
;;; stacks.  If one of them is itself in the middle of a collection, or of
;;; another trap's handler, the tracer doesn't know its stack and ends the
;;; process ("No stack pointer for ...").  Guile's after-gc-hook asks
;;; guardians in SBCL's finalizer thread, just after a collection, so that
;;; does happen.  This is SEARCH-ROOTS with a look first, once the threads
;;; have stopped.

#+sbcl
(defun stacks-known-p ()
  "With the world stopped: does the tracer know each other thread's stack
(get_stackptr, in SBCL's src/runtime/traceroot.c)?  Allocates nothing."
  #-sb-thread t
  #+sb-thread
  (let ((self (sb-sys:sap-int (sb-vm::current-thread-offset-sap sb-vm::thread-this-slot))))
    (do ((thread (sb-alien:extern-alien "all_threads" sb-sys:system-area-pointer)
		 (sb-sys:sap-ref-sap thread (ash sb-vm::thread-next-slot sb-vm:word-shift))))
	((zerop (sb-sys:sap-int thread)) t)
      (unless (or (= (sb-sys:sap-int thread) self)
		  ;; stopped in Lisp code: the one context is the stop's
		  (eql 1 (sb-sys:sap-ref-lispobj
			  thread (sb-kernel:symbol-tls-index 'sb-kernel:*free-interrupt-context-index*)))
		  ;; in a foreign call, which goes on
		  #.(if (find :nonstop-foreign-call sb-impl:+internal-features+)
			'(/= 0 (sb-sys:sap-ref-word
				thread (ash sb-vm::thread-control-stack-pointer-slot sb-vm:word-shift)))
			'nil))
	(return nil)))))

#+sbcl
(defun trace-roots (pointers ignore)
  "For each of the weak POINTERS, a list, the path to it from a root that
goes through no object of the list IGNORE, or 0: a vector.  NIL if this isn't
the moment to look."
  (let ((paths (make-array (length pointers)))
	(ignore (coerce ignore 'simple-vector))
	(result nil))
    (sb-sys:without-gcing
      (when #+sb-thread (eql 1 (sb-alien:alien-funcall
				(sb-alien:extern-alien "try_acquire_gc_lock" (function sb-alien:int))))
	    #-sb-thread t
	(sb-kernel::gc-stop-the-world)
	(when (stacks-known-p)
	  (setq result (sb-alien:alien-funcall
			(sb-alien:extern-alien "gc_pathfind"
					       (function sb-alien:int sb-alien:unsigned sb-alien:unsigned
							 sb-alien:unsigned sb-alien:int))
			(sb-kernel:get-lisp-obj-address pointers)
			(sb-kernel:get-lisp-obj-address paths)
			(sb-kernel:get-lisp-obj-address ignore)
			2)))		; as :CRITERION :STATIC
	#+sb-thread
	(sb-alien:alien-funcall (sb-alien:extern-alien "release_gc_lock" (function sb-alien:void)))
	(sb-kernel::gc-start-the-world)))
    (and result paths)))

#+sbcl
(defun trace-roots-soon (pointers ignore)
  "TRACE-ROOTS, tried again for a twentieth of a second: another thread's
collection is soon over.  By the clock, and without SLEEP: a collection
interrupts a sleep, which then begins again with the time that was left, so
while other threads collect all the time, one of a millisecond can take a
hundred."
  (loop with end = (+ (get-internal-real-time) (floor internal-time-units-per-second 20))
	thereis (trace-roots pointers ignore)
	while (< (get-internal-real-time) end)
	do (bt:thread-yield)))

(defun find-inaccessible-objects ()
  "Move the entries of objects that only guardians reach to their
guardians' ready lists.  False if they couldn't be looked for now."
  #-sbcl t
  #+sbcl
  (let* ((guardians (live-guardians))
	 ;; the count now: another thread's collection may add to it below,
	 ;; and objects that weren't looked for would pass for unreachable
	 (collections *collections*)
	 (pointers (guarded-weak-pointers guardians collections)))
    (when (null pointers)
      (return-from find-inaccessible-objects t))
    ;; the stack below us may still hold an object we just went past
    (sb-sys:scrub-control-stack)
    (let* ((ignore (append guardians (mapcar #'guardian-entries guardians)))
	   (paths (trace-roots-soon pointers ignore))
	   (reachable (make-hash-table :test 'eq)))
      (when paths
	(loop for pointer in pointers
	      for path across paths
	      unless (eql path 0)
		do (setf (gethash (tg:weak-pointer-value pointer) reachable) t))
	(dolist (g guardians)
	  (let ((entries (guardian-entries g)) (kept 0) (dead '()))
	    (loop for i below (guardian-count g) by 3
		  do (cond ((or (not (candidate-p entries i collections))
				(gethash (svref entries i) reachable))
			    (replace entries entries :start1 kept :start2 i :end2 (+ i 3))
			    (incf kept 3))
			   (t (push (svref entries (+ i 1)) dead))))
	    (fill entries 0 :start kept)
	    (setf (guardian-count g) kept
		  (guardian-ready g) (append (guardian-ready g) (nreverse dead)))))
	t))))

(defun guardian-next (g)
  "The representative of an object G guards that has become inaccessible,
or false."
  (bt:with-lock-held (*guardian-lock*)
    (when (search-due-p)
      (let ((collections *collections*) (asked (shiftf *asked-collection* nil))
	    (start (get-internal-real-time)))
	(if (find-inaccessible-objects)
	    (setq *guardians-checked-at* collections)
	    ;; the next call looks again
	    (when asked (setq *asked-collection* t)))
	(setq *last-search-time* (get-internal-real-time)
	      *last-search-took* (- *last-search-time* start))))
    (if (guardian-ready g) (pop (guardian-ready g)) qs:false)))

(defun guardian-unregister (g)
  "Stop G guarding its objects: a list of them (not yet inaccessible)."
  (bt:with-lock-held (*guardian-lock*)
    (let ((objects '()))
      (loop for i below (guardian-count g) by 3
	    do (push (svref (guardian-entries g) i) objects))
      (fill (guardian-entries g) 0)
      (setf (guardian-count g) 0)
      objects)))
