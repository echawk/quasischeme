; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-RACKET -*-

;;;; Racket's hash tables, natively.
;;;;
;;;; Mutable ones (make-hash, make-hasheq, ...) are SBCL hash tables in an
;;;; RHASH, which says which equality it uses; equal?-based ones use a
;;;; table test of our own (RACKET-EQUAL, RACKET-EQUAL-HASH).
;;;; Immutable ones (hash, hasheq, hash-set, ...) are persistent: an
;;;; IHASH is a hash array mapped trie, five bits of the hash a level,
;;;; with collision nodes where two keys' hashes are the same; hash-set
;;;; copies one path.  Rumble uses Patricia tries and then "stencil
;;;; vectors"; this is the textbook layout, which can change without
;;;; anyone seeing it.
;;;;
;;;; Iteration positions (hash-iterate-first and the rest) are indexes
;;;; into a snapshot of the entries, made when iteration starts and
;;;; dropped when a mutable table changes.
;;;; Chaperones and impersonators are CHASH structs (chaperone.lisp makes
;;;; them).  Not yet: ephemeron tables and equal-always?.

(in-package "QUASISCHEME-RACKET")

;;; ------------------------------------------------------------------
;;; Hashing

(defvar *identity-hashes* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Object -> its eq hash, for one that isn't a structure: SBCL may move
objects, so an address won't do.")
(defvar *identity-counter* 0)

(deftype hash-code () '(and unsigned-byte fixnum))

(declaim (ftype (function (t) (values hash-code &optional)) eq-hash eqv-hash))

(defun eq-hash (x)
  (typecase x
    ;; itself: near keys then share a trie's nodes, and memory
    (fixnum (logand x most-positive-fixnum))
    (symbol (logand (sxhash (the symbol x)) most-positive-fixnum))
    (character (char-code x))
    ;; SBCL keeps a structure's in the structure: a fortieth of the time
    #+sbcl (structure-object (logand (sb-impl::instance-sxhash x) most-positive-fixnum))
    (t (or (gethash x *identity-hashes*)
	  ;; looked up again under the table's lock: threads (of places,
	  ;; futures) asking at once get one hash
	  (sb-ext:with-locked-hash-table (*identity-hashes*)
	    (or (gethash x *identity-hashes*)
		(setf (gethash x *identity-hashes*)
		      (logand (* (incf *identity-counter*) 2654435761) most-positive-fixnum))))))))

(defun eqv-hash (x)
  (if (and (numberp x) (not (typep x 'fixnum))) (logand (sxhash (qs:nan-key x)) most-positive-fixnum) (eq-hash x)))

(declaim (inline mix))
(defun mix (h x)
  "A hash code of H and X, integers."
  (let ((h (logand h most-positive-fixnum)) (x (logand x most-positive-fixnum)))
    (logand (+ (* h 31) x) most-positive-fixnum)))

(defun racket-equal-hash (x &optional (depth 0))
  (if (typep x 'fixnum) (eq-hash x) (equal-hash* x depth)))

(defun racket-equal (a b)
  (equal* a b))

(defun racket-eqv (a b)
  (or (qs:scheme-eqv-p a b)
      (and (typep a 'single-float) (typep b 'single-float) (sb-ext:float-nan-p a) (sb-ext:float-nan-p b))))

(defun racket-always (a b)
  "equal-always? (handlers.lisp)."
  (or (eq a b) (equal-always* a b)))

(defun racket-always-hash (x)
  (typecase x
    ((or fixnum symbol character) (eq-hash x))
    (t (full-equal-hash x t))))

(sb-ext:define-hash-table-test racket-equal racket-equal-hash)
(sb-ext:define-hash-table-test racket-always racket-always-hash)
(sb-ext:define-hash-table-test racket-eqv eqv-hash)

(declaim (inline kind-test kind-hash same-key-p))
(defun kind-test (kind)
  (ecase kind (:eq #'eq) (:eqv #'racket-eqv) (:equal #'racket-equal) (:always #'racket-always)))

(defun kind-hash (kind)
  (ecase kind (:eq #'eq-hash) (:eqv #'eqv-hash) (:equal #'racket-equal-hash) (:always #'racket-always-hash)))

(defun kind-hash-of (kind key)
  "KEY's hash in a table of KIND."
  (ecase kind
    (:eq (eq-hash key)) (:eqv (eqv-hash key)) (:equal (values (racket-equal-hash key)))
    (:always (values (racket-always-hash key)))))

(defun kind-suffix (kind)
  "What follows \"hash\" in the names of KIND's operations."
  (ecase kind (:eq "eq") (:eqv "eqv") (:equal "") (:always "alw")))

(defun same-key-p (test a b)
  "Whether keys A and B are the same by TEST, a KIND-TEST."
  (declare (type function test))
  (or (eq a b) (and (not (eq test #'eq)) (funcall test a b))))

;;; ------------------------------------------------------------------
;;; Mutable tables

(defstruct (rhash (:constructor %make-rhash (kind table weak)))
  kind table weak
  (snapshot nil)			; for iteration: #((key . value) ...)
  (owner nil))				; the thread holding its lock (WITH-RHASH-LOCK)

(defun make-rhash (kind &optional weak)
  ;; a weak table is SBCL's synchronized one (its GC culls it); another
  ;; is locked by WITH-RHASH-LOCK, which costs a tenth of SBCL's lock
  (%make-rhash kind
	       (make-hash-table :test (ecase kind (:eq 'eq) (:eqv 'racket-eqv) (:equal 'racket-equal) (:always 'racket-always))
				:weakness (and weak :key) :synchronized (and weak t))
	       weak))

;;; A mutable table is used from threads that run at once (lparallel's
;;; pools), so each operation on it holds its lock: its owner, set by
;;; compare-and-swap, recursive (an equal-based table's hash and equality
;;; procedures may use the table), with interrupts deferred, as SBCL's
;;; synchronized tables' system lock is, so that no interrupt runs in a
;;; half-changed table.

(defun rhash-acquire (h self)
  (loop for spins of-type fixnum from 0
	until (null (sb-ext:compare-and-swap (rhash-owner h) nil self))
	do (if (< spins 64) (sb-ext:spin-loop-hint) (sb-thread:thread-yield))))

(defmacro with-rhash-lock ((h) &body body)
  (let ((hv (gensym "H")) (self (gensym "SELF")))
    `(let ((,hv ,h))
       (if (or (rhash-weak ,hv) (eq (rhash-owner ,hv) sb-thread:*current-thread*))
	   (progn ,@body)
	   (let ((,self sb-thread:*current-thread*))
	     (sb-sys:without-interrupts
	       (rhash-acquire ,hv ,self)
	       (unwind-protect (progn ,@body)
		 (sb-thread:barrier (:write))
		 (setf (rhash-owner ,hv) nil))))))))

;; a literal in compiled code (a macro's: br-parser-tools' tables) is
;; dumped into a fasl, made first and filled after (it may hold itself)
(defmethod make-load-form ((x rhash) &optional environment)
  (declare (ignore environment))
  (values `(make-rhash ',(rhash-kind x) ',(rhash-weak x))
	  `(fill-rhash ,x ',(entries x))))

(defun fill-rhash (h entries)
  "H with ENTRIES, a sequence of (key . value)."
  (with-rhash-lock (h)
    (map nil (lambda (e) (setf (gethash (car e) (rhash-table h)) (cdr e))) entries))
  h)

(defmethod print-object ((x rhash) stream)
  (format stream "#<hash~A>" (kind-suffix (rhash-kind x))))

;;; ------------------------------------------------------------------
;;; Immutable tables: a hash array mapped trie

(declaim (inline make-leaf make-cnode make-bnode make-ihash))
(defstruct (leaf (:constructor make-leaf (hash key value))) (hash 0 :type hash-code) key value)
(defstruct (cnode (:constructor make-cnode (hash entries))) (hash 0 :type hash-code) entries) ; entries: ((key . value) ...)
(defstruct (bnode (:constructor make-bnode (bitmap children)))
  (bitmap 0 :type (unsigned-byte 32)) (children #() :type simple-vector))

(defstruct (ihash (:constructor make-ihash (kind root count)))
  kind root (count 0 :type hash-code)
  (snapshot nil))

(defmethod print-object ((x ihash) stream)
  (format stream "#hash~A(~{~A~^ ~})" (kind-suffix (ihash-kind x))
	  (map 'list (lambda (e) (format nil "(~S . ~S)" (car e) (cdr e))) (ihash-entries x))))

(deftype trie-shift () '(integer 0 65))	; 5 bits of a hash to a level

(declaim (inline chunk))
(defun chunk (hash shift)
  (declare (type hash-code hash) (type trie-shift shift))
  (logand 31 (ash hash (- shift))))

(defmacro copy-elements (to from start end &optional (offset 0))
  "FROM[START,END), of a trie's node, into TO, OFFSET further along."
  (let ((i (gensym "I")))
    `(loop for ,i of-type (integer 0 33) from ,start below ,end
	   do (setf (svref ,to (+ ,i ,offset)) (svref ,from ,i)))))

(defun node-hash (n) (if (leaf-p n) (leaf-hash n) (cnode-hash n)))

(defun vector-insert (v i x)
  (declare (type simple-vector v) (type (integer 0 32) i))
  (let* ((n (length v)) (new (make-array (1+ n))))
    (copy-elements new v 0 i)
    (setf (svref new i) x)
    (copy-elements new v i n 1)
    new))

(defun vector-remove (v i)
  (declare (type simple-vector v) (type (integer 0 32) i))
  (let* ((n (length v)) (new (make-array (1- n))))
    (copy-elements new v 0 i)
    (copy-elements new v (1+ i) n -1)
    new))

(defun vector-replace (v i x)
  (declare (type simple-vector v) (type (integer 0 32) i))
  (let* ((n (length v)) (new (make-array n)))
    (copy-elements new v 0 n)
    (setf (svref new i) x)
    new))

(defun merge-nodes (a b shift)
  "A trie node holding A and B, leaves or collision nodes whose hashes
differ, at SHIFT."
  (let ((ia (chunk (node-hash a) shift)) (ib (chunk (node-hash b) shift)))
    (cond ((= ia ib) (make-bnode (ash 1 ia) (vector (merge-nodes a b (+ shift 5)))))
	  ((< ia ib) (make-bnode (logior (ash 1 ia) (ash 1 ib)) (vector a b)))
	  (t (make-bnode (logior (ash 1 ia) (ash 1 ib)) (vector b a))))))

(defun trie-ref (node hash key test)
  "KEY's entry: its value and T, or NIL, NIL."
  (declare (type hash-code hash) (type function test))
  (loop
    (cond ((null node) (return (values nil nil)))
	  ((leaf-p node)
	   (return (if (and (= (leaf-hash node) hash) (same-key-p test (leaf-key node) key))
		       (values (leaf-value node) t)
		       (values nil nil))))
	  ((cnode-p node)
	   (return (let ((e (and (= (cnode-hash node) hash)
				 (assoc key (cnode-entries node) :test test))))
		     (if e (values (cdr e) t) (values nil nil)))))
	  ;; a trie's root (TRIE-REF-BNODE walks the levels below)
	  (t (return (trie-ref-bnode node hash key test 0))))))

(defun trie-ref-bnode (node hash key test shift)
  (declare (type bnode node) (type hash-code hash) (type trie-shift shift))
  (loop
    (let* ((bit (ash 1 (chunk hash shift)))
	   (bitmap (bnode-bitmap node)))
      (when (zerop (logand bitmap bit)) (return (values nil nil)))
      (let ((child (svref (bnode-children node) (logcount (logand bitmap (1- bit))))))
	(if (bnode-p child)
	    (setq node child shift (+ shift 5))
	    (return (trie-ref child hash key test)))))))

(defun trie-set (node hash key value test shift)
  "NODE with KEY set to VALUE; and whether that added an entry."
  (declare (type hash-code hash) (type function test) (type trie-shift shift))
  (cond ((null node) (values (make-leaf hash key value) t))
	((leaf-p node)
	 (cond ((and (= (leaf-hash node) hash) (same-key-p test (leaf-key node) key))
		(values (if (eq (leaf-value node) value) node (make-leaf hash key value)) nil))
	       ((= (leaf-hash node) hash)
		(values (make-cnode hash (list (cons key value) (cons (leaf-key node) (leaf-value node)))) t))
	       (t (values (merge-nodes node (make-leaf hash key value) shift) t))))
	((cnode-p node)
	 (if (= (cnode-hash node) hash)
	     (let ((e (assoc key (cnode-entries node) :test test)))
	       (values (make-cnode hash (acons key value (if e (remove e (cnode-entries node)) (cnode-entries node))))
		       (not e)))
	     (values (merge-nodes node (make-leaf hash key value) shift) t)))
	(t
	 (let* ((bit (ash 1 (chunk hash shift)))
		(bitmap (bnode-bitmap node))
		(i (logcount (logand bitmap (1- bit)))))
	   (if (zerop (logand bitmap bit))
	       (values (make-bnode (logior bitmap bit)
				   (vector-insert (bnode-children node) i (make-leaf hash key value)))
		       t)
	       (multiple-value-bind (child added)
		   (trie-set (svref (bnode-children node) i) hash key value test (+ shift 5))
		 (values (if (eq child (svref (bnode-children node) i))
			     node
			     (make-bnode bitmap (vector-replace (bnode-children node) i child)))
			 added)))))))

(defun trie-remove (node hash key test shift)
  "NODE without KEY (NIL if that leaves it empty); and whether KEY was there."
  (declare (type hash-code hash) (type function test) (type trie-shift shift))
  (cond ((null node) (values nil nil))
	((leaf-p node)
	 (if (and (= (leaf-hash node) hash) (same-key-p test (leaf-key node) key))
	     (values nil t)
	     (values node nil)))
	((cnode-p node)
	 (let ((e (and (= (cnode-hash node) hash) (assoc key (cnode-entries node) :test test))))
	   (cond ((null e) (values node nil))
		 (t (let ((rest (remove e (cnode-entries node))))
		      (values (if (cdr rest)
				  (make-cnode hash rest)
				  (make-leaf hash (car (first rest)) (cdr (first rest))))
			      t))))))
	(t
	 (let* ((bit (ash 1 (chunk hash shift)))
		(bitmap (bnode-bitmap node))
		(i (logcount (logand bitmap (1- bit)))))
	   (if (zerop (logand bitmap bit))
	       (values node nil)
	       (multiple-value-bind (child removed)
		   (trie-remove (svref (bnode-children node) i) hash key test (+ shift 5))
		 (cond ((not removed) (values node nil))
		       (child (values (make-bnode bitmap (vector-replace (bnode-children node) i child)) t))
		       ((= (length (bnode-children node)) 1) (values nil t))
		       (t (let ((rest (make-bnode (logxor bitmap bit) (vector-remove (bnode-children node) i))))
			    ;; one leaf left below the root: it can move up
			    (values (if (and (plusp shift) (= (length (bnode-children rest)) 1)
					     (not (bnode-p (svref (bnode-children rest) 0))))
					(svref (bnode-children rest) 0)
					rest)
				    t))))))))))

(defun trie-walk (node f)
  (cond ((null node))
	((leaf-p node) (funcall f (leaf-key node) (leaf-value node)))
	((cnode-p node) (loop for (k . v) in (cnode-entries node) do (funcall f k v)))
	(t (loop for child across (bnode-children node) do (trie-walk child f)))))

(defun ihash-ref (h key)
  (let ((hash (kind-hash-of (ihash-kind h) key)) (test (kind-test (ihash-kind h))))
    (let ((root (ihash-root h)))
      (if (bnode-p root) (trie-ref-bnode root hash key test 0) (trie-ref root hash key test)))))

(defun ihash-set (h key value)
  (multiple-value-bind (root added)
      (trie-set (ihash-root h) (kind-hash-of (ihash-kind h) key) key value (kind-test (ihash-kind h)) 0)
    (if (eq root (ihash-root h))
	h
	(make-ihash (ihash-kind h) root (if added (1+ (ihash-count h)) (ihash-count h))))))

(defun ihash-remove (h key)
  (multiple-value-bind (root removed)
      (trie-remove (ihash-root h) (kind-hash-of (ihash-kind h) key) key (kind-test (ihash-kind h)) 0)
    (if removed (make-ihash (ihash-kind h) root (1- (ihash-count h))) h)))

(defun trie-equal-p (a b test value-equal)
  "Whether tries A and B have the same entries in the same shape: T, or
NIL if they don't or the shape differs (TRIE-REMOVE may leave another).
Tries made from one another share nodes, which are only compared by EQ."
  (declare (type function test value-equal))
  (cond ((eq a b) t)
	((leaf-p a)
	 (and (leaf-p b) (= (leaf-hash a) (leaf-hash b))
	      (same-key-p test (leaf-key a) (leaf-key b))
	      (funcall value-equal (leaf-value a) (leaf-value b))))
	((bnode-p a)
	 (and (bnode-p b) (= (bnode-bitmap a) (bnode-bitmap b))
	      (every (lambda (x y) (trie-equal-p x y test value-equal)) (bnode-children a) (bnode-children b))))))

(defun trie-hash (node value-hash)
  "The sum of the hashes of NODE's entries, in whatever order they came:
each its key's, which the leaf has, mixed with its value's by VALUE-HASH."
  (declare (type function value-hash))
  (cond ((null node) 0)
	((leaf-p node) (mix (leaf-hash node) (funcall value-hash (leaf-value node))))
	((cnode-p node)
	 (let ((h 0))
	   (declare (type hash-code h))
	   (loop for (nil . v) in (cnode-entries node)
		 do (setq h (logand (+ h (mix (cnode-hash node) (funcall value-hash v))) most-positive-fixnum)))
	   h))
	(t (let ((h 0))
	     (declare (type hash-code h))
	     (loop for child across (bnode-children node)
		   do (setq h (logand (+ h (the hash-code (trie-hash child value-hash))) most-positive-fixnum)))
	     h))))

(defun hash-table-hash (h value-hash &optional key-hash)
  "Hash table H's equal hash, which the order of its entries doesn't
change; a value's is by VALUE-HASH, and a key's, if H is an equal? or
equal-always? table, by KEY-HASH."
  (declare (type function value-hash))
  (mix 13 (if (and (ihash-p h) (null key-hash))
	      (trie-hash (ihash-root h) value-hash)
	      (let ((sum 0) (kind (hash-kind h)))
		(declare (type hash-code sum))
		(loop for (k . v) across (entries h)
		      for hash = (if (and key-hash (member kind '(:equal :always))) (funcall key-hash k) (kind-hash-of kind k))
		      do (setq sum (logand (+ sum (mix hash (funcall value-hash v))) most-positive-fixnum)))
		sum))))

(defun ihash-entries (h)
  (or (ihash-snapshot h)
      (setf (ihash-snapshot h)
	    (let ((entries '()))
	      (trie-walk (ihash-root h) (lambda (k v) (push (cons k v) entries)))
	      (coerce (nreverse entries) 'simple-vector)))))

;;; ------------------------------------------------------------------
;;; Generic operations

;;; A chaperone or impersonator of a hash table (chaperone-hash,
;;; impersonate-hash): the table it wraps, and the procedures of the
;;; arguments' contract: each takes the outermost table first.
(defstruct (chash (:constructor make-chash (of kind ref-proc set-proc remove-proc key-proc clear-proc
					       &optional equality)))
  of kind				; :chaperone or :impersonator
  ref-proc				; (hash key) -> key, (hash key value) -> value
  set-proc				; (hash key value) -> key, value
  remove-proc				; (hash key) -> key
  key-proc				; (hash key) -> key
  clear-proc				; (hash), or #f
  equality)				; unsafe-impersonate-hash's kind for equal?, or NIL

(declaim (inline hash-table-p*))
(defun hash-table-p* (x) (or (rhash-p x) (ihash-p x) (chash-p x)))

(defun hash-immutable-p (h)
  (cond ((ihash-p h) t) ((chash-p h) (hash-immutable-p (chash-of h)))))
(defun hash-mutable-p (h)
  (if (chash-p h) (hash-mutable-p (chash-of h)) (rhash-p h)))
(defun hash-weak-p (h)
  (if (chash-p h) (hash-weak-p (chash-of h)) (and (rhash-p h) (rhash-weak h) t)))

(defun check-hash (who x &rest others)
  "Raise WHO's error unless X, its first argument, is a hash table; OTHERS
are the rest."
  (declare (dynamic-extent others))
  (unless (hash-table-p* x) (first-argument-error who "hash?" x others)))

(defun hash-equality (h)
  "What another table must share with H to be equal? to it: its kind, or
the one the program gave it (unsafe-impersonate-hash)."
  (if (chash-p h) (or (chash-equality h) (hash-equality (chash-of h))) (hash-kind h)))
(defun hash-kind (h)
  (cond ((rhash-p h) (rhash-kind h)) ((ihash-p h) (ihash-kind h)) (t (hash-kind (chash-of h)))))

(defun entries (h)
  (cond ((ihash-p h) (ihash-entries h))
	((chash-p h) (chash-entries h h))
	(t (with-rhash-lock (h)
	     (or (rhash-snapshot h)
		 (setf (rhash-snapshot h)
		       (let ((l '()))
			 (maphash (lambda (k v) (push (cons k v) l)) (rhash-table h))
			 (coerce (nreverse l) 'simple-vector))))))))

(defun lookup* (h key)
  (cond ((rhash-p h) (with-rhash-lock (h) (gethash key (rhash-table h))))
	((ihash-p h) (ihash-ref h key))
	(t (chash-lookup h key h))))

;;; The operations through chaperones and impersonators.  ORIG is the
;;; outermost table, which the procedures are given.

(defun chash-lookup (h key orig)
  "Its value for KEY (and whether it has one), through H's layers."
  (if (chash-p h)
      (multiple-value-bind (k2 result-proc) (funcall (chash-ref-proc h) orig key)
	(checked-chaperone "hash-ref" (chash-kind h) "key" key k2)
	(multiple-value-bind (v found) (chash-lookup (chash-of h) k2 orig)
	  (if found
	      (values (checked-chaperone "hash-ref" (chash-kind h) "value" v
					 (funcall result-proc orig k2 v))
		      t)
	      (values nil nil))))
      (lookup* h key)))

(defun chash-entries (h orig)
  (let ((under (if (chash-p (chash-of h)) (chash-entries (chash-of h) orig) (entries (chash-of h)))))
    (map 'simple-vector
	 (lambda (e)
	   (let ((k (checked-chaperone "hash-iterate-key" (chash-kind h) "key" (car e)
				       (funcall (chash-key-proc h) orig (car e)))))
	     (multiple-value-bind (k2 result-proc) (funcall (chash-ref-proc h) orig k)
	       (cons k (checked-chaperone "hash-iterate-value" (chash-kind h) "value" (cdr e)
					  (funcall result-proc orig k2 (cdr e)))))))
	 under)))

(defun hash-set!* (h key value orig)
  (cond ((rhash-p h) (with-rhash-lock (h) (setf (gethash key (rhash-table h)) value (rhash-snapshot h) nil)))
	(t (multiple-value-bind (k2 v2) (funcall (chash-set-proc h) orig key value)
	     (checked-chaperone "hash-set!" (chash-kind h) "key" key k2)
	     (checked-chaperone "hash-set!" (chash-kind h) "value" value v2)
	     (hash-set!* (chash-of h) k2 v2 orig))))
  *void*)

(defun hash-remove!* (h key orig)
  (cond ((rhash-p h) (with-rhash-lock (h) (remhash key (rhash-table h)) (setf (rhash-snapshot h) nil)))
	(t (let ((k2 (funcall (chash-remove-proc h) orig key)))
	     (checked-chaperone "hash-remove!" (chash-kind h) "key" key k2)
	     (hash-remove!* (chash-of h) k2 orig))))
  *void*)

(defun hash-clear!* (h orig)
  (cond ((rhash-p h) (with-rhash-lock (h) (clrhash (rhash-table h)) (setf (rhash-snapshot h) nil)))
	((truthy (chash-clear-proc h))
	 (funcall (chash-clear-proc h) orig)
	 (hash-clear!* (chash-of h) orig))
	(t (loop for (k) across (copy-seq (entries (chash-of h)))
		 do (hash-remove!* (chash-of h) k orig))))
  *void*)

(defun rewrap-chash (h new-of)
  "NEW-OF, H's table changed, with H's procedures and impersonator
properties."
  (let ((new (make-chash new-of (chash-kind h) (chash-ref-proc h) (chash-set-proc h) (chash-remove-proc h)
			 (chash-key-proc h) (chash-clear-proc h) (chash-equality h)))
	(old (gethash h *impersonators*)))
    (when old
      (setf (gethash new *impersonators*)
	    (make-impersonation (impersonation-kind old) new-of (impersonation-props old))))
    new))

(defun hash-set* (h key value orig)
  (if (ihash-p h)
      (ihash-set h key value)
      (multiple-value-bind (k2 v2) (funcall (chash-set-proc h) orig key value)
	(checked-chaperone "hash-set" (chash-kind h) "key" key k2)
	(checked-chaperone "hash-set" (chash-kind h) "value" value v2)
	(rewrap-chash h (hash-set* (chash-of h) k2 v2 orig)))))

(defun hash-remove* (h key orig)
  (if (ihash-p h)
      (ihash-remove h key)
      (let ((k2 (funcall (chash-remove-proc h) orig key)))
	(checked-chaperone "hash-remove" (chash-kind h) "key" key k2)
	(rewrap-chash h (hash-remove* (chash-of h) k2 orig)))))

(defun hash-clear* (h orig)
  (cond ((ihash-p h) (empty-ihash (ihash-kind h)))
	((truthy (chash-clear-proc h))
	 (funcall (chash-clear-proc h) orig)
	 (rewrap-chash h (hash-clear* (chash-of h) orig)))
	(t (let ((result h))
	     (loop for (k) across (copy-seq (entries (chash-of h)))
		   do (setq result (hash-remove* result k orig)))
	     result))))

(defun hash-count* (h)
  (cond ((rhash-p h) (with-rhash-lock (h) (hash-table-count (rhash-table h))))
	((ihash-p h) (ihash-count h))
	(t (hash-count* (chash-of h)))))

(defun fail-value (who key fail fail-p)
  (cond ((not fail-p) (racket-error who "no value found for key~%  key: ~A"
				    (with-output-to-string (s) (funcall (qsx:host-ref "write") key s))))
	((functionp fail) (funcall fail))
	(t fail)))

(defun empty-ihash (kind) (make-ihash kind nil 0))

(defun ihash-from-pairs (kind pairs)
  (let ((h (empty-ihash kind)))
    (loop for (k v) on pairs by #'cddr do (setq h (ihash-set h k v)))
    h))

(defun ihash-from-assocs (kind assocs)
  (let ((h (empty-ihash kind)))
    (dolist (a assocs h) (setq h (ihash-set h (car a) (cdr a))))))

(defun rhash-from-assocs (kind assocs &optional weak)
  (let ((h (make-rhash kind weak)))
    (with-rhash-lock (h)
      (dolist (a assocs) (setf (gethash (car a) (rhash-table h)) (cdr a))))
    h))

;;; ------------------------------------------------------------------
;;; The primitives

(defnative "make-hash" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :equal assocs))
(defnative "make-hasheqv" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :eqv assocs))
(defnative "make-hasheq" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :eq assocs))
(defnative "make-weak-hash" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :equal assocs t))
(defnative "make-weak-hasheqv" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :eqv assocs t))
(defnative "make-weak-hasheq" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :eq assocs t))
(defnative "make-immutable-hash" (&optional (assocs '())) (:leaf t) (ihash-from-assocs :equal assocs))
(defnative "make-immutable-hasheqv" (&optional (assocs '())) (:leaf t) (ihash-from-assocs :eqv assocs))
(defnative "make-immutable-hasheq" (&optional (assocs '())) (:leaf t) (ihash-from-assocs :eq assocs))
(defnative "hash" (&rest keys-and-values) (:rumble "hash" :leaf t) (ihash-from-pairs :equal keys-and-values))
(defnative "hasheqv" (&rest keys-and-values) (:rumble "hasheqv" :leaf t) (ihash-from-pairs :eqv keys-and-values))
(defnative "hasheq" (&rest keys-and-values) (:rumble "hasheq" :leaf t) (ihash-from-pairs :eq keys-and-values))

(defnative "hash?" (x) (:leaf t) (bool (hash-table-p* x)))
(defnative "hash-eq?" (h) (:leaf t) (check-hash "hash-eq?" h) (bool (eq (hash-kind h) :eq)))
(defnative "hash-eqv?" (h) (:leaf t) (check-hash "hash-eqv?" h) (bool (eq (hash-kind h) :eqv)))
(defnative "hash-equal?" (h) (:leaf t) (check-hash "hash-equal?" h) (bool (eq (hash-kind h) :equal)))
(defnative "hash-weak?" (h) (:leaf t) (check-hash "hash-weak?" h) (bool (hash-weak-p h)))
(defnative "hash-strong?" (h) (:leaf t) (check-hash "hash-strong?" h) (bool (not (hash-weak-p h))))
(defnative "hash-count" (h) (:leaf t)
  (check-hash "hash-count" h)
  (hash-count* h))

(defnative "hash-ref" (h key &optional (fail nil fail-p)) (:rumble "hash-ref")
  (check-hash "hash-ref" h key)
  (multiple-value-bind (v found) (lookup* h key)
    (if found v (fail-value "hash-ref" key fail fail-p))))

(defnative "hash-ref-key" (h key &optional (fail nil fail-p)) ()
  (check-hash "hash-ref-key" h key)
  (let ((e (find key (entries h) :key #'car :test (kind-test (hash-kind h)))))
    (if e (car e) (fail-value "hash-ref-key" key fail fail-p))))

(defnative "hash-set!" (h key value) ()
  (unless (and (hash-table-p* h) (hash-mutable-p h))
    (first-argument-error "hash-set!" "(and/c hash? (not/c immutable?))" h (list key value)))
  (hash-set!* h key value h))

(defnative "hash-remove!" (h key) ()
  (unless (and (hash-table-p* h) (hash-mutable-p h))
    (first-argument-error "hash-remove!" "(and/c hash? (not/c immutable?))" h (list key)))
  (hash-remove!* h key h))

(defnative "hash-clear!" (h) ()
  (unless (and (hash-table-p* h) (hash-mutable-p h))
    (first-argument-error "hash-clear!" "(and/c hash? (not/c immutable?))" h '()))
  (hash-clear!* h h)
  *void*)

(defnative "hash-set" (h key value) (:rumble "hash-set")
  (unless (or (ihash-p h) (hash-immutable-p h))
    (first-argument-error "hash-set" "(and/c hash? immutable?)" h (list key value)))
  (hash-set* h key value h))

(defnative "hash-remove" (h key) ()
  (unless (or (ihash-p h) (hash-immutable-p h))
    (first-argument-error "hash-remove" "(and/c hash? immutable?)" h (list key)))
  (hash-remove* h key h))

(defnative "hash-copy" (h) (:leaf t)
  (check-hash "hash-copy" h)
  (rhash-from-assocs (hash-kind h) (coerce (entries h) 'list) (hash-weak-p h)))

(defnative "hash-for-each" (h proc &optional try-order?) ()
  (declare (ignore try-order?))
  (check-hash "hash-for-each" h proc)
  (loop for (k . v) across (entries h) do (funcall proc k v))
  *void*)

(defnative "hash-map" (h proc &optional try-order?) ()
  (declare (ignore try-order?))
  (check-hash "hash-map" h proc)
  (loop for (k . v) across (entries h) collect (funcall proc k v)))

;;; Iteration: positions index the snapshot
(defun iterate-check (h i who)
  (check-hash who h i)
  (let ((e (entries h)))
    (unless (and (integerp i) (< -1 i (length e)))
      (racket-error who "no element at index~%  index: ~A" i))
    (svref e i)))

(defnative "hash-iterate-first" (h) (:rumble "hash-iterate-first" :leaf t)
  (check-hash "hash-iterate-first" h)
  (if (plusp (length (entries h))) 0 qs:false))
(defnative "hash-iterate-next" (h i) (:leaf t)
  (check-hash "hash-iterate-next" h i)
  (if (< (1+ i) (length (entries h))) (1+ i) qs:false))
(defnative "hash-iterate-key" (h i &optional bad) (:leaf t)
  (declare (ignore bad))
  (car (iterate-check h i "hash-iterate-key")))
(defnative "hash-iterate-value" (h i &optional bad) (:leaf t)
  (declare (ignore bad))
  (cdr (iterate-check h i "hash-iterate-value")))
(defnative "hash-iterate-pair" (h i &optional bad) (:leaf t)
  (declare (ignore bad))
  (let ((e (iterate-check h i "hash-iterate-pair"))) (cons (car e) (cdr e))))
(defnative "hash-iterate-key+value" (h i &optional bad) (:leaf t)
  (declare (ignore bad))
  (let ((e (iterate-check h i "hash-iterate-key+value"))) (values (car e) (cdr e))))

(defnative "equal-hash-code" (x) (:leaf t) (racket-equal-hash x))
(defnative "eqv-hash-code" (x) (:leaf t) (eqv-hash x))
(defnative "eq-hash-code" (x) (:leaf t) (eq-hash x))

;;; equal-always? tables, a kind of their own; ephemeron tables are weak
;;; ones.
(defnative "make-hashalw" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :always assocs))
(defnative "make-weak-hashalw" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :always assocs t))
(defnative "make-immutable-hashalw" (&optional (assocs '())) (:leaf t) (ihash-from-assocs :always assocs))
(defnative "hashalw" (&rest kvs) (:rumble "hashalw" :leaf t) (ihash-from-pairs :always kvs))
(defnative "hash-equal-always?" (h) (:leaf t)
  (check-hash "hash-equal-always?" h)
  (bool (eq (hash-kind h) :always)))
(defnative "make-ephemeron-hash" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :equal assocs t))
(defnative "make-ephemeron-hasheq" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :eq assocs t))
(defnative "make-ephemeron-hasheqv" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :eqv assocs t))
(defnative "make-ephemeron-hashalw" (&optional (assocs '())) (:leaf t) (rhash-from-assocs :always assocs t))
(defnative "hash-ephemeron?" (h) (:leaf t) (bool (hash-weak-p h)))
(defnative "hash-keys-subset?" (a b) (:leaf t)
  (bool (loop for (k) across (entries a) always (nth-value 1 (lookup* b k)))))

;;; Unsafe immutable-hash iteration: the same positions
(defnative "unsafe-immutable-hash-iterate-first" (h) (:instance "#%unsafe" :leaf t)
  (if (plusp (length (entries h))) 0 qs:false))
(defnative "unsafe-immutable-hash-iterate-next" (h i) (:instance "#%unsafe" :leaf t)
  (if (< (1+ i) (length (entries h))) (1+ i) qs:false))
(defnative "unsafe-immutable-hash-iterate-key" (h i &optional bad-index-v) (:instance "#%unsafe" :leaf t)
  (declare (ignore bad-index-v))
  (car (svref (entries h) i)))
(defnative "unsafe-immutable-hash-iterate-value" (h i &optional bad-index-v) (:instance "#%unsafe" :leaf t)
  (declare (ignore bad-index-v))
  (cdr (svref (entries h) i)))
(defnative "unsafe-immutable-hash-iterate-key+value" (h i &optional bad-index-v) (:instance "#%unsafe" :leaf t)
  (declare (ignore bad-index-v))
  (let ((e (svref (entries h) i))) (values (car e) (cdr e))))
(defnative "unsafe-immutable-hash-iterate-pair" (h i &optional bad-index-v) (:instance "#%unsafe" :leaf t)
  (declare (ignore bad-index-v))
  (let ((e (svref (entries h) i))) (cons (car e) (cdr e))))

;;; The same for mutable and weak tables
(macrolet ((def (kind)
	     `(progn
		(defnative ,(format nil "unsafe-~A-hash-iterate-first" kind) (h) (:instance "#%unsafe" :leaf t)
		  (if (plusp (length (entries h))) 0 qs:false))
		(defnative ,(format nil "unsafe-~A-hash-iterate-next" kind) (h i) (:instance "#%unsafe" :leaf t)
		  (if (< (1+ i) (length (entries h))) (1+ i) qs:false))
		(defnative ,(format nil "unsafe-~A-hash-iterate-key" kind) (h i &optional bad) (:instance "#%unsafe" :leaf t)
		  (if (< -1 i (length (entries h))) (car (svref (entries h) i)) bad))
		(defnative ,(format nil "unsafe-~A-hash-iterate-value" kind) (h i &optional bad) (:instance "#%unsafe" :leaf t)
		  (if (< -1 i (length (entries h))) (cdr (svref (entries h) i)) bad))
		(defnative ,(format nil "unsafe-~A-hash-iterate-key+value" kind) (h i &optional bad) (:instance "#%unsafe" :leaf t)
		  (if (< -1 i (length (entries h)))
		      (let ((e (svref (entries h) i))) (values (car e) (cdr e)))
		      bad))
		(defnative ,(format nil "unsafe-~A-hash-iterate-pair" kind) (h i &optional bad) (:instance "#%unsafe" :leaf t)
		  (if (< -1 i (length (entries h)))
		      (let ((e (svref (entries h) i))) (cons (car e) (cdr e)))
		      bad)))))
  (def "mutable") (def "weak") (def "ephemeron"))

;;; ------------------------------------------------------------------
;;; current-inspector, a parameter (structs.lisp has what uses it; it
;;; is made here because make-parameter* comes with control.lisp)

(setq *current-inspector-parameter*
      (make-parameter* *current-inspector*
		       (lambda (v)
			 (if (inspector-p v)
			     v
			     (racket-error "current-inspector" "contract violation~%  expected: inspector?~%  given: ~A"
					   (written v))))
		       (rsym "current-inspector")))
(define-primitive "#%kernel" "current-inspector" *current-inspector-parameter*)
