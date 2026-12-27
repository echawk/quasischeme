; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-RACKET -*-

;;;; More of #%kernel, #%unsafe and #%flfxnum, the simple ones racket/base
;;;; uses as it loads: unsafe operations, flonum and fixnum vectors and
;;;; operations, characters, placeholders, byte encodings of numbers,
;;;; files, time, and procedures.  Atomic sections are no-ops: there is
;;;; one Racket thread (control.lisp).

(in-package "QUASISCHEME-RACKET")

(defmacro defnatives (instance &body definitions)
  "Several DEFNATIVEs in INSTANCE, all leaves: (name lambda-list body...)."
  `(progn ,@(loop for (name lambda-list . body) in definitions
		  collect `(defnative ,name ,lambda-list (:instance ,instance :leaf t) ,@body))))

;;; ------------------------------------------------------------------
;;; Lists, pairs, vectors, strings, bytes

(defvar *process-globals* (make-hash-table :test 'equal :synchronized t))

(defnatives "#%unsafe"
  ("unsafe-list-ref" (l i) (nth i l))
  ("unsafe-list-tail" (l i) (nthcdr i l))
  ("unsafe-mcar" (p) (mpair-car p))
  ("unsafe-mcdr" (p) (mpair-cdr p))
  ("unsafe-set-mcar!" (p v) (setf (mpair-car p) v) *void*)
  ("unsafe-set-mcdr!" (p v) (setf (mpair-cdr p) v) *void*)
  ("unsafe-set-immutable-car!" (p v) (setf (car p) v) *void*)
  ("unsafe-set-immutable-cdr!" (p v) (setf (cdr p) v) *void*)
  ("unsafe-char=?" (a &rest r) (bool (apply #'char= a r)))
  ("unsafe-char<?" (a &rest r) (bool (apply #'char< a r)))
  ("unsafe-char<=?" (a &rest r) (bool (apply #'char<= a r)))
  ("unsafe-char>?" (a &rest r) (bool (apply #'char> a r)))
  ("unsafe-char>=?" (a &rest r) (bool (apply #'char>= a r)))
  ("unsafe-char->integer" (c) (char-code c))
  ("unsafe-vector-copy" (v &optional (start 0) end) (subseq v start end))
  ("unsafe-vector*-copy" (v &optional (start 0) end) (subseq v start end))
  ("unsafe-vector-append" (&rest vs) (apply #'concatenate 'simple-vector vs))
  ("unsafe-vector*-append" (&rest vs) (apply #'concatenate 'simple-vector vs))
  ("unsafe-vector-set/copy" (v i x) (let ((c (copy-seq v))) (setf (svref c i) x) c))
  ("unsafe-vector*-set/copy" (v i x) (let ((c (copy-seq v))) (setf (svref c i) x) c))
  ("unsafe-vector*-cas!" (v i old new) (bool (eq (sb-ext:compare-and-swap (svref v i) old new) old)))
  ("unsafe-vector*->immutable-vector!" (v) (immutable! v))
  ("unsafe-string->immutable-string!" (s) (immutable! s))
  ("unsafe-bytes->immutable-bytes!" (b) (immutable! b))
  ("unsafe-bytes-copy!" (dest dest-start src &optional (src-start 0) end)
   (replace dest src :start1 dest-start :start2 src-start :end2 end) *void*)
  ("unsafe-struct*-type" (s) (struct-of-type s))
  ("unsafe-make-srcloc" (source line column position span)
   (funcall (primitive "srcloc") source line column position span))
  ("unsafe-start-atomic" () *void*)
  ("unsafe-end-atomic" () *void*)
  ("unsafe-start-breakable-atomic" () *void*)
  ("unsafe-end-breakable-atomic" () *void*)
  ("unsafe-start-uninterruptible" () *void*)
  ("unsafe-end-uninterruptible" () *void*)
  ("unsafe-in-atomic?" () qs:false)
  ("unsafe-add-collect-callbacks" (&rest args) (declare (ignore args)) *void*)
  ("unsafe-remove-collect-callbacks" (&rest args) (declare (ignore args)) *void*)
  ("unsafe-add-global-finalizer" (&rest args) (declare (ignore args)) *void*)
  ("unsafe-register-process-global" (key value)
   ;; the previous value (or #f); a value of #f only looks KEY up
   (let* ((k (map 'string #'code-char key))
	  (old (gethash k *process-globals* qs:false)))
     (when (and (not (eq value qs:false)) (eq old qs:false))
       (setf (gethash k *process-globals*) value))
     old))
  ;; a poller: a prop:evt value whose event is never ready here (no fd polling)
  ("unsafe-poller" (proc) (declare (ignore proc)) (lambda (self) (declare (ignore self)) (make-revt :never)))
  ("unsafe-assert-unreachable" () (racket-error "unsafe-assert-unreachable" "reached"))
  ("unsafe-make-struct-type-property/guard-calls-no-arguments" (name &optional (guard qs:false) (supers '()) &rest more)
   (declare (ignore more))
   (funcall (native-function (gethash "make-struct-type-property" *natives*)) name guard supers)))

(defnatives "#%kernel"
  ("quotient/remainder" (n m)
   (values (funcall (qsx:host-ref "quotient") n m) (funcall (qsx:host-ref "remainder") n m)))
  ("list-pair?" (x) (bool (and (consp x) (handler-case (list-length x) (error () nil)))))
  ("bytes->list" (b) (coerce b 'list))
  ("list->bytes" (l) (make-array (length l) :element-type '(unsigned-byte 8) :initial-contents l))
  ("bytes>?" (a b) (bool (let ((m (mismatch a b)))
			   (and m (< m (length a)) (or (= m (length b)) (> (aref a m) (aref b m)))))))
  ("keyword->immutable-string" (k) (immutable! (qs::copy-string (rkeyword-name k))))
  ("interned-char?" (c) (bool (characterp c)))
  ("hash-clear" (h) (if (ihash-p h) (empty-ihash (ihash-kind h)) (progn (with-rhash-lock (h) (clrhash (rhash-table h)) (setf (rhash-snapshot h) nil)) h)))
  ("immutable-hash?" (x) (bool (ihash-p x)))
  ("mutable-hash?" (x) (bool (rhash-p x)))
  ("immutable-string?" (x) (bool (and (stringp x) (immutable-p x))))
  ("mutable-string?" (x) (bool (and (stringp x) (not (immutable-p x)))))
  ("immutable-bytes?" (x) (bool (and (typep x '(simple-array (unsigned-byte 8) (*))) (immutable-p x))))
  ("mutable-bytes?" (x) (bool (and (typep x '(simple-array (unsigned-byte 8) (*))) (not (immutable-p x)))))
  ("immutable-vector?" (x) (bool (and (simple-vector-p x) (immutable-p x))))
  ("mutable-vector?" (x) (bool (and (simple-vector-p x) (not (immutable-p x)))))
  ("immutable-box?" (x) (bool (and (rbox-p x) (immutable-p x))))
  ("mutable-box?" (x) (bool (and (rbox-p x) (not (immutable-p x)))))
  ("black-box" (x) x)
  ("assert-unreachable" () (racket-error "assert-unreachable" "reached"))
  ("path<?" (a &rest more)
   (bool (loop for x = a then y for y in more always (string< (rpath-string x) (rpath-string y)))))
  ("path-element->string" (p) (rpath-string p)))

;;; ------------------------------------------------------------------
;;; Characters

(defnatives "#%kernel"
  ("char-blank?" (c) (bool (or (char= c #\Space) (char= c #\Tab) (eq (sb-unicode:general-category c) :zs))))
  ("char-graphic?" (c) (bool (member (sb-unicode:general-category c)
				     '(:lu :ll :lt :lm :lo :mn :mc :me :nd :nl :no :pc :pd :ps :pe :pi :pf :po :sm :sc :sk :so))))
  ("char-lower-case?" (c) (bool (sb-unicode:lowercase-p c)))
  ("char-upper-case?" (c) (bool (sb-unicode:uppercase-p c)))
  ("char-title-case?" (c) (bool (eq (sb-unicode:general-category c) :lt)))
  ("char-punctuation?" (c) (bool (member (sb-unicode:general-category c) '(:pc :pd :ps :pe :pi :pf :po))))
  ("char-symbolic?" (c) (bool (member (sb-unicode:general-category c) '(:sm :sc :sk :so))))
  ("char-iso-control?" (c) (bool (or (<= 0 (char-code c) 31) (<= 127 (char-code c) 159))))
  ("char-foldcase" (c) (char-downcase c))
  ("char-titlecase" (c) (char-upcase c))
  ("char-ci<?" (a b) (bool (char-lessp a b)))
  ("char-ci<=?" (a b) (bool (char-not-greaterp a b)))
  ("char-ci>?" (a b) (bool (char-greaterp a b)))
  ("char-ci>=?" (a b) (bool (char-not-lessp a b))))

;;; ------------------------------------------------------------------
;;; Numbers, flonums, fixnums

(defun fl (x) (coerce x 'double-float))

(defnatives "#%flfxnum"
  ("->fl" (n) (fl n))
  ("fl->exact-integer" (x) (values (truncate x)))
  ("fl->fx" (x) (values (truncate x)))
  ("flsin" (x) (sin x)) ("flcos" (x) (cos x)) ("fltan" (x) (tan x))
  ("flasin" (x) (fl (asin x))) ("flacos" (x) (fl (acos x)))
  ("flatan" (x &optional y) (if y (atan x y) (atan x)))
  ("flexp" (x) (exp x)) ("fllog" (x) (if (plusp x) (log x) (fl (realpart (log (complex x 0d0))))))
  ("flexpt" (a b) (fl (expt a b)))
  ("flreal-part" (z) (fl (realpart z))) ("flimag-part" (z) (fl (imagpart z)))
  ("make-flrectangular" (a b) (complex a b))
  ("flsingle" (x) (fl (coerce x 'single-float)))
  ("fxpopcount" (n) (logcount n)) ("fxpopcount32" (n) (logcount n)) ("fxpopcount16" (n) (logcount n))
  ("fxrshift/logical" (n k) (ash (ldb (byte 61 0) n) (- k)))
  ("fx+/wraparound" (a b) (wrap-fixnum (+ a b)))
  ("fx-/wraparound" (a &optional b) (wrap-fixnum (if b (- a b) (- a))))
  ("fx*/wraparound" (a b) (wrap-fixnum (* a b)))
  ("fxlshift/wraparound" (a k) (wrap-fixnum (ash a k)))
  ("flvector" (&rest xs) (make-array (length xs) :element-type 'double-float :initial-contents (mapcar #'fl xs)))
  ("make-flvector" (n &optional (x 0d0)) (make-array n :element-type 'double-float :initial-element (fl x)))
  ("fxvector" (&rest xs) (make-fxvector* (coerce xs 'simple-vector)))
  ("make-fxvector" (n &optional (x 0)) (make-fxvector* (make-array n :initial-element x)))
  ("fxvector?" (x) (bool (fxvector-p x)))
  ("fxvector-length" (v) (length (fxvector-items v)))
  ("fxvector-ref" (v i) (svref (fxvector-items v) i))
  ("fxvector-set!" (v i x) (setf (svref (fxvector-items v) i) x) *void*))

(defstruct (fxvector (:constructor make-fxvector* (items))) (items #() :type simple-vector))

(defun wrap-fixnum (n)
  "N wrapped to Racket CS's fixnum range (61 bits)."
  (let ((m (ldb (byte 61 0) n))) (if (logbitp 60 m) (- m (ash 1 61)) m)))

;;; procedures of no arguments, as Racket's are
(defnative "most-positive-fixnum" () (:instance "#%flfxnum" :leaf t) (1- (ash 1 60)))
(defnative "most-negative-fixnum" () (:instance "#%flfxnum" :leaf t) (- (ash 1 60)))

(defnatives "#%unsafe"
  ("unsafe-fl->fx" (x) (values (truncate x)))
  ("unsafe-fxabs" (n) (abs n))
  ("unsafe-fxmin" (a &rest r) (reduce #'min r :initial-value a))
  ("unsafe-fxmax" (a &rest r) (reduce #'max r :initial-value a))
  ("unsafe-fx+/wraparound" (a b) (wrap-fixnum (+ a b)))
  ("unsafe-fx-/wraparound" (a &optional b) (wrap-fixnum (if b (- a b) (- a))))
  ("unsafe-fx*/wraparound" (a b) (wrap-fixnum (* a b)))
  ("unsafe-fxlshift/wraparound" (a k) (wrap-fixnum (ash a k)))
  ("unsafe-fxrshift/logical" (n k) (ash (ldb (byte 61 0) n) (- k)))
  ("unsafe-flbit-field" (x start end)
   (let* ((d (fl x))
	  (bits (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits d)) 32)
			(sb-kernel:double-float-low-bits d))))
     (ldb (byte (- end start) start) bits)))
  ("unsafe-fxpopcount" (n) (logcount n)) ("unsafe-fxpopcount32" (n) (logcount n))
  ("unsafe-fxpopcount16" (n) (logcount n))
  ("unsafe-fxvector-length" (v) (length (fxvector-items v)))
  ("unsafe-fxvector-ref" (v i) (svref (fxvector-items v) i))
  ("unsafe-fxvector-set!" (v i x) (setf (svref (fxvector-items v) i) x) *void*))

(defnatives "#%kernel"
  ("magnitude" (z) (abs z))
  ("angle" (z) (if (and (rationalp z) (>= z 0)) 0 (phase z)))
  ("inexact-real?" (x) (bool (floatp x)))
  ("integer-sqrt/remainder" (n) (let ((r (isqrt n))) (values r (- n (* r r)))))
  ("bitwise-bit-field" (n start end) (ldb (byte (- end start) start) n))
  ("bitwise-first-bit-set" (n) (if (zerop n) -1 (1- (integer-length (logand n (- n))))))
  ("integer->integer-bytes" (n size signed? &optional (big-endian? qs:false) dest (start 0))
   (let ((b (or dest (make-array size :element-type '(unsigned-byte 8))))
	 (u (ldb (byte (* 8 size) 0) n)))
     (declare (ignore signed?))
     (dotimes (i size b)
       (setf (aref b (+ start (if (truthy big-endian?) (- size 1 i) i))) (ldb (byte 8 (* 8 i)) u)))))
  ("integer-bytes->integer" (b signed? &optional (big-endian? qs:false) (start 0) end)
   (let* ((end (or end (length b))) (size (- end start)) (u 0))
     (dotimes (i size)
       (setf (ldb (byte 8 (* 8 i)) u) (aref b (+ start (if (truthy big-endian?) (- size 1 i) i)))))
     (if (and (truthy signed?) (logbitp (1- (* 8 size)) u)) (- u (ash 1 (* 8 size))) u)))
  ("real->floating-point-bytes" (x size &optional (big-endian? qs:false) dest (start 0))
   (let ((bits (if (= size 4)
		   (ldb (byte 32 0) (sb-kernel:single-float-bits (coerce x 'single-float)))
		   (let ((d (fl x)))
		     (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits d)) 32)
			     (sb-kernel:double-float-low-bits d)))))
	 (b (or dest (make-array size :element-type '(unsigned-byte 8)))))
     (dotimes (i size b)
       (setf (aref b (+ start (if (truthy big-endian?) (- size 1 i) i))) (ldb (byte 8 (* 8 i)) bits)))))
  ("floating-point-bytes->real" (b &optional (big-endian? qs:false) (start 0) end)
   (let* ((end (or end (length b))) (size (- end start)) (u 0))
     (dotimes (i size)
       (setf (ldb (byte 8 (* 8 i)) u) (aref b (+ start (if (truthy big-endian?) (- size 1 i) i)))))
     (if (= size 4)
	 (fl (sb-kernel:make-single-float (if (logbitp 31 u) (- u (ash 1 32)) u)))
	 (sb-kernel:make-double-float (let ((h (ldb (byte 32 32) u))) (if (logbitp 31 h) (- h (ash 1 32)) h))
				      (ldb (byte 32 0) u))))))

;;; ------------------------------------------------------------------
;;; Placeholders and reader graphs

(defstruct (placeholder (:constructor make-placeholder* (value))) value)
(defstruct (hash-placeholder (:constructor make-hash-placeholder* (kind assocs))) kind assocs)

(defnatives "#%kernel"
  ("make-placeholder" (v) (make-placeholder* v))
  ("placeholder?" (x) (bool (placeholder-p x)))
  ("placeholder-set!" (p v) (setf (placeholder-value p) v) *void*)
  ("placeholder-get" (p) (placeholder-value p))
  ("make-hash-placeholder" (assocs) (make-hash-placeholder* :equal assocs))
  ("make-hasheq-placeholder" (assocs) (make-hash-placeholder* :eq assocs))
  ("make-hasheqv-placeholder" (assocs) (make-hash-placeholder* :eqv assocs))
  ("make-hashalw-placeholder" (assocs) (make-hash-placeholder* :always assocs))
  ("hash-placeholder?" (x) (bool (hash-placeholder-p x)))
  ("make-reader-graph" (v) (resolve-placeholders v (make-hash-table :test 'eq))))

(defun resolve-placeholders (v seen)
  "V with its placeholders replaced by their values, sharing and cycles kept."
  (labels ((walk (x)
	     (cond ((placeholder-p x) (walk (placeholder-value x)))
		   ((gethash x seen))
		   ((consp x)
		    (let ((c (cons nil nil)))
		      (setf (gethash x seen) c)
		      (setf (car c) (walk (car x)) (cdr c) (walk (cdr x)))
		      c))
		   ((simple-vector-p x)
		    (let ((c (make-array (length x))))
		      (setf (gethash x seen) c)
		      (dotimes (i (length x) c) (setf (svref c i) (walk (svref x i))))))
		   ((rbox-p x)
		    (let ((c (make-rbox)))
		      (setf (gethash x seen) c (rbox-value c) (walk (rbox-value x)))
		      c))
		   ((hash-placeholder-p x)
		    (if (null (hash-placeholder-assocs x))
			(ihash-from-assocs (hash-placeholder-kind x) '()) ; the shared empty one
			;; the table made first, so that a cycle back to it
			;; (#0=#hash(("a" . #0#))) finds it, then filled
			(let ((shell (make-ihash (hash-placeholder-kind x) nil 0)))
			  (setf (gethash x seen) shell)
			  (let ((h (ihash-from-assocs (hash-placeholder-kind x)
						      (mapcar (lambda (a) (cons (walk (car a)) (walk (cdr a))))
							      (hash-placeholder-assocs x)))))
			    (setf (ihash-root shell) (ihash-root h)
				  (ihash-count shell) (ihash-count h))
			    shell))))
		   (t x))))
    (walk v)))

;;; ------------------------------------------------------------------
;;; Files, time, the process

#+sbcl
(defun posix-try (who what thunk paths &optional exists)
  "Calls THUNK.  An errno it stops with is Racket's error: WHO, WHAT,
PATHS (a list of labels and paths) and the system's words; for a path
that exists already, with EXISTS's words, exn:fail:filesystem:exists."
  (handler-case (funcall thunk)
    (sb-posix:syscall-error (e)
      (let ((errno (sb-posix:syscall-errno e)))
	(if (and exists (= errno sb-posix:eexist))
	    (do-raise (make-exn "exn:fail:filesystem:exists"
				(format nil "~A: ~A~{~%  ~A: ~A~}" who exists paths)))
	    (do-raise (make-exn "exn:fail:filesystem:errno"
				(format nil "~A: ~A~{~%  ~A: ~A~}~%  system error: ~A; errno=~D"
					who what paths (sb-int:strerror errno) errno)
				(cons errno (rsym "posix")))))))))

#+sbcl
(defun directory-names (dir)
  "The names of what DIR (a string) holds, as strings."
  (let ((d (posix-try "directory-list" "could not open directory" (lambda () (sb-posix:opendir dir)) (list "path" dir))))
    (unwind-protect
	 (loop for entry = (sb-posix:readdir d)
	       until (sb-alien:null-alien entry)
	       for name = (sb-posix:dirent-name entry)
	       unless (member name '("." "..") :test #'string=)
		 collect name)
      (sb-posix:closedir d))))

#+sbcl
(defun copy-file-to (from to exists-ok? permissions replace-permissions?)
  "Racket's copy-file, by the steps of its rktio_copy_file."
  (let ((who "copy-file")
	(paths (list "source path" from "destination path" to))
	(in nil) (out nil))
    (flet ((try (what thunk &optional exists) (posix-try who what thunk paths exists)))
      (unwind-protect
	   (progn
	     (setq in (try "cannot open source file" (lambda () (sb-posix:open from sb-posix:o-rdonly))))
	     (let* ((mode (sb-posix:stat-mode (sb-posix:fstat in)))
		    (bits (if (truthy permissions) permissions (logand mode #o7777)))
		    (buffer (make-octets 65536)))
	       (when (sb-posix:s-isdir mode)
		 (racket-error who "error reading source-file metadata~{~%  ~A: ~A~}~%  system error: is a directory" paths))
	       (setq out (try "cannot open destination file"
			      (lambda ()
				(sb-posix:open to (logior sb-posix:o-wronly sb-posix:o-creat
							  (if (truthy exists-ok?) sb-posix:o-trunc sb-posix:o-excl))
					       bits))
			      "destination exists"))
	       (sb-sys:with-pinned-objects (buffer)
		 (loop with sap = (sb-sys:vector-sap buffer)
		       for n = (try "error reading source file" (lambda () (sb-posix:read in sap 65536)))
		       until (zerop n)
		       do (loop with done = 0
				while (< done n)
				do (incf done (try "error writing destination file"
						   (lambda () (sb-posix:write out (sb-sys:sap+ sap done) (- n done))))))))
	       (when (truthy replace-permissions?)
		 (try "error writing destination-file metadata" (lambda () (sb-posix:fchmod out bits))))))
	(when in (sb-posix:close in))
	(when out (sb-posix:close out))))
    *void*))

(defnatives "#%kernel"
  ("delete-file" (p)
   (let ((name (native-path "delete-file" p)))
     #+sbcl (posix-try "delete-file" "cannot delete file" (lambda () (sb-posix:unlink name)) (list "path" name))
     #-sbcl (delete-file name)
     *void*))
  ("delete-directory" (p)
   (let ((name (native-path "delete-directory" p)))
     (posix-try "delete-directory" "cannot delete directory" (lambda () (sb-posix:rmdir name)) (list "path" name))
     *void*))
  ("make-directory" (p &optional (perms #o777))
   (let ((name (native-path "make-directory" p)))
     (posix-try "make-directory" "cannot make directory" (lambda () (sb-posix:mkdir name (if (truthy perms) perms #o777)))
		(list "path" name) (format nil "cannot make directory;~% the path already exists"))
     *void*))
  ("copy-file" (from to &optional (exists-ok? qs:false) (permissions qs:false) (replace-permissions? qs:true))
   (unless (or (not (truthy permissions)) (typep permissions '(integer 0 65535)))
     (contract-error "copy-file" "(or/c #f (integer-in 0 65535))" permissions))
   (copy-file-to (native-path "copy-file" from) (native-path "copy-file" to)
		 exists-ok? permissions replace-permissions?))
  ("rename-file-or-directory" (from to &optional (exists-ok? qs:false))
   (let* ((who "rename-file-or-directory")
	  (from (native-path who from)) (to (native-path who to))
	  (paths (list "source path" from "dest path" to)))
     (when (and (not (truthy exists-ok?)) (file-kind to))
       (do-raise (make-exn "exn:fail:filesystem:exists"
			   (format nil "~A: cannot rename file or directory;~% the destination path already exists~{~%  ~A: ~A~}"
				   who paths))))
     (posix-try who "cannot rename file or directory" (lambda () (sb-posix:rename from to)) paths)
     *void*))
  ("file-or-directory-type" (p &optional must-exist?)
   (let* ((name (native-path "file-or-directory-type" p))
	  (st (if (truthy (or must-exist? qs:false))
		  (stat-of "file-or-directory-type" "access failed" name t)
		  (ignore-errors (sb-posix:lstat name)))))
     (cond ((null st) qs:false)
	   ((sb-posix:s-islnk (sb-posix:stat-mode st)) (rsym "link"))
	   ((sb-posix:s-isdir (sb-posix:stat-mode st)) (rsym "directory"))
	   (t (rsym "file")))))
  ("current-seconds" () (- (get-universal-time) #.(encode-universal-time 0 0 0 1 1 1970 0)))
  ;; since the epoch, as Racket's (not since this process started)
  ("current-milliseconds" () (multiple-value-bind (s us) (sb-ext:get-time-of-day) (+ (* s 1000) (floor us 1000))))
  ("current-process-milliseconds" (&optional thread) (declare (ignore thread))
   (floor (get-internal-run-time) (/ internal-time-units-per-second 1000)))
  ("collect-garbage" (&optional mode) (declare (ignore mode)) (sb-ext:gc :full t) *void*))

;;; ------------------------------------------------------------------
;;; Procedures

(defnatives "#%kernel"
  ("primitive?" (x) (declare (ignore x)) qs:false)
  ("primitive-closure?" (x) (declare (ignore x)) qs:false)
  ("procedure-realm" (f) (declare (ignore f)) (rsym "racket"))
  ("procedure->method" (f) f)
  ("procedure-closure-contents-eq?" (a b) (bool (eq a b)))
  ("parameter-procedure=?" (a b) (bool (eq a b))))

(defnative "make-derived-parameter" (p guard wrap &optional name realm) (:leaf t)
  (declare (ignore name realm))
  ;; a procedure over P's value: set through GUARD, read through WRAP
  (let ((data (gethash p *parameters*)))
    (let ((derived (lambda (&optional (v nil v-p))
		     (if v-p (funcall p (funcall guard v)) (funcall wrap (funcall p))))))
      (setf (gethash derived *parameters*) data)
      derived)))

(defnative "time-apply" (proc args) ()
  ;; the results as a list, then CPU, real and GC milliseconds
  (let ((run0 (get-internal-run-time)) (real0 (get-internal-real-time)) (gc0 sb-ext:*gc-run-time*))
    (let ((results (multiple-value-list (apply proc args))))
      (flet ((ms (dt) (floor (* dt 1000) internal-time-units-per-second)))
	(values results
		(ms (- (get-internal-run-time) run0))
		(ms (- (get-internal-real-time) real0))
		(ms (- sb-ext:*gc-run-time* gc0)))))))

(defnative "call-with-current-continuation" (proc &optional (tag *default-prompt-tag*)) ()
  ;; full, re-entrant: linklets are compiled for them (api.lisp); and,
  ;; as Racket's, delimited by the nearest prompt tagged TAG, if any
  (let ((prompt (and qsx::*full-continuations* (qsx::find-prompt tag))))
    (if prompt
	(delimited-call/cc proc tag prompt)
	(qsx::full-call/cc proc))))

(defun delimited-call/cc (proc tag prompt)
  "call/cc whose continuation is the frames up to PROMPT, tagged TAG.
Applied while the call's extent lasts, it returns from it; else it
replaces the current continuation up to the nearest prompt tagged TAG,
which stays, with its frames (and calls a thunk there, for
call-in-continuation), as Racket's non-composable continuations do."
  (multiple-value-bind (frames end) (capture-inside prompt)
    (let* ((winders (ldiff qsx::*winders* (svref prompt 4)))
           (outside (assoc tag *prompt-marks*))
           (marks (if outside (ldiff (current-marks) (cdr outside)) '()))
           (catch-tag (list 'delimited-continuation))
           (live (list t)))
      (flet ((k (&rest values)
               (if (car live)
                   (throw catch-tag (values-list values))
                   (let ((here (qsx::find-prompt tag)))
                     (unless here
                       (raise-exn "exn:fail:contract:continuation"
                                  (format nil "continuation application: no corresponding prompt in the current continuation~%  tag: ~A"
                                          (with-output-to-string (s) (print-value tag s :display)))))
                     (qsx::abort-to-prompt/keep
                      here
                      (lambda ()
                        (let ((qs-r6rs::*marks* (append marks (current-marks))))
                          (reenter-inside here frames end winders values))))))))
        #-sbcl (setf (gethash #'k *delimited-continuations*) t)
        (unwind-protect
             (block done
               (multiple-value-call #'qsx::call-in-or-values
                 (catch catch-tag (return-from done (funcall proc #'k)))))
          (setf (car live) nil))))))

;;; ------------------------------------------------------------------
;;; Load forms for the rest of the values compiled code may hold as
;;; literals (cache.lisp): prefab structs (the expander's serialized
;;; syntax uses them) and compiled regexps.  Other structs can't be.

(defun prefab-instance (key count fields)
  (make-instance-of (prefab-struct-type key count) fields))

(defun srcloc-instance (fields) (make-instance-of *srcloc-type* fields))

(defmethod make-load-form ((x rstruct) &optional environment)
  (declare (ignore environment))
  (let ((type (rstruct-type x)))
    (cond ((struct-type-prefab-key type)
	   `(prefab-instance ',(struct-type-prefab-key type) ,(struct-field-count x) ',(struct-fields-copy x)))
	  ((eq type *srcloc-type*) `(srcloc-instance ',(struct-fields-copy x)))
	  ;; one of the regexp layer's regexps (regexp-layer.lisp): its
	  ;; literal, compiled again by the layer when it's loaded, or kept
	  ;; as the literal, which the natives take, before the layer is in
	  ((layer-regexp-literal x)
	   `(let ((literal ',(layer-regexp-literal x)))
	      (if *regexp-instance* (literal-regexp literal) literal)))
	  (t (error "~S can't be in a compiled file: not a prefab struct" x)))))

(defmethod make-load-form ((x rregexp) &optional environment)
  (declare (ignore environment))
  `(make-rregexp ',(rregexp-source x) ',(rregexp-px x)))

(defnative "system-big-endian?" () (:leaf t) (bool (eq sb-c::*backend-byte-order* :big-endian)))

;;; The locale's encoding is UTF-8 here
(defnative "bytes->string/locale" (b &optional (err-char qs:false) (start 0) end) (:leaf t)
  (declare (ignore err-char))
  (sb-ext:octets-to-string b :external-format '(:utf-8 :replacement #\?) :start start :end end))
(defnative "locale-string-encoding" () (:leaf t) "UTF-8")

;;; ------------------------------------------------------------------
;;; Places and futures, without parallelism, as Racket CS is where
;;; neither is available: place-enabled? and futures-enabled? are #f, a
;;; future runs when it is touched, and a place channel is a queue
;;; within the one place there is.  Making a place is unsupported.

(defun unsupported (who what)
  (error 'racket-error :who who :type "exn:fail:unsupported"
		       :message (format nil "~A are not supported" what)))

(defnatives "#%futures"
  ("processor-count" () (processor-count))
  ("mark-future-trace-end!" () *void*)
  ("reset-future-logs-for-tracing!" () *void*))

(defun processor-count ()
  "The processors online, as sysconf says."
  (max 1 (sb-alien:alien-funcall
	  (sb-alien:extern-alien "sysconf" (function sb-alien:long sb-alien:int))
	  #+darwin 58 #-darwin 84)))	; _SC_NPROCESSORS_ONLN

;;; ------------------------------------------------------------------
;;; Will executors.  A will is registered for a value, but SBCL's
;;; finalizers can't hand a dead object back to be passed to its will,
;;; so no will becomes ready: will-try-execute gives #f, and
;;; will-execute would wait forever.  Racket promises nothing about when
;;; a will runs, so this is allowed, if unhelpful.

(defstruct (will-executor (:constructor make-will-executor* ())) (wills '()))

(defnatives "#%kernel"
  ("make-will-executor" () (make-will-executor*))
  ("will-executor?" (x) (bool (will-executor-p x)))
  ("will-register" (e v proc)
   (unless (will-executor-p e)
     (racket-error "will-register" "contract violation~%  expected: will-executor?~%  given: ~A" (written e)))
   (push (cons (sb-ext:make-weak-pointer v) proc) (will-executor-wills e))
   *void*)
  ("will-try-execute" (e &optional (none qs:false))
   (declare (ignore e))
   none)
  ("will-execute" (e)
   (declare (ignore e))
   (racket-error "will-execute" "would block forever (one thread)")))
