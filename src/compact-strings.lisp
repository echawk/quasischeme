; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME; -*-

;;;; Compact strings: a long string of ASCII, one byte a character
;;;;
;;;; A Scheme string is a (simple-array character (*)), a WIDE-STRING: four
;;;; bytes a character in SBCL.  Its base strings take one, but hold ASCII
;;;; alone, and STRING-SET! may put any character into a string, which must
;;;; stay the same object.  So a long string of ASCII made by STRING-APPEND,
;;;; SUBSTRING and the like is an array header, as an adjustable array has,
;;;; over a base string; when a character that isn't ASCII is stored into it,
;;;; the header gets a wide string instead (WIDEN-STRING).  To Common Lisp
;;;; both are strings, though not simple ones.
;;;;
;;;; Only from **COMPACT-LENGTH** characters: a header takes 64 bytes, and
;;;; reading a character two loads more.  Elsewhere than in SBCL no string is
;;;; compact, and every string of ours is a WIDE-STRING.

(in-package "QUASISCHEME")

(deftype wide-string () '(simple-array character (*)))

(deftype string-index () '(mod #.array-dimension-limit))

(defmacro fast-strings (&body body)
  `(locally (declare (optimize (speed 3) (safety 1) (debug 0) (compilation-speed 0))
		     #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))
     ,@body))

(declaim (type string-index **compact-length**))
(#+sbcl sb-ext:defglobal #-sbcl defvar **compact-length**
  #+(and sbcl sb-unicode) 256 #-(and sbcl sb-unicode) (1- array-dimension-limit)
  "The length from which a string of ASCII is made compact.")

#+(and sbcl sb-unicode)
(defun set-compact-length ()
  "The length QUASISCHEME_COMPACT_STRINGS asks for: 0 for no compact strings,
and 1 for all that can be, for the tests."
  (let ((n (ignore-errors (parse-integer (sb-ext:posix-getenv "QUASISCHEME_COMPACT_STRINGS")))))
    (setf **compact-length** (cond ((null n) 256) ((plusp n) n) (t (1- array-dimension-limit))))))
#-(and sbcl sb-unicode)
(defun set-compact-length ())
(set-compact-length)

(declaim (inline compact-string-p compact-string-data string-storage))
(defun compact-string-p (x)
  "Whether X is a string with a header over all of a simple one: compact, or
one that was.  (Asked in a way that tells SBCL's compiler nothing about X's
type, since WIDEN-STRING changes it.)"
  #+sbcl
  (and (sb-kernel:%other-pointer-p x)
       (let ((tag (sb-kernel:%other-pointer-widetag x)))
	 (or (= tag sb-vm:complex-base-string-widetag)
	     #+sb-unicode (= tag sb-vm:complex-character-string-widetag)))
       (not (sb-kernel::%array-displaced-p (sb-ext:truly-the (and string (not simple-array)) x))))
  #-sbcl (progn x nil))

(defun compact-string-data (s)
  "The simple string that S, for which COMPACT-STRING-P is true, is over."
  #+sbcl (sb-ext:truly-the simple-string
			   (sb-kernel:%array-data (sb-ext:truly-the (and string (not simple-array)) s)))
  #-sbcl s)

(defun string-storage (x)
  "The simple array that holds X's elements, if X is compact; else X.  What's
marked on an array's header (immutability) is marked on this."
  (if (compact-string-p x) (compact-string-data x) x))

#+sbcl
(defun wrap-base-string (data)
  "The compact string over DATA, a simple base string."
  (declare (type simple-base-string data))
  (let ((n (length data))
	(s (sb-kernel:make-array-header sb-vm:complex-base-string-widetag 1)))
    (setf (sb-kernel:%array-fill-pointer s) n
	  (sb-kernel::%array-available-elements s) n
	  (sb-kernel:%array-data s) data
	  (sb-kernel::%array-displacement s) 0
	  (sb-kernel::%array-displaced-p s) nil
	  (sb-kernel::%array-displaced-from s) nil)
    (sb-kernel:%set-array-dimension s 0 n)
    s))

#+(and sbcl sb-unicode)
(defun widen-string (s)
  "Have compact string S hold characters of any kind.  The new storage goes in
before the header says so: what reads S asks the storage what it is."
  (let ((data (compact-string-data s)))
    (when (typep data 'simple-base-string)
      (let ((wide (make-string (length data))))
	(replace wide data)
	(setf (sb-kernel:%array-data s) wide)
	(sb-sys:with-pinned-objects (s)
	  (setf (sb-sys:sap-ref-8 (sb-sys:int-sap (- (sb-kernel:get-lisp-obj-address s)
						      sb-vm:other-pointer-lowtag))
				  0)
		sb-vm:complex-character-string-widetag)))))
  s)

(defun truncate-string (s n)
  "S with its first N characters left: S itself, except where a string can't
be made shorter."
  #+sbcl
  (if (compact-string-p s)
      (progn (setf (sb-kernel:%array-fill-pointer s) n)
	     (sb-kernel:%set-array-dimension s 0 n)
	     s)
      (sb-kernel:%shrink-vector s n))
  #-sbcl (subseq s 0 n))

;;; ------------------------------------------------------------------
;;; One character

(defun general-char (s i)
  (char (the string s) i))

(defun set-general-char (s i c)
  "Store character C at I in string S, of any kind."
  (declare (type string s) (type character c))
  #+sbcl
  (when (and (compact-string-p s) (typep c 'base-char) (typep i 'string-index) (< i (length s)))
    (let ((data (compact-string-data s)))
      (fast-strings
	(when (and (typep data 'simple-base-string) (< i (length data)))
	  (return-from set-general-char (setf (schar data i) c))))))
  #+(and sbcl sb-unicode)
  (when (and (not (typep c 'base-char)) (compact-string-p s))
    ;; an index S hasn't got is an error with S as it was
    (char s i)
    (widen-string s))
  (setf (char s i) c))

(declaim (inline string-char))
(defun string-char (s i)
  "S's character I, S being a string: an index it hasn't got is CHAR's error."
  (fast-strings
    (if (and (typep s 'wide-string) (typep i 'fixnum) (< -1 i (length s)))
	(schar s i)
	(or #+sbcl
	    (when (compact-string-p s)
	      (let ((data (compact-string-data s)))
		(when (and (typep data 'simple-base-string) (typep i 'fixnum) (< -1 i (length data))
			   (< i (the string-index (length (sb-ext:truly-the vector s)))))
		  (schar data i))))
	    (values (general-char s i))))))

(declaim (inline set-string-char))
(defun set-string-char (s i c)
  "Store C at I in S, a string: the wrong kind of any is a Lisp error."
  (fast-strings
    (if (and (typep s 'wide-string) (typep i 'fixnum) (< -1 i (length s)) (characterp c))
	(setf (schar s i) c)
	(values (set-general-char s i c)))))

(defsetf string-char set-string-char)

(declaim (inline plain-string))
(defun plain-string (s)
  "S, a string, as a simple one: for SB-UNIX's functions, which take no other."
  (if (simple-string-p s) s (coerce (the string s) 'simple-string)))

;;; SBCL's foreign calls (SB-POSIX's among them) take a simple string alone
;;; for a C-STRING, where most of its functions take any.
#+sbcl
(let ((name (find-symbol "STRING-TO-C-STRING" "SB-ALIEN")))
  (when (and name (fboundp name))
    (sb-int:encapsulate name 'compact-strings
			(lambda (f string &rest more)
			  (declare (dynamic-extent more))
			  (apply f (if (compact-string-p string) (coerce string 'simple-string) string) more)))))

;;; ------------------------------------------------------------------
;;; Comparing

#+sbcl
(defmacro same-bytes-p (a b n)
  "Whether the first N bytes of vectors A and B are the same."
  `(sb-sys:with-pinned-objects (,a ,b)
     (let ((a (sb-sys:vector-sap ,a)) (b (sb-sys:vector-sap ,b)) (n ,n) (i 0))
       (declare (type (unsigned-byte 60) n i))
       (loop
	 (when (> (+ i 8) n)
	   (return (loop while (< i n)
			 always (= (sb-sys:sap-ref-8 a i) (sb-sys:sap-ref-8 b i))
			 do (incf i))))
	 (unless (= (sb-sys:sap-ref-64 a i) (sb-sys:sap-ref-64 b i)) (return nil))
	 (incf i 8)))))

(declaim (inline character-strings-equal))
(defun character-strings-equal (a b)
  "Whether the wide strings A and B are STRING=: without STRING='s dispatch
on its arguments' kinds and its bounds."
  (declare (type wide-string a b) (optimize speed (safety 0)))
  (let ((n (length a)))
    (and (= n (length b))
	 #+(and sbcl sb-unicode) (same-bytes-p a b (* 4 n))
	 #-(and sbcl sb-unicode)
	 (loop for i of-type fixnum below n
	       always (char= (schar a i) (schar b i))))))

(defun strings-equal (a b)
  "Whether A and B are STRING=."
  (cond ((and (typep a 'wide-string) (typep b 'wide-string)) (character-strings-equal a b))
	((not (and (stringp a) (stringp b))) (string= a b))
	((/= (length a) (length b)) nil)
	#+sbcl
	((and (compact-string-p a) (compact-string-p b)
	      (typep (compact-string-data a) 'simple-base-string)
	      (typep (compact-string-data b) 'simple-base-string))
	 (let ((x (compact-string-data a)) (y (compact-string-data b)))
	   (fast-strings (same-bytes-p x y (the string-index (length a))))))
	(t (string= a b))))

;;; ------------------------------------------------------------------
;;; Copying

#+sbcl
(defmacro move-bytes (to at from start end width)
  `(sb-sys:with-pinned-objects (,to ,from)
     (sb-sys:memmove (sb-sys:sap+ (sb-sys:vector-sap ,to) (* ,width ,at))
		     (sb-sys:sap+ (sb-sys:vector-sap ,from) (* ,width ,start))
		     (* ,width (- ,end ,start)))))

#+sbcl
(defun copy-many-chars (to at from start end)
  "COPY-CHARS by C's memmove, which copies 32 bytes at a step where
SBCL's own loop copies 8: from about 60 characters it's faster, and three
times as fast for thousands."
  (declare (type wide-string to from) (type string-index at start end))
  (assert (and (<= start end (length from)) (<= (+ at (- end start)) (length to))))
  (move-bytes to at from start end 4)
  nil)

(declaim (inline copy-chars))
(defun copy-chars (to at from start end)
  "Copy wide string FROM's characters from START to END into TO, another
one, at AT."
  (declare (type wide-string to from) (type string-index at start end))
  #+sbcl
  (if (> (- end start) 60)
      (copy-many-chars to at from start end)
      (replace to from :start1 at :start2 start :end2 end))
  #-sbcl (replace to from :start1 at :start2 start :end2 end))

(defun simple-part (s start end)
  "A simple string and where in it S's characters from START to END, in its
bounds, are."
  (declare (type string s) (type string-index start end))
  (cond ((simple-string-p s) (values s start end))
	((compact-string-p s) (values (compact-string-data s) start end))
	(t (let ((new (make-string (- end start))))
	     (values (replace new s :start2 start :end2 end) 0 (- end start))))))

#+sbcl
(defun ascii-part-p (s start end)
  "Whether simple string S's characters from START to END, in its bounds, are
all ASCII."
  (declare (type string-index start end))
  (or (typep s 'simple-base-string)
      (let ((s s) (i start))
	(declare (type wide-string s) (type string-index i))
	(fast-strings
	  ;; two characters to a word, from an even index
	  (when (and (oddp i) (< i end))
	    (unless (< (char-code (schar s i)) 128) (return-from ascii-part-p nil))
	    (incf i))
	  (sb-sys:with-pinned-objects (s)
	    (let ((sap (sb-sys:vector-sap s)))
	      (loop while (< (+ i 7) end)
		    do (unless (zerop (logand #xFFFFFF80FFFFFF80
					      (logior (sb-sys:sap-ref-64 sap (* 4 i))
						      (sb-sys:sap-ref-64 sap (* 4 (+ i 2)))
						      (sb-sys:sap-ref-64 sap (* 4 (+ i 4)))
						      (sb-sys:sap-ref-64 sap (* 4 (+ i 6))))))
			 (return-from ascii-part-p nil))
		       (incf i 8))))
	  (loop while (< i end)
		do (unless (< (char-code (schar s i)) 128) (return-from ascii-part-p nil))
		   (incf i))
	  t))))

(defun ascii-string-p (s)
  "Whether string S's characters are all ASCII."
  #+sbcl (multiple-value-call #'ascii-part-p (simple-part s 0 (length (the string s))))
  #-sbcl (if (typep s 'wide-string)
	     (fast-strings (loop for c across s always (< (char-code c) 128)))
	     (every (lambda (c) (< (char-code c) 128)) (the string s))))

#+sbcl
(defun ascii-bytes-p (bytes start end)
  "Whether BYTES from START to END, in its bounds, are all below 128."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type string-index start end))
  (let ((i start))
    (declare (type string-index i))
    (fast-strings
      (sb-sys:with-pinned-objects (bytes)
	(let ((sap (sb-sys:vector-sap bytes)))
	  (loop while (< (+ i 31) end)
		do (unless (zerop (logand #x8080808080808080
					  (logior (sb-sys:sap-ref-64 sap i)
						  (sb-sys:sap-ref-64 sap (+ i 8))
						  (sb-sys:sap-ref-64 sap (+ i 16))
						  (sb-sys:sap-ref-64 sap (+ i 24)))))
		     (return-from ascii-bytes-p nil))
		   (incf i 32))))
      (loop while (< i end)
	    do (unless (< (aref bytes i) 128) (return-from ascii-bytes-p nil))
	       (incf i))
      t)))

(defun copy-simple-part (to at from start end)
  "Copy simple string FROM's characters from START to END into TO, a simple
one that can hold them, at AT, all in their bounds."
  (declare (type string-index at start end))
  #+sbcl
  (fast-strings
    (etypecase to
      (wide-string
       (etypecase from
	 (wide-string (copy-chars to at from start end))
	 (simple-base-string
	  (loop for i of-type string-index from start below end
		for j of-type string-index from at
		do (setf (schar to j) (schar from i))))))
      (simple-base-string
       (etypecase from
	 (wide-string
	  (loop for i of-type string-index from start below end
		for j of-type string-index from at
		do (setf (schar to j) (sb-ext:truly-the base-char (schar from i)))))
	 (simple-base-string
	  (assert (and (<= start end (length from)) (<= (+ at (- end start)) (length to))))
	  (move-bytes to at from start end 1))))))
  #-sbcl (replace (the string to) (the string from) :start1 at :start2 start :end2 end)
  to)

(defun join-parts (n parts)
  "A new string of N characters, those of PARTS, a list of strings each with
its start and end, in its bounds: compact if it's long and they're ASCII."
  (declare (type string-index n))
  #+sbcl
  (when (and (>= n **compact-length**)
	     (loop for (s start end) on parts by #'cdddr
		   always (multiple-value-call #'ascii-part-p (simple-part s start end))))
    (let ((data (make-string n :element-type 'base-char)) (at 0))
      (declare (type string-index at))
      (loop for (s start end) on parts by #'cdddr
	    do (multiple-value-call #'copy-simple-part data at (simple-part s start end))
	       (incf at (- (the string-index end) (the string-index start))))
      (return-from join-parts (wrap-base-string data))))
  (let ((new (make-string n)) (at 0))
    (declare (type string-index at))
    (loop for (s start end) on parts by #'cdddr
	  do (multiple-value-call #'copy-simple-part new at (simple-part s start end))
	     (incf at (- (the string-index end) (the string-index start))))
    new))

(defmacro joined (n &rest parts)
  "JOIN-PARTS with its list on the stack."
  (let ((list (gensym "PARTS")))
    `(let ((,list (list ,@parts)))
       (declare (dynamic-extent ,list))
       (join-parts ,n ,list))))

(declaim (inline compacted))
(defun compacted (s)
  "S, a new string, or a compact one of its characters if it's long and ASCII."
  (if (and (typep s 'wide-string) (>= (length s) **compact-length**))
      (joined (length s) s 0 (length s))
      s))
