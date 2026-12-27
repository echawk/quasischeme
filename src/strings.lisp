; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME; -*-

;;;; Strings: the operations every mode shares
;;;;
;;;; CONCATENATE, SUBSEQ, COERCE and the like find out what kind of
;;;; sequence they were given each time, which costs more than copying a
;;;; short string.  A Scheme string is nearly always one of characters,
;;;; (simple-array character (*)): these look for that first, and compile
;;;; to a loop over it, or a block copy; a long one of ASCII is compact
;;;; (src/compact-strings.lisp), and any other string (a base string from
;;;; Common Lisp, a displaced one) goes the general way.

(in-package "QUASISCHEME")

(defun check-string-argument (who x)
  (if (stringp x) x (signal-who-type-error who 'simple-string x)))

(defun append-any-strings (who strings)
  "A new string of all of STRINGS, a list."
  (let ((n 0))
    (declare (type (mod #.array-dimension-limit) n))
    (dolist (s strings)
      (incf n (length (the string (check-string-argument who s)))))
    (if (and (< n **compact-length**) (every (lambda (s) (typep s 'wide-string)) strings))
	(fast-strings
	  (let ((new (make-string n)) (at 0))
	    (declare (type (mod #.array-dimension-limit) at))
	    ;; (no result form: S is NIL in it, which ABCL checks too)
	    (dolist (s strings)
	      (declare (type wide-string s))
	      (copy-chars new at s 0 (length s))
	      (incf at (length s)))
	    new))
	(join-parts n (loop for s in strings collect s collect 0 collect (length (the string s)))))))

(declaim (inline append-2-strings append-3-strings))
(defun append-2-strings (who a b)
  (fast-strings
    (if (and (typep a 'wide-string) (typep b 'wide-string))
	(let* ((la (length a)) (n (+ la (length b))))
	  (if (>= n **compact-length**)
	      (joined n a 0 la b 0 (length b))
	      (let ((new (make-string n)))
		(copy-chars new 0 a 0 la)
		(copy-chars new la b 0 (length b))
		new)))
	(append-any-strings who (list a b)))))

(defun append-3-strings (who a b c)
  (fast-strings
    (if (and (typep a 'wide-string) (typep b 'wide-string) (typep c 'wide-string))
	(let* ((la (length a)) (lab (+ la (length b))) (n (+ lab (length c))))
	  (if (>= n **compact-length**)
	      (joined n a 0 la b 0 (length b) c 0 (length c))
	      (let ((new (make-string n)))
		(copy-chars new 0 a 0 la)
		(copy-chars new la b 0 (length b))
		(copy-chars new lab c 0 (length c))
		new)))
	(append-any-strings who (list a b c)))))

(defun append-parts (who a a-start a-end &optional b b-start b-end c c-start c-end)
  "The string-append of up to three strings, or parts of them: S START END
is (substring S START END), or S itself if START is #f, or nothing if S is
NIL."
  (flet ((part (s start end)
	   ;; a wide or compact string and bounds it has
	   (cond ((null s) (values nil 0 0))
		 ((eq start false)
		  (check-string-argument who s)
		  (values s 0 (length (the string s))))
		 (t (let ((end (if (eq end false) nil end)))
		      (if (and (stringp s) (typep start 'fixnum)
			       (let ((end (or end (length s))))
				 (and (typep end 'fixnum) (<= 0 start end (length s)))))
			  (values s start (or end (length s)))
			  (let ((s (scheme-substring s start end)))
			    (values s 0 (length (the string s))))))))))
    (multiple-value-bind (a a-start a-end) (part a a-start a-end)
      (multiple-value-bind (b b-start b-end) (part b b-start b-end)
	(multiple-value-bind (c c-start c-end) (part c c-start c-end)
	  (declare (type (mod #.array-dimension-limit) a-start a-end b-start b-end c-start c-end))
	  (let* ((la (- a-end a-start)) (lb (- b-end b-start)) (n (+ la lb (- c-end c-start))))
	    (declare (type (mod #.array-dimension-limit) la lb n))
	    (if (and (< n **compact-length**) (typep a 'wide-string)
		     (typep b '(or null wide-string)) (typep c '(or null wide-string)))
		(let ((new (make-string n)))
		  (fast-strings
		    (copy-chars new 0 a a-start a-end)
		    (when b (copy-chars new la b b-start b-end))
		    (when c (copy-chars new (+ la lb) c c-start c-end)))
		  new)
		(joined n a a-start a-end (or b "") b-start b-end (or c "") c-start c-end))))))))

(defun copy-string (s &optional (start 0) end)
  "A new string of S's characters from START to END, or to its end if
that's NIL.  Bounds S doesn't have are SUBSEQ's error."
  (if (and (stringp s) (typep start 'fixnum)
	   (let ((end (or end (length s)))) (and (typep end 'fixnum) (<= 0 start end (length s)))))
      (fast-strings
	(let* ((end (or end (length s))) (n (- end start)))
	  (declare (type (mod #.array-dimension-limit) start end n))
	  (if (and (< n **compact-length**) (typep s 'wide-string))
	      (let ((new (make-string n)))
		(copy-chars new 0 s start end)
		new)
	      (joined n s start end))))
      (subseq (the string s) start end)))

(defun move-string (to at from start end)
  "Copy FROM's characters from START to END into TO at AT, all in their
bounds; TO and FROM may be one string, and the parts overlap."
  (declare (type (mod #.array-dimension-limit) at start end))
  (cond ((and (typep to 'wide-string) (typep from 'wide-string)
	      ;; SBCL's block copy goes the right way when they overlap
	      #-sbcl (not (eq to from)))
	 (fast-strings (copy-chars to at from start end)))
	#+sbcl
	((and (compact-string-p to) (/= start end))
	 (let ((from (if (or (simple-string-p from) (compact-string-p from))
			 (string-storage from)
			 (coerce (the string from) 'simple-string))))
	   (unless (or (typep (compact-string-data to) 'wide-string) (ascii-part-p from start end))
	     (when (eq from (compact-string-data to)) (setq from (copy-seq from)))
	     (widen-string to))
	   ;; (a block copy of one kind; of two they're different strings)
	   (copy-simple-part (compact-string-data to) at from start end)))
	((and (eq to from) (> at start))
	 (loop for i from (1- end) downto start
	       do (setf (char to (+ at (- i start))) (char from i))))
	(t (loop for i from start below end for j from at
		 do (setf (char to j) (char from i)))))
  to)

(defun fill-string (s c start end)
  (if (typep s 'wide-string)
      (fast-strings (fill s (the character c) :start start :end end))
      (progn
	#+(and sbcl sb-unicode)
	(when (and (< start end) (not (typep c 'base-char)) (compact-string-p s)) (widen-string s))
	(fill (the string s) (the character c) :start start :end end))))

(defun made-string (s)
  "New string S, from one of Common Lisp's functions, as Scheme's are: wide,
or compact, so that any character may be stored in it."
  (if (typep s 'wide-string) (compacted s) (copy-string s)))

(defun string-to-list (s start end)
  "The characters of S from START to END, both in its bounds."
  (declare (type (mod #.array-dimension-limit) start end))
  (let ((list '()))
    (if (typep s 'wide-string)
	(fast-strings
	  (loop for i of-type fixnum from (1- end) downto start do (push (schar s i) list)))
	(loop for i from (1- end) downto start do (push (string-char s i) list)))
    list))

(defun list-to-string (list)
  "A string of the characters of LIST, a proper list."
  (let ((n (length (the list list))))
    (declare (type (mod #.array-dimension-limit) n))
    (let ((new (make-string n)) (i 0))
      (declare (type (mod #.array-dimension-limit) i))
      (fast-strings
	(dolist (c list)
	  (setf (schar new i) (the character c))
	  (incf i)))
      (compacted new))))

(defun map-ascii-case (s start end up)
  "A copy of string S with the characters from START to END in upper case
if UP, else in lower; or NIL if one of them isn't ASCII, whose case takes
Unicode's tables."
  (declare (type (mod #.array-dimension-limit) start end))
  #+sbcl
  (when (and (compact-string-p s) (<= start end (length (the string s)))
	     (typep (compact-string-data s) 'simple-base-string))
    ;; (nothing to look for: the characters are all ASCII)
    (fast-strings
      (let* ((data (sb-ext:truly-the simple-base-string (compact-string-data s))) (n (length s))
	     (new (make-string n :element-type 'base-char)) (from (char-code (if up #\a #\A))))
	(declare (type string-index n))
	(copy-simple-part new 0 data 0 n)
	(loop for i of-type string-index from start below end
	      do (let ((code (char-code (schar data i))))
		   (when (< -1 (- code from) 26)
		     (setf (schar new i) (sb-ext:truly-the base-char (code-char (logxor code 32)))))))
	(return-from map-ascii-case (if (>= n **compact-length**) (wrap-base-string new) (made-string new))))))
  (when (and (<= start end (length (the string s))))
    (fast-strings
      (let* ((s (if (typep s 'wide-string) s (coerce (the string s) 'wide-string)))
	     (new (make-string (length s))) (from (char-code (if up #\a #\A))) (flip 32))
	(copy-chars new 0 s 0 start)
	(loop for i of-type fixnum from start below end
	      do (let* ((c (schar s i)) (code (char-code c)))
		   (when (>= code 128) (return-from map-ascii-case nil))
		   (setf (schar new i)
			 (if (< -1 (- code from) 26) (code-char (logxor code flip)) c))))
	(copy-chars new end s end (length s))
	(compacted new)))))

;;; R5RS's own, which src/builtin.scm open-codes as calls of these

(defun scheme-substring (s start &optional end)
  (copy-string (check-string-argument "substring" s) start end))

(defun scheme-string-copy (s)
  (copy-string (check-string-argument "string-copy" s) 0 nil))

(defun scheme-string->list (s)
  (check-string-argument "string->list" s)
  (string-to-list s 0 (length (the string s))))

(defun scheme-list->string (list)
  (list-to-string list))

;;; UTF-8 of ASCII text, a byte a character: nearly all there is

(defun ascii-octets (s start end)
  "The bytes of S's characters from START to END, in its bounds, if they
are all ASCII; else NIL."
  (declare (type (mod #.array-dimension-limit) start end))
  #+sbcl
  (when (and (stringp s) (<= start end (length s)))
    (let ((data (string-storage s)))
      (when (typep data 'simple-base-string)
	(let ((bytes (make-array (- end start) :element-type '(unsigned-byte 8))))
	  (move-bytes bytes 0 data start end 1)
	  (return-from ascii-octets bytes)))))
  (when (and (typep s 'wide-string) (<= start end (length s)))
    (fast-strings
      (let ((bytes (make-array (- end start) :element-type '(unsigned-byte 8))))
	(loop for i of-type (mod #.array-dimension-limit) from start below end
	      for j of-type (mod #.array-dimension-limit) from 0
	      do (let ((code (char-code (schar s i))))
		   (when (>= code 128) (return-from ascii-octets nil))
		   (setf (aref bytes j) code)))
	bytes))))

(defun ascii-octets-string (bytes start end)
  "The string whose UTF-8 is BYTES from START to END, in its bounds, if
they are all ASCII; else NIL."
  (declare (type (mod #.array-dimension-limit) start end))
  (when (and (typep bytes '(simple-array (unsigned-byte 8) (*))) (<= start end (length bytes)))
    #+sbcl
    (when (>= (- end start) **compact-length**)
      (unless (ascii-bytes-p bytes start end) (return-from ascii-octets-string nil))
      (let ((data (make-string (- end start) :element-type 'base-char)))
	(move-bytes data 0 bytes start end 1)
	(return-from ascii-octets-string (wrap-base-string data))))
    (fast-strings
      (let ((s (make-string (- end start))))
	(loop for i of-type (mod #.array-dimension-limit) from start below end
	      for j of-type (mod #.array-dimension-limit) from 0
	      do (let ((byte (aref bytes i)))
		   (when (>= byte 128) (return-from ascii-octets-string nil))
		   (setf (schar s j) (code-char byte))))
	s))))

;;; ------------------------------------------------------------------
;;; To ports, and simple data (src/char-ports.lisp has the rest)

(defun write-a-string (s port)
  "Write string S to PORT, as it is."
  (fast-strings (put-string (the string s) port 0 (length (the string s))))
  unspecific)

(defun write-a-fixnum (n port)
  "Write fixnum N in decimal to PORT: its digits made in one buffer, on the
stack."
  (declare (type fixnum n))
  (fast-strings
    (let ((buffer (make-string 24)) (i 24) (left (abs n)))
      (declare (dynamic-extent buffer) (type (integer 0 24) i)
	       (type (integer 0 #.(- most-negative-fixnum)) left))
      (loop (multiple-value-bind (q digit) (truncate left 10)
	      (decf i)
	      (setf (schar buffer i) (code-char (+ 48 digit)) left q)
	      (when (= q 0) (return))))
      (when (minusp n) (decf i) (setf (schar buffer i) #\-))
      (put-string buffer port i 24)))
  unspecific)

(defun write-simple-datum (obj port written)
  "Write OBJ to PORT if it's a fixnum, or if WRITTEN is #f, as for
DISPLAY, a string or character: true if so, else #f."
  (cond ((typep obj 'fixnum) (write-a-fixnum obj port) true)
	((not (eq written false)) false)
	((stringp obj) (write-a-string obj port) true)
	((characterp obj) (put-char obj port) true)
	(t false)))

;;; NEWLINE and WRITE-CHAR return no value worth printing, as in Scheme

(defun scheme-newline (&optional (port *standard-output*))
  (put-char #\Newline port)
  unspecific)

(defun scheme-write-char (char &optional (port *standard-output*))
  (put-char char port)
  unspecific)
