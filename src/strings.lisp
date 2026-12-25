; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME; -*-

;;;; Strings: the operations every mode shares
;;;;
;;;; CONCATENATE, SUBSEQ, COERCE and the like find out what kind of
;;;; sequence they were given each time, which costs more than copying a
;;;; short string.  A Scheme string is nearly always one of characters,
;;;; (simple-array character (*)): these look for that first, and compile
;;;; to a loop over it, or a block copy; any other string (a base string
;;;; from Common Lisp, a displaced one) goes the general way.

(in-package "QUASISCHEME")

#+sbcl
(defun copy-many-chars (to at from start end)
  "COPY-CHARS by C's memmove, which copies 32 bytes at a step where
SBCL's own loop copies 8: from about 60 characters it's faster, and three
times as fast for thousands."
  (declare (type wide-string to from) (type (mod #.array-dimension-limit) at start end))
  (assert (and (<= start end (length from)) (<= (+ at (- end start)) (length to))))
  (sb-sys:with-pinned-objects (to from)
    (sb-sys:memmove (sb-sys:sap+ (sb-sys:vector-sap to) (* 4 at))
		      (sb-sys:sap+ (sb-sys:vector-sap from) (* 4 start))
		      (* 4 (- end start))))
  nil)

(declaim (inline copy-chars))
(defun copy-chars (to at from start end)
  "Copy wide string FROM's characters from START to END into TO, another
one, at AT."
  (declare (type wide-string to from) (type (mod #.array-dimension-limit) at start end))
  #+sbcl
  (if (> (- end start) 60)
      (copy-many-chars to at from start end)
      (replace to from :start1 at :start2 start :end2 end))
  #-sbcl (replace to from :start1 at :start2 start :end2 end))

(defun check-string-argument (who x)
  (if (stringp x) x (signal-who-type-error who 'simple-string x)))

(defun append-any-strings (who strings)
  "A new string of all of STRINGS, a list."
  (let ((n 0))
    (declare (type (mod #.array-dimension-limit) n))
    (dolist (s strings)
      (incf n (length (the string (check-string-argument who s)))))
    (if (every (lambda (s) (typep s 'wide-string)) strings)
	(fast-strings
	  (let ((new (make-string n)) (at 0))
	    (declare (type (mod #.array-dimension-limit) at))
	    (dolist (s strings new)
	      (declare (type wide-string s))
	      (copy-chars new at s 0 (length s))
	      (incf at (length s)))))
	(apply #'concatenate 'simple-string strings))))

(declaim (inline append-2-strings append-3-strings))
(defun append-2-strings (who a b)
  (fast-strings
    (if (and (typep a 'wide-string) (typep b 'wide-string))
	(let* ((la (length a)) (new (make-string (+ la (length b)))))
	  (copy-chars new 0 a 0 la)
	  (copy-chars new la b 0 (length b))
	  new)
	(append-any-strings who (list a b)))))

(defun append-3-strings (who a b c)
  (fast-strings
    (if (and (typep a 'wide-string) (typep b 'wide-string) (typep c 'wide-string))
	(let* ((la (length a)) (lab (+ la (length b))) (new (make-string (+ lab (length c)))))
	  (copy-chars new 0 a 0 la)
	  (copy-chars new la b 0 (length b))
	  (copy-chars new lab c 0 (length c))
	  new)
	(append-any-strings who (list a b c)))))

(defun append-parts (who a a-start a-end &optional b b-start b-end c c-start c-end)
  "The string-append of up to three strings, or parts of them: S START END
is (substring S START END), or S itself if START is #f, or nothing if S is
NIL."
  (flet ((part (s start end)
	   ;; a wide string and bounds it has
	   (cond ((null s) (values nil 0 0))
		 ((eq start false)
		  (check-string-argument who s)
		  (let ((s (if (typep s 'wide-string) s (coerce s 'wide-string)))) (values s 0 (length s))))
		 (t (let ((end (if (eq end false) nil end)))
		      (if (and (typep s 'wide-string) (typep start 'fixnum)
			       (let ((end (or end (length s))))
				 (and (typep end 'fixnum) (<= 0 start end (length s)))))
			  (values s start (or end (length s)))
			  (let ((s (coerce (scheme-substring s start end) 'wide-string)))
			    (values s 0 (length s)))))))))
    (multiple-value-bind (a a-start a-end) (part a a-start a-end)
      (multiple-value-bind (b b-start b-end) (part b b-start b-end)
	(multiple-value-bind (c c-start c-end) (part c c-start c-end)
	  (declare (type (mod #.array-dimension-limit) a-start a-end b-start b-end c-start c-end))
	  (let* ((la (- a-end a-start)) (lb (- b-end b-start))
		 (new (make-string (+ la lb (- c-end c-start)))))
	    (declare (type (mod #.array-dimension-limit) la lb))
	    (fast-strings
	      (copy-chars new 0 (the wide-string a) a-start a-end)
	      (when b (copy-chars new la (the wide-string b) b-start b-end))
	      (when (< c-start c-end) (copy-chars new (+ la lb) (the wide-string c) c-start c-end)))
	    new))))))

(defun copy-string (s start end)
  "A new string of S's characters from START to END, or to its end if
that's NIL.  Bounds S doesn't have are SUBSEQ's error."
  (if (and (typep s 'wide-string) (typep start 'fixnum)
	   (let ((end (or end (length s)))) (and (typep end 'fixnum) (<= 0 start end (length s)))))
      (fast-strings
	(let* ((end (or end (length s))) (new (make-string (- end start))))
	  (declare (type wide-string s) (type (mod #.array-dimension-limit) start end))
	  (copy-chars new 0 s start end)
	  new))
      (subseq (the string s) start end)))

(defun move-string (to at from start end)
  "Copy FROM's characters from START to END into TO at AT, all in their
bounds; TO and FROM may be one string, and the parts overlap."
  (declare (type (mod #.array-dimension-limit) at start end))
  (cond ((and (typep to 'wide-string) (typep from 'wide-string)
	      ;; SBCL's block copy goes the right way when they overlap
	      #-sbcl (not (eq to from)))
	 (fast-strings (copy-chars to at from start end)))
	((and (eq to from) (> at start))
	 (loop for i from (1- end) downto start
	       do (setf (char to (+ at (- i start))) (char from i))))
	(t (loop for i from start below end for j from at
		 do (setf (char to j) (char from i)))))
  to)

(defun fill-string (s c start end)
  (if (typep s 'wide-string)
      (fast-strings (fill s (the character c) :start start :end end))
      (fill (the string s) (the character c) :start start :end end)))

(defun string-to-list (s start end)
  "The characters of S from START to END, both in its bounds."
  (declare (type (mod #.array-dimension-limit) start end))
  (let ((list '()))
    (if (typep s 'wide-string)
	(fast-strings
	  (loop for i of-type fixnum from (1- end) downto start do (push (schar s i) list)))
	(loop for i from (1- end) downto start do (push (char s i) list)))
    list))

(defun list-to-string (list)
  "A string of the characters of LIST, a proper list."
  (let ((n (length (the list list))))
    (declare (type (mod #.array-dimension-limit) n))
    (let ((new (make-string n)) (i 0))
      (declare (type (mod #.array-dimension-limit) i))
      (fast-strings
	(dolist (c list new)
	  (setf (schar new i) (the character c))
	  (incf i))))))

(defun map-ascii-case (s start end up)
  "A copy of string S with the characters from START to END in upper case
if UP, else in lower; or NIL if one of them isn't ASCII, whose case takes
Unicode's tables."
  (declare (type (mod #.array-dimension-limit) start end))
  (when (and (typep s 'wide-string) (<= start end (length s)))
    (fast-strings
      (let ((new (make-string (length s))) (from (char-code (if up #\a #\A))) (flip 32))
	(copy-chars new 0 s 0 start)
	(loop for i of-type fixnum from start below end
	      do (let* ((c (schar s i)) (code (char-code c)))
		   (when (>= code 128) (return-from map-ascii-case nil))
		   (setf (schar new i)
			 (if (< -1 (- code from) 26) (code-char (logxor code flip)) c))))
	(copy-chars new end s end (length s))
	new))))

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
