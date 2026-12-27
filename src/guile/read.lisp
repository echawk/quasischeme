;;;; -*- mode: Lisp; coding: utf-8 -*-
;;;;
;;;; Guile's READ, for plain data in a port's buffer
;;;;
;;;; Guile's reader (ice-9/read.scm) is Scheme that takes a character at a
;;;; time from the port, makes its some forty local procedures at each call
;;;; and works out its options again: reading a file of numbers took twenty
;;;; times what R7RS mode's reader does.  PLAIN-READ reads one datum straight
;;;; from the octets of a UTF-8 port's buffer when all of it is plain:
;;;; ASCII; lists, vectors, strings with the common escapes, numbers,
;;;; symbols, booleans, characters and the quote forms.  It consumes nothing
;;;; before it has the whole datum, so at anything else (block and datum
;;;; comments, keywords, arrays, a reader extension, an option set, an error,
;;;; the end of the file) it gives up and Guile's reader starts from the same
;;;; place.  The line, the column and the source properties are Guile's.

(in-package "QUASISCHEME-GUILE")

(defconstant +read-depth+ 1000 "Data nested deeper is Guile's reader's.")

(defun plain-read-options-p ()
  "Are the read options the ones Guile starts with (positions and
square-brackets, no other; copy-source changes nothing)?"
  (loop for o in *read-options*
	for expected in '(:any t nil nil nil t nil nil nil nil)
	always (or (eq expected :any) (eq (and (third o) t) expected))))

(defun refillable-port-p (port)
  "Can more of PORT's input be read ahead of a datum's end without waiting
or running Scheme code: is it a string's, a bytevector's or a regular
file's?"
  (and (eq (gslot port buffering) :full)
       (or (memory-p (gslot port data))
	   (and (gslot port fd)
		;; the buffer FD-PORT gives a regular file
		(>= (length (the octets (svref (gslot port rbuffer) 0))) +file-buffer-size+)))))

(defun extend-port-buffer (port start)
  "Read more of PORT's input behind what its buffer holds, the buffer's
octets from START on kept: how far down they moved.  At the end of the
input nothing is added, and the end of file is pending."
  (declare (fixnum start))
  (let* ((rb (gslot port rbuffer)) (buf (svref rb 0)) (end (svref rb 2)) (shift 0))
    (declare (simple-vector rb) (type octets buf) (fixnum end shift))
    (unless (port-eof-pending port)
      (when (= end (length buf))
	(if (> start (ash (length buf) -1)) ; they fit in the first half
	    (progn (replace buf buf :start2 start :end2 end)
		   (setq shift start end (- end start)))
	    (let ((new (make-octets (* 2 (length buf)))))
	      (replace new buf :end2 end)
	      (setq buf new)))
	(setf (svref rb 0) buf (svref rb 1) (- start shift) (svref rb 2) end))
      (let ((n (funcall (the function (gslot port read-fn)) buf end (- (length buf) end))))
	(declare (fixnum n))
	(if (zerop n)
	    (setf (port-eof-pending port) t)
	    (setf (svref rb 2) (+ end n)))))
    shift))

(declaim (inline delimiter-octet-p))
(defun delimiter-octet-p (b)
  (case b ((9 10 12 13 32 34 40 41 59 91 93) t)))

(defun octets-chars (buf start end)
  "The string of BUF's octets, ASCII, from START to END."
  (declare (type octets buf) (fixnum start end) (optimize speed))
  (let ((s (make-string (- end start))))
    (loop for i of-type fixnum from start below end
	  for j of-type fixnum from 0
	  do (setf (schar s j) (code-char (aref buf i))))
    s))

(defun octets-integer (buf start end)
  "The integer that BUF's octets from START to END, not none, write in at
most 18 digits, or NIL."
  (declare (type octets buf) (type (integer 0 #.(ash most-positive-fixnum -1)) start end)
	   (optimize speed))
  (let* ((first (aref buf start)) (signed (or (= first 43) (= first 45)))
	 (i (if signed (1+ start) start)) (n 0))
    (declare (type (integer 0 #.(expt 10 18)) n) (type (integer 0 #.(ash most-positive-fixnum -1)) i))
    (when (and (< i end) (<= (- end i) 18))
      (loop while (< i end)
	    do (let ((d (- (aref buf i) 48)))
		 (unless (<= 0 d 9) (return-from octets-integer nil))
		 (setq n (ldb (byte 60 0) (+ (* n 10) d)) i (1+ i))))
      (if (= first 45) (- n) n))))

(defun token-number (string)
  "The number STRING, which starts as one can, writes; or false.  NIL if
that may be an error (an exponent out of range), which is Guile's reader's
to raise."
  (or (qs::parse-plain-decimal string)
      (let ((n (length string)))
	(cond ((and (not (find-if #'digit-char-p string)) (not (char-equal (char string (1- n)) #\i)))
	       qs:false)		; + - ... and the like
	      ((loop for i from 1 below n
		     thereis (and (find (char string i) "esfdl" :test #'char-equal)
				  (digit-char-p (char string (1- i)))))
	       nil)
	      (t (guile-string->number string 10))))))

(defun plain-read-1 (port)
  "The next datum of PORT, and true; or, if it isn't plain (above), NIL and
false, with nothing consumed.  The journal's lock is held."
  (declare (optimize speed))
  (block plain
    (let ((rb nil) (buf (load-time-value (make-octets 0))) (start 0) (pos 0) (end 0) (token 0)
	  (line 0) (line-start 0) (depth 0) (refillable nil) (journal **journal**) (file 0)
	  (journal-start 0) (quotes (load-time-value (vector nil nil nil nil))))
      (declare (type octets buf) (type (integer 0 #.(ash most-positive-fixnum -2)) start pos end token depth)
	       (fixnum line line-start) (simple-vector quotes)
	       (type (integer 0 #.(1- +journal-files+)) file) (fixnum journal-start))
      (labels
	  ((give-up ()
	     (setf (journal-count journal) journal-start)
	     (return-from plain (values nil nil)))
	   (more ()
	     ;; at the buffer's end: true if there was more input
	     (unless refillable (give-up))
	     (let ((shift (extend-port-buffer port start)) (rb rb))
	       (declare (type (integer 0 #.(ash most-positive-fixnum -2)) shift) (simple-vector rb))
	       (setq buf (svref rb 0) end (svref rb 2) start (- start shift) pos (- pos shift)
		     token (max 0 (- token shift)) line-start (- line-start shift))
	       (< pos end)))
	   (peek ()
	     ;; the next octet, or -1 at the end of the input
	     (if (or (< pos end) (more)) (aref buf pos) -1))
	   (newline () (incf pos) (incf line) (setq line-start pos))
	   (tab ()
	     (let ((column (- pos line-start)))
	       (incf pos)
	       (setq line-start (- pos (* 8 (1+ (floor (the (integer 0 #.+journal-columns+) column) 8)))))))
	   (skip ()
	     ;; past white space and comments: the octet after them, or -1
	     (loop
	       (let ((b (peek)))
		 (case b
		   ((32 12) (incf pos))
		   (10 (newline))
		   (9 (tab))
		   (13 (incf pos) (setq line-start pos))
		   (59 (loop
			 (let ((b (peek)))
			   (cond ((= b 10) (newline) (return))
				 ((or (< b 0) (> b 127)) (give-up))
				 (t (incf pos))))))
		   (t (return b))))))
	   (note (x line column)
	     ;; X's source properties: it was at LINE and COLUMN
	     (declare (fixnum line column))
	     (unless (and (< -1 line +journal-lines+) (< -1 column +journal-columns+)) (give-up))
	     (when (= (journal-count journal) (length (journal-objects journal)))
	       ;; (what this datum has so far is alive)
	       (make-room-in-journal journal)
	       (setq journal-start (min journal-start (journal-count journal))))
	     (let ((n (journal-count journal)))
	       (setf (svref (journal-objects journal) n) x
		     (aref (journal-places journal) n) (journal-place file line column)
		     (journal-count journal) (1+ n))
	       x))
	   (scan ()
	     ;; from TOKEN on to the next delimiter
	     (loop
	       (if (< pos end)
		   (let ((b (aref buf pos)))
		     (cond ((delimiter-octet-p b) (return))
			   ((< 32 b 128) (incf pos))
			   (t (give-up))))
		   (unless (more) (return)))))
	   (one-token () (setq token pos) (scan))
	   (number-or-symbol ()
	     (or (octets-integer buf token pos)
		 (let* ((s (octets-chars buf token pos)) (n (or (token-number s) (give-up))))
		   (if (numberp n) n (ssym s)))))
	   (sharp ()
	     ;; pos at the #
	     (incf pos)
	     (let ((b (peek)))
	       (when (and (>= b 0) (assoc (code-char b) (fluid-value *read-hash-fluid*)))
		 (give-up)))		; read-hash-extend's
	     (case (peek)
	       (40 (incf pos) (coerce (the list (elements 41)) 'simple-vector))
	       ((116 102)
		(let ((false (= (peek) 102)))
		  (one-token)
		  (unless (or (= (- pos token) 1)
			      (string= (octets-chars buf token pos) (if false "false" "true")))
		    (give-up))
		  (if false qs:false qs:true)))
	       (92 (incf pos)
		(let ((b (peek)))
		  (cond ((not (< 31 b 128)) (give-up))
			((delimiter-octet-p b) (incf pos) (code-char b))
			(t (one-token)
			   (if (= (- pos token) 1)
			       (code-char b)
			       (let ((name (octets-chars buf token pos)))
				 (cond ((string= name "space") #\Space)
				       ((string= name "newline") #\Newline)
				       ((string= name "tab") #\Tab)
				       ((string= name "nul") (code-char 0))
				       ((string= name "return") #\Return)
				       (t (give-up)))))))))
	       (t (give-up))))
	   (text ()
	     ;; pos at the "
	     (incf pos)
	     (setq token pos)
	     (let ((escapes 0))
	       (declare (fixnum escapes))
	       (loop
		 (let ((b (peek)))
		   (case b
		     (34 (return))
		     (92 (incf pos)
		      (case (peek)
			((34 92 110 116 114) (incf pos) (incf escapes))
			(t (give-up))))
		     (10 (newline))
		     (9 (tab))
		     (t (if (< 31 b 128) (incf pos) (give-up))))))
	       (let ((from token) (to pos))
		 (declare (type (integer 0 #.(ash most-positive-fixnum -2)) from to))
		 (incf pos)
		 (if (zerop escapes)
		     (octets-chars buf from to)
		     (let ((s (make-string (- to from escapes))) (j 0))
		       (declare (type (integer 0 #.(ash most-positive-fixnum -2)) j))
		       (loop while (< from to)
			     do (let ((b (aref buf from)))
				  (when (= b 92)
				    (incf from)
				    (setq b (let ((e (aref buf from)))
					      (case e (110 10) (116 9) (114 13) (t e)))))
				  (setf (schar s j) (code-char b))
				  (incf from) (incf j)))
		       s)))))
	   (quoted (i)
	     (list (svref quotes i)
		   (let ((b (skip))) (if (eql b -1) (give-up) (datum b)))))
	   (elements (close)
	     ;; a list's, past its opening parenthesis
	     (declare (fixnum close))
	     (when (> (incf depth) +read-depth+) (give-up))
	     (let* ((head (list nil)) (last head))
	       (declare (dynamic-extent head))
	       (loop
		 (let ((b (skip)))
		   (declare (fixnum b))
		   (cond ((= b close) (incf pos) (return))
			 ((or (= b 41) (= b 93) (= b -1)) (give-up))
			 ((and (= b 46) (progn (one-token) (= (- pos token) 1)))
			  (let ((b (skip)))
			    (when (eql b -1) (give-up))
			    (setf (cdr last) (datum b)))
			  (unless (eql (skip) close) (give-up))
			  (incf pos)
			  (return))
			 (t (when (= b 46) (setq pos token))
			    (let ((cell (list (datum b))))
			      (setf (cdr last) cell last cell))))))
	       (decf depth)
	       (cdr head)))
	   (datum (b)
	     ;; the datum that starts with the octet B, at pos
	     (declare (fixnum b))
	     (let ((line line) (column (- pos line-start)))
	       (case b
		 (40 (incf pos)
		  (let ((x (elements 41))) (if (or (null x) (symbolp x)) x (noted x line column))))
		 (91 (incf pos)
		  (let ((x (elements 93))) (if (or (null x) (symbolp x)) x (noted x line column))))
		 (39 (incf pos) (note (quoted 0) line column))
		 (96 (incf pos) (note (quoted 1) line column))
		 (44 (incf pos)
		  (note (if (eql (peek) 64) (progn (incf pos) (quoted 2)) (quoted 3)) line column))
		 (34 (note (text) line column))
		 (35 (noted (sharp) line column))
		 ((43 45 46 48 49 50 51 52 53 54 55 56 57)
		  (one-token)
		  (let ((x (number-or-symbol)))
		    (if (typep x '(signed-byte 62)) x (noted x line column)))) ; Guile's fixnums
		 ((41 93) (give-up))
		 (t (unless (< 32 b 128) (give-up))
		  (one-token)
		  (ssym (octets-chars buf token pos))))))
	   (noted (x line column)
	     (if (source-propertiable-p x) (note x line column) x)))
	(declare (inline peek newline tab))
	(unless (and (direct-gport-p port) (gslot port open) (eq (codec port) :utf-8)
		     (plain-read-options-p)
		     (not (assoc (load-time-value (ssym "port-read-options")) (gslot port properties))))
	  (return-from plain (values nil nil)))
	(setq rb (gslot port rbuffer) refillable (refillable-port-p port))
	(let ((rb rb))
	  (declare (simple-vector rb))
	  (when (= (the fixnum (svref rb 1)) (the fixnum (svref rb 2)))
	    (unless (and refillable (fill-input port)) (return-from plain (values nil nil))))
	  (setq buf (svref rb 0) start (svref rb 1) pos start end (svref rb 2))
	  (unless (gslot port bom-state)
	    ;; at the stream's start: no byte-order mark, as PORT-READ-CHAR
	    (when (= (aref buf pos) #xef) (return-from plain (values nil nil)))
	    (setf (port-bom-state port) :done))
	  (let ((position (svref rb 4)))
	    (declare (cons position))
	    (unless (and (typep (car position) '(integer 0 #.(1- +journal-lines+)))
			 (typep (cdr position) '(integer 0 #.(1- +journal-columns+))))
	      (return-from plain (values nil nil)))
	    (setq line (car position) line-start (- pos (the fixnum (cdr position)))))
	  (unless (svref quotes 0)
	    (setf (svref quotes 1) (ssym "quasiquote") (svref quotes 2) (ssym "unquote-splicing")
		  (svref quotes 3) (ssym "unquote") (svref quotes 0) (ssym "quote")))
	  (setq file (journal-file (gslot port filename)) journal-start (journal-count journal))
	  (let* ((b (skip)) (x (if (eql b -1) (give-up) (datum b))) (position (svref rb 4)))
	    (declare (cons position))
	    (setf (svref rb 1) pos (car position) line (cdr position) (- pos line-start))
	    (values x t)))))))

(defun plain-read (port)
  (with-journal-lock () (plain-read-1 port)))

(defun install-plain-read ()
  "Make boot-9's READ try PLAIN-READ first."
  (let* ((variable (obarray-variable (ssym "read"))) (read (gvariable-value variable)))
    (declare (function read))
    (setf (gvariable-value variable)
	  (lambda (&optional (port nil given))
	    (if given
		(multiple-value-bind (x plain) (plain-read port)
		  (if plain x (funcall read port)))
		(funcall read))))))
