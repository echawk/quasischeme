; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME; -*-

;;;; Characters to and from ports, one at a time
;;;;
;;;; READ-CHAR and WRITE-CHAR find out what kind of stream they have, and
;;;; then call its method.  For one of SBCL's own streams (a file's, a
;;;; string's) these take the character from its buffer, or put it there,
;;;; at once.  Any other, and any the buffer doesn't settle (it's empty or
;;;; full, or the stream closed), goes through the standard functions.

(in-package "QUASISCHEME")

(deftype wide-string () '(simple-array character (*)))

(defmacro fast-strings (&body body)
  `(locally (declare (optimize (speed 3) (safety 1) (debug 0) (compilation-speed 0))
		     #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))
     ,@body))

#+sbcl
(defmacro %utf-8-file-method ()
  "The method that writes a character to a buffered file in UTF-8, or NIL if
this SBCL calls it something else."
  (let ((name (find-symbol "OUTPUT-CHAR-UTF-8/LF-FULL-BUFFERED" "SB-IMPL")))
    (if (and name (fboundp name)) `(load-time-value #',name t) nil)))

(declaim (inline put-char put-string take-char look-at-char))
(defun put-char (c port)
  #+sbcl
  (if (and (sb-impl::ansi-stream-p port) (characterp c))
      (let ((cout (sb-kernel::ansi-stream-cout port)))
	;; a file's: ASCII into its buffer, as that method does it
	(when (and (eq cout (%utf-8-file-method)) (< (char-code c) 128))
	  (let* ((port (sb-ext:truly-the sb-sys:fd-stream port))
		 (buffer (sb-impl::fd-stream-obuf port))
		 (column (sb-impl::fd-stream-output-column port)))
	    (when (and buffer (typep column 'fixnum))
	      (let ((tail (sb-impl::buffer-tail buffer)))
		(when (< (+ tail 4) (sb-impl::buffer-length buffer))
		  (setf (sb-sys:sap-ref-8 (sb-impl::buffer-sap buffer) tail) (char-code c)
			(sb-impl::buffer-tail buffer) (1+ tail)
			(sb-impl::fd-stream-output-column port) (if (char= c #\Newline) 0 (1+ column)))
		  (return-from put-char c))))))
	;; a string's: ASCII into its buffer, if there's room and it's open
	(if (and (typep port 'sb-impl::string-output-stream)
		 (< (char-code c) 128)
		 (not (eq cout (load-time-value #'sb-impl::closed-flame))))
	    (let ((buffer (sb-impl::string-output-stream-buffer port))
		  (i (sb-impl::string-output-stream-pointer port)))
	      (if (and (typep buffer 'wide-string) (< i (length buffer)))
		  (progn (setf (schar buffer i) c
			       (sb-impl::string-output-stream-pointer port) (1+ i))
			 (incf (sb-impl::string-output-stream-index port)))
		  (funcall cout port c)))
	    (funcall cout port c)))
      (write-char c port))
  #-sbcl (write-char c port))

(defun put-string (s port start end)
  "Write S's characters from START to END, in its bounds, to PORT."
  #+sbcl (if (and (sb-impl::ansi-stream-p port) (typep s 'wide-string))
	     (funcall (sb-kernel::ansi-stream-sout port) port s start end)
	     (write-string s port :start start :end end))
  #-sbcl (write-string s port :start start :end end))

#+sbcl (declaim (inline open-string-port-string))
#+sbcl
(defun open-string-port-string (port)
  "The string PORT reads, if it's an open string port over one of
characters, else NIL."
  (and (typep port 'sb-impl::string-input-stream)
       (not (eq (sb-kernel::ansi-stream-in port) (load-time-value #'sb-impl::closed-flame)))
       (let ((string (sb-impl::string-input-stream-string port)))
	 (and (typep string 'wide-string) string))))

(defun take-char (port eof)
  #+sbcl
  (if (sb-impl::ansi-stream-p port)
      (let ((buffer (sb-impl::ansi-stream-cin-buffer port)))
	(if buffer
	    (let ((i (sb-kernel::ansi-stream-in-index port)))
	      (if (< i (length buffer))
		  (progn (setf (sb-kernel::ansi-stream-in-index port) (1+ i))
			 (aref buffer i))
		  (read-char port nil eof)))
	    (let ((string (open-string-port-string port)))
	      (if (and string
		       (< (sb-impl::string-input-stream-index port)
			  (sb-impl::string-input-stream-limit port)))
		  (let ((i (sb-impl::string-input-stream-index port)))
		    (setf (sb-impl::string-input-stream-index port) (1+ i))
		    (schar string i))
		  (values (funcall (sb-kernel::ansi-stream-in port) port nil eof))))))
      (read-char port nil eof))
  #-sbcl (read-char port nil eof))

(defun look-at-char (port eof)
  #+sbcl
  (if (sb-impl::ansi-stream-p port)
      (let ((buffer (sb-impl::ansi-stream-cin-buffer port)))
	(if buffer
	    (let ((i (sb-kernel::ansi-stream-in-index port)))
	      (if (< i (length buffer))
		  (aref buffer i)
		  (peek-char nil port nil eof)))
	    (let ((string (open-string-port-string port)))
	      (if (and string
		       (< (sb-impl::string-input-stream-index port)
			  (sb-impl::string-input-stream-limit port)))
		  (schar string (sb-impl::string-input-stream-index port))
		  (peek-char nil port nil eof)))))
      (peek-char nil port nil eof))
  #-sbcl (peek-char nil port nil eof))
