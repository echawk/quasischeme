;;; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-REPL -*-

;;;; The REPL every mode shares.  A language (DEFINE-LANGUAGE, in
;;;; languages.lisp) says how to read, evaluate and print, and what's
;;;; bound for completion and ,describe; the REPL adds the line editor
;;;; (editor.lisp) at a terminal, meta-commands after a comma (,help
;;;; lists them, with the names Guile's REPL uses), backtraces of the
;;;; last error, and ,language to move between modes.  Without a
;;;; terminal it reads lines, prompting as before.

(in-package "QUASISCHEME-REPL")

(defstruct (language (:constructor %make-language))
  name					; a keyword: :r7rs, :chez, ...
  (title "")				; for the banner and ,language
  prompt				; a string or a function of no arguments
  eval					; a function of one form, returning its values
  read-forms				; a function of a string, returning its forms
  (write #'default-write)		; a function of a value and a stream
  writer				; a function of no arguments: a procedure the program set to show values, or NIL
  names					; a function of no arguments: the names bound at top level
  describe				; a function of a name (string) and a stream
  expand				; a function of a form, returning its expansion
  error-text				; a function of a condition, returning its message
  load					; a function of a path
  cell					; a function of a name: the Lisp symbol holding its value, or NIL
  run					; if a function, the language has a REPL of its own
  translate				; a function of a form: the Lisp forms it compiles to
  (unspecified-p (constantly nil)))	; a function: is a value not worth printing?

(defvar *languages* '() "The languages ,language knows, in order.")

(defmacro define-language (name &rest keys)
  "Define (or redefine) language NAME, a keyword, by MAKE-LANGUAGE's keys."
  `(register-language (%make-language :name ,name ,@keys)))

(defun register-language (language)
  (setf *languages*
	(append (remove (language-name language) *languages* :key #'language-name)
		(list language)))
  language)

(defun make-language (&rest keys) (apply #'%make-language keys))

(defun find-language (name)
  (find (intern (string-upcase (string name)) :keyword) *languages* :key #'language-name))

(defun default-write (value stream)
  (funcall qs:*scheme-write* value stream))

;;; ------------------------------------------------------------------
;;; State

(defvar *language* nil "The language the REPL is running.")
(defvar *histories* (make-hash-table) "Each language's input history.")
(defvar *values* '() "The values printed, newest first: ($n . value).")
(defvar *value-count* 0)
(defvar *last-backtrace* nil "The backtrace of the last error, as text.")
(defvar *last-error* nil)
(defvar *interactive* nil "Is the line editor in use?")
(defvar *quiet* nil "No prompts when the line editor isn't in use (Chez's --quiet).")
(defvar *quit* nil "Set by ,quit: the tag to throw to.")

(defun history-for (language)
  (or (gethash (language-name language) *histories*)
      (setf (gethash (language-name language) *histories*)
	    (if *interactive* (load-history (language-name language)) (make-instance 'history)))))

(defun prompt-string (language)
  (let ((p (language-prompt language)))
    (if (functionp p) (funcall p) p)))

;;; ------------------------------------------------------------------
;;; Output

(defun out () *standard-output*)

(defun say (control &rest args)
  (fresh-line (out))
  (apply #'format (out) control args)
  (fresh-line (out))
  (finish-output (out)))

(defun colored (text &rest style)
  (if (and *interactive* (option :color))
      (concatenate 'string (apply #'sgr style) text (sgr :reset))
      text))

(defun value-text (value)
  (with-output-to-string (s) (funcall (language-write *language*) value s)))

(defun show-value (value)
  (let ((text (value-text value)))
    (push (cons (incf *value-count*) value) *values*)
    (when (> (length *values*) 100) (setf *values* (subseq *values* 0 100)))
    (when (and *interactive* (option :color))
      (setq text (highlight text)))
    (if (option :print-numbered)
	(format (out) "~A ~A~%" (colored (format nil "$~D =" *value-count*) :gray) text)
	(format (out) "~A~%" text))))

(defun show-values (values)
  (let ((writer (and (language-writer *language*) (funcall (language-writer *language*)))))
    (dolist (v values)
      (cond (writer (qsx::call-with-continuation-base (lambda () (funcall writer v))))
	    ((not (funcall (language-unspecified-p *language*) v)) (show-value v)))))
  (finish-output (out)))

(defun show-error (e)
  (let ((text (handler-case (if (language-error-text *language*)
				(funcall (language-error-text *language*) e)
				(princ-to-string e))
		(error () (format nil "~A" (type-of e))))))
    (fresh-line (out))
    (if (and (not *interactive*) (eq (language-name *language*) :chez))
	;; as Chez's, reading a script from its standard input
	(progn (finish-output (out)) (format *error-output* "~A~%" text) (finish-output *error-output*))
	(format (out) "~A ~A~%" (colored ";; Error:" :bright-red :bold) (colored text :red)))
    (when *interactive*
      (format (out) "~A~%" (colored ";; ,bt shows the backtrace" :gray)))
    (finish-output (out))))

;;; ------------------------------------------------------------------
;;; psyntax's names

(defun source-name (symbol)
  (and (symbolp symbol) (get symbol :source-name)))

(defun readable-datum (x)
  "X, an expansion, with psyntax's generated names replaced by the names
in the source they stand for (made distinct with .1, .2 ...)."
  (let ((names (make-hash-table :test 'eq)) (used (make-hash-table :test 'equal)))
    (labels ((rename (sym)
	       (or (gethash sym names)
		   (setf (gethash sym names)
			 (let* ((base (source-name sym))
				(n (incf (gethash base used 0))))
			   (qs:intern-scheme-symbol (if (= n 1) base (format nil "~A.~D" base (1- n))))))))
	     (walk (x seen)
	       (cond ((and (symbolp x) (source-name x)) (rename x))
		     ((and (consp x) (not (gethash x seen)))
		      (setf (gethash x seen) t)
		      (cons (walk (car x) seen) (walk (cdr x) seen)))
		     ((and (simple-vector-p x) (not (stringp x)))
		      (map 'vector (lambda (e) (walk e seen)) x))
		     (t x))))
      (walk x (make-hash-table :test 'eq)))))

(defun readable-text (text)
  "TEXT (a backtrace) with psyntax's generated names, |g$...$N|, as
their source names, and the Scheme package prefixes left out."
  (let ((out (make-string-output-stream)) (i 0) (n (length text)))
    (loop while (< i n)
	  do (let ((start (search "g$" text :start2 i)))
	       (if (null start)
		   (progn (write-string text out :start i) (setq i n))
		   (let* ((end (or (position-if-not (lambda (c) (or (alphanumericp c) (char= c #\$)))
						    text :start (+ start 2))
				   n))
			  (sym (find-symbol (subseq text start end) "SCHEME"))
			  (name (source-name sym)))
		     (write-string text out :start i :end start)
		     (write-string (or name (subseq text start end)) out)
		     (setq i end)))))
    (let ((s (get-output-stream-string out)))
      (dolist (prefix '("|LIBRARY psyntax host|::" "SCHEME::") s)
	(loop for p = (search prefix s) while p
	      do (setq s (concatenate 'string (subseq s 0 p) (subseq s (+ p (length prefix))))))))))

;;; ------------------------------------------------------------------
;;; Evaluating

(defun capture-backtrace ()
  (with-output-to-string (s)
    #+sbcl (ignore-errors (sb-debug:print-backtrace :count 60 :stream s))
    #-sbcl (format s "(no backtrace on this Lisp)")))

(defvar *last-frames* '()
  "The frames of the last error, innermost first: (name . arguments) each,
as SBCL's debugger has them.")

(defun capture-frames ()
  #+sbcl (let ((frames '()))
	   (ignore-errors
	    (sb-debug:map-backtrace
	     (lambda (frame)
	       (multiple-value-bind (name args) (ignore-errors (sb-debug::frame-call frame))
		 (push (cons name (if (listp args) args '())) frames)))
	     :count 100))
	   (nreverse frames))
  #-sbcl '())

;;; A frame as a Scheme call.  psyntax names a procedure by a gensym,
;;; |g$...$N|, whose source name is on its plist; the continuation
;;; transformation makes some procedures state machines, |%machineg$...$N|,
;;; whose first arguments are the machine's own (MACHINE-OWN-ARGUMENTS); a lambda shared
;;; by shape (psyntax.lisp, CANONICAL-LAMBDA) has %%SHARED-V parameters
;;; and no name.  Host procedures (car, vector-ref) are Lisp functions
;;; of the Scheme packages.

(defparameter *scheme-frame-packages*
  '("REVISED^4-SCHEME" "LIBRARY psyntax host")
  "Packages whose functions are Scheme procedures (the host's).")

(defun frame-procedure (name)
  "The Scheme name of the procedure a frame named NAME runs (a string),
and how many of its arguments to leave out; or NIL for a frame of Lisp's."
  (labels ((scheme-symbol-p (s)
	     (and (symbolp s) s (eq (symbol-package s) (find-package "SCHEME"))))
	   (of-symbol (s)
	     (let ((source (or (source-name s)
			       ;; a copy of psyntax's symbol (the compiler's)
			       (and (scheme-symbol-p s)
				    (source-name (find-symbol (symbol-name s) "SCHEME"))))))
	       (cond (source (values (string source) 0))
		     ((qsx::machine-name-p s)
		      ;; %machine[*][+n+]g$...$N[|name]: its procedure's name after the |
		      (values (or (qsx::machine-procedure-name s) "#<procedure>")
			      (if (qsx::machine-rest-p s)
				  (cons :rest (qsx::machine-own-arguments s))
				  (qsx::machine-own-arguments s))))
		     ((scheme-symbol-p s) (values (qs:scheme-symbol-name s) 0))
		     ((and (symbolp s) (symbol-package s)
			   (member (package-name (symbol-package s)) *scheme-frame-packages* :test #'string=))
		      (values (string-left-trim "." (string-downcase (symbol-name s))) 0))
		     ((and (symbolp s) (eq (symbol-package s) (find-package "QS"))
			   (eql 0 (search "SCHEME" (symbol-name s))))
		      ;; SCHEME+, SCHEME-QUOTIENT: + and quotient
		      (values (string-left-trim "-" (string-downcase (subseq (symbol-name s) 6))) 0))))))
    (cond ((symbolp name) (of-symbol name))
	  ;; code compiled for a top-level form, its loops and lambdas inline
	  ((equal name "top level form") (values "<top level>" most-positive-fixnum))
	  ((not (consp name)) nil)
	  ((member (car name) '(labels flet #+sbcl sb-int:named-lambda)) (of-symbol (second name)))
	  ((eq (car name) :racket) (values (string (second name)) 0))
	  ((and (eq (car name) 'lambda) (consp (cdr name))
		(let ((params (second name)))
		  (loop for p = params then (cdr p)
			thereis (if (consp p) (scheme-symbol-p (car p)) (scheme-symbol-p p))
			while (consp p))))
	   (values "#<procedure>" 0)))))

(defun scheme-frames (frames)
  "FRAMES (CAPTURE-FRAMES) from the one that signalled to the REPL's,
those of Scheme procedures, as (name . arguments)."
  (let* ((signal (position-if (lambda (f)
				(let ((n (car f)))
				  (and (symbolp n)
				       (member (symbol-name n) '("%SIGNAL" "ERROR" "CERROR" "INTERNAL-ERROR")
					       :test #'string=))))
			      frames :from-end t
				     :end (or (position-if #'repl-frame-p frames) (length frames))))
	 (frames (subseq frames (if signal (1+ signal) 0)
			 (or (position-if #'repl-frame-p frames) (length frames)))))
    (loop for (name . args) in frames
	  for (procedure skip) = (multiple-value-list (frame-procedure name))
	  when procedure
	    collect (cons procedure
			  (cond ((not (listp args)) '())
				;; a machine's rest list, spread as it was passed
				((and (consp skip) (eq (car skip) :rest))
				 (let ((args (nthcdr (cdr skip) args)))
				   (if (and args (listp (car (last args))))
				       (append (butlast args) (car (last args)))
				       args)))
				(t (nthcdr (min skip (length args)) args)))))))

(defun repl-frame-p (frame)
  "Is FRAME one of the REPL's or the evaluator's, below the program's?"
  (let ((n (car frame)))
    (and (symbolp n) (symbol-package n)
	 (or (string= (package-name (symbol-package n)) "QUASISCHEME-REPL")
	     (member (symbol-name n) '("EVAL-TOP-LEVEL" "EVAL-AT-REPL" "CALL-WITHOUT-EXPANDER-LOCK")
		     :test #'string=))
	 t)))

(defun frame-text (frame)
  "FRAME, (name . arguments), as a call, written in the current language."
  (with-output-to-string (s)
    (write-char #\( s)
    (write-string (car frame) s)
    (dolist (a (cdr frame))
      (write-char #\Space s)
      (if #+sbcl (typep a 'sb-debug::unprintable-object) #-sbcl nil
	  (write-string "_" s)
	  (write-string (handler-case (value-text a) (error () "#<?>")) s)))
    (write-char #\) s)))

(defmacro with-repl-errors ((&key) &body body)
  "Run BODY; an error or an interrupt is reported, its backtrace kept
for ,bt, and NIL returned."
  `(call-with-repl-errors (lambda () ,@body)))

(defun call-with-repl-errors (thunk)
  (block nil
    (handler-bind
	((serious-condition
	   (lambda (e)
	     (when #+sbcl (typep e 'sb-sys:interactive-interrupt) #-sbcl nil
	       (fresh-line (out))
	       (format (out) "~A~%" (colored ";; Interrupted" :yellow))
	       (return nil))
	     (unless (typep e 'storage-condition)
	       (setq *last-backtrace* (capture-backtrace)
		     *last-frames* (capture-frames)))
	     (setq *last-error* e)
	     (show-error e)
	     (return nil))))
      (funcall thunk))))

(defun eval-text (text)
  "Read TEXT's forms in the current language and evaluate each,
printing the values; stop at the first error."
  (let ((forms (with-repl-errors () (list (funcall (language-read-forms *language*) text)))))
    (when forms
      (dolist (form (car forms))
	(let ((values (with-repl-errors ()
			(list (multiple-value-list (funcall (language-eval *language*) form))))))
	  (if values
	      (progn (note-definitions form) (show-values (car values)))
	      (return)))))))

;;; The definitions made at the REPL's top level, or by a file loaded
;;; there, by language and name: what ,lisp shows the Lisp of.

(defvar *definitions* (make-hash-table :test 'equal)
  "(language-name . name) -> the form that defined name.")

(defun definition-name (form)
  "The name FORM, (define name ...) or (define (name . args) ...), defines,
a string; or NIL."
  (and (consp form) (symbolp (car form))
       (string-equal (symbol-name (car form)) "define")
       (consp (cdr form))
       (let ((target (cadr form)))
	 (loop while (consp target) do (setq target (car target)))
	 (and (symbolp target) target (qs:scheme-symbol-name target)))))

(defun note-definitions (form &optional (language *language*))
  (let ((name (definition-name form)))
    (when name
      (setf (gethash (cons (language-name language) name) *definitions*) form))
    (when (and (consp form) (symbolp (car form)) (string-equal (symbol-name (car form)) "begin"))
      (dolist (f (cdr form)) (when (consp f) (note-definitions f language))))))

(defun recorded-definition (name &optional (language *language*))
  (values (gethash (cons (language-name language) name) *definitions*)))

;;; ------------------------------------------------------------------
;;; Meta-commands

(defstruct command names args doc function)

(defvar *commands* '())

(defmacro define-command ((name &rest aliases) lambda-list doc &body body)
  "A meta-command ,NAME (or ,ALIAS).  LAMBDA-LIST is () for none, (FORM)
for one form read from the rest of the line in the current language, or
(TEXT) for the rest of the line as a string."
  `(register-command
    (make-command :names ',(mapcar (lambda (n) (string-downcase (string n))) (cons name aliases))
		  :args ',(cond ((null lambda-list) nil)
				((string= (string (car lambda-list)) "FORM") 'form)
				(t 'text))
		  :doc ,doc
		  :function (lambda ,lambda-list ,@body))))

(defun register-command (command)
  (setf *commands*
	(append (remove (car (command-names command)) *commands*
			:key (lambda (c) (car (command-names c))) :test #'string-equal)
		(list command))))

(defun find-command (name)
  (find-if (lambda (c) (member name (command-names c) :test #'string-equal)) *commands*))

(defun split-command (text)
  "\",name rest...\" as the name and the rest."
  (let* ((s (string-left-trim " " (subseq text 1)))
	 (end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline))) s) (length s))))
    (values (subseq s 0 end) (string-trim '(#\Space #\Tab #\Newline) (subseq s end)))))

(defun run-command (text)
  (multiple-value-bind (name rest) (split-command text)
    (let ((command (find-command name)))
      (cond ((null command)
	     (say "Unknown command ,~A; ,help lists them." name))
	    (t
	     (with-repl-errors ()
	       (let ((arg (case (command-args command)
			    ((nil) nil)
			    (form (let ((forms (funcall (language-read-forms *language*) rest)))
				    (if forms (car forms) (error "~A needs an expression" name))))
			    (t rest))))
		 (if (command-args command)
		     (funcall (command-function command) arg)
		     (funcall (command-function command))))))))))

(defun command-p (text)
  "Is TEXT a meta-command: a comma, then a letter?"
  (let ((s (string-left-trim '(#\Space #\Tab #\Newline) text)))
    (and (> (length s) 1) (char= (char s 0) #\,) (alpha-char-p (char s 1))
	 (find-command (split-command s)))))

;;; ------------------------------------------------------------------
;;; The loop

(defun completions (prefix)
  "The names bound in the current language, and the commands after a
comma, beginning with PREFIX."
  (let ((names (if (and (> (length prefix) 0) (char= (char prefix 0) #\,))
		   (loop for c in *commands*
			 append (mapcar (lambda (n) (format nil ",~A" n)) (command-names c)))
		   (and (language-names *language*)
			(ignore-errors (funcall (language-names *language*)))))))
    (remove-if-not (lambda (n) (and (>= (length n) (length prefix))
				    (string= prefix n :end2 (length prefix))))
		   names)))

(defun read-text (language)
  "The next input: a string, or :EOF."
  (let ((prompt (prompt-string language)))
    (if *interactive*
	(loop
	  (let ((text (read-input (colored prompt :bold :green)
				  :history (history-for language)
				  :completer #'completions
				  :complete-p (lambda (s) (or (command-p s) (input-complete-p s))))))
	    (unless (eq text :interrupt) (return text))))
	(progn
	  (unless *quiet* (format (out) "~A" prompt))
	  (finish-output (out))
	  ;; lines until the input is complete
	  (let ((text nil))
	    (loop
	      (let ((line (read-line *standard-input* nil nil)))
		(cond ((null line) (return (or text :eof)))
		      (t (setq text (if text (format nil "~A~%~A" text line) line))
			 (when (or (command-p text) (input-complete-p text))
			   (return text)))))))))))

(defun run-language (language)
  "Run LANGUAGE's REPL until ,quit, end of file, or a switch to another
language (which is then returned)."
  (let ((*language* language))
    (catch 'switch
      (loop
	(let ((text (read-text language)))
	  (cond ((eq text :eof) (return nil))
		((blank-input-p text))
		((command-p text) (run-command text))
		(t (eval-text text))))))))

(defun run-repl (language &key banner)
  "Run the REPL in LANGUAGE (a language or its name), moving to others
as ,language asks, until ,quit or end of file."
  (let ((*interactive* (interactive-p))
	(language (if (language-p language) language (find-language language))))
    (when banner (say "~A" banner))
    (when *interactive*
      (say "~A" (colored "Enter ,help for help." :gray)))
    (catch 'quit
      (loop
	(let ((next (if (language-run language)
			(funcall (language-run language))
			(run-language language))))
	  (if (language-p next)
	      (progn (setq language next)
		     (say "~A" (colored (format nil ";; ~A" (language-title next)) :gray)))
	      (return)))))
    (values)))
