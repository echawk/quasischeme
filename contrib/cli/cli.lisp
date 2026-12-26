; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-CLI -*-

;;;; quasischeme: a Scheme you can run from the shell
;;;;
;;;;   quasischeme [option ...] [file [argument ...]]
;;;;
;;;; With a file, runs it as a program (and exits with its EXIT status,
;;;; or 0); with no file and no -e/-p, starts a REPL.  See USAGE below.
;;;;
;;;; Built as an executable with ASDF's PROGRAM-OP (contrib/cli/Makefile:
;;;; `make', or `make LISP=ccl'); everything -- the translator, psyntax,
;;;; the R6RS and R7RS libraries -- is loaded and initialized when the
;;;; image is built, so startup is immediate.

(defpackage "QUASISCHEME-CLI"
  (:use "COMMON-LISP")
  (:export "MAIN"))

(in-package "QUASISCHEME-CLI")

(defparameter *version*
  ;; "1.0", from the translator's "Quasischeme 1.0" (src/version.scm)
  (let ((v (uiop:symbol-call "SCHEME-TRANSLATOR" "TRANSLATOR-VERSION")))
    (subseq v (1+ (position #\Space v :from-end t)))))

(defparameter *build-git-commit*
  (let ((root (qs::installation-directory)))
    (or (and (probe-file (merge-pathnames ".git" root))
             (ignore-errors
               (string-right-trim '(#\Newline #\Return)
                 (uiop:run-program '("git" "rev-parse" "--verify" "HEAD")
                                   :directory root :output :string :error-output nil))))
        "unknown"))
  "Git revision of the checkout the executable was built from.")

(defparameter *usage* "Usage: quasischeme [option ...] [file [argument ...]]

  --r7rs           R7RS-small (the default)
  --r6rs           R6RS, expanded by psyntax
  --r5rs           R5RS: (scheme r5rs), with a case-folding reader
  --r4rs, --ieee, --r3rs, --r2rs, --rrs
                   the older reports, each with exactly its names: R4RS,
                   IEEE 1178-1990, R3RS, R2RS, the 1978 Revised Report
                   (docs/reports.md)
  --chez [CHEZ-OPTION ...]
                   Chez Scheme (docs/chez.md): the rest of the command
                   line is Chez's (scheme --help): files loaded at a top
                   level with (chezscheme)'s bindings, then its REPL;
                   --script FILE ARG ... and --program FILE ARG ...
                   Run as scheme, chez or petite (or scheme-script), this
                   program is --chez
  --guile [GUILE-OPTION ...]
                   GNU Guile (docs/guile.md): the rest is Guile's command
                   line (guile --help), parsed by Guile's own (ice-9
                   command-line): FILE, -c, -l, -e, -L, -s, ...; its
                   modules are loaded from a Guile installation.  Run as
                   guile, this program is --guile
  --racket[=STRATEGY] [RACKET-OPTION ...]
                   Racket (docs/racket.md): the rest is racket's command
                   line (racket -h): FILE ARG ..., -e, -t, -l, -i, -I
                   typed/racket, ...  STRATEGY is linklet (our linklet
                   compiler, the default), cs (Racket CS's own layers; not
                   working yet) or hybrid; or set
                   QUASISCHEME_RACKET_STRATEGY.  Run as racket, this
                   program is --racket
                   Quasischeme's own options go before these three.
  -e, --eval EXPR  evaluate EXPR (Scheme text); may be repeated
  -p, --print EXPR evaluate EXPR and write its value
  -L, --library-path DIR
                   look for libraries in DIR too (foo/bar.sld etc.
                   for (foo bar)); may be repeated
  --akku           look for libraries in the Akku project's .akku/lib
                   (in the current directory or the nearest one above)
  --linklets FILE  with --racket, run FILE's linklet forms, the linklet
                   compiler's test harness (docs/racket.md), not Racket
  -l, --lisp-system SYSTEM
                   load the Common Lisp system SYSTEM (with ASDF, or
                   Quicklisp if loaded) first; may be repeated
  --quicklisp      load Quicklisp (~/quicklisp/setup.lisp), so that
                   importing (cl <package>) can fetch missing systems
  --no-userinit    don't load the Lisp's init file (~/.sbclrc for SBCL)
  --continuations=escape
                   compile with escape-only continuations (a
                   continuation can't be called after its call/cc has
                   returned), which is a little faster in code that
                   calls unknown procedures in loops; the default,
                   --continuations=full, makes them re-entrant
  --precompile-srfi
                   expand and compile every bundled SRFI library into
                   the library cache (~/.cache/quasischeme/libraries),
                   for the continuation mode given before it, so that
                   later programs load them compiled
  --precompile DIR likewise for the libraries (.sld files) under DIR
  -i, --interactive
                   start a REPL after running the file or expressions
  --lisp           start the Lisp's own REPL instead, with all of
                   Quasischeme loaded: an inferior Lisp for SLIME or
                   SLY (contrib/emacs/quasischeme.el)
  --compile FILE   instead of running FILE, make it an executable (named
                   FILE without its extension, or by -o), in the mode
                   given: the libraries and the program are compiled
                   into it, and it takes its own arguments
                   (docs/executables.md)
  --emit-lisp FILE instead of running FILE, write the Common Lisp it
                   compiles to (to standard output, or to OUT given by
                   -o), as --compile compiles it: after expansion, the
                   optimizer and the continuation transformation
  -o, --output OUT the executable's file name, for --compile
  -D FEATURE       a cond-expand feature, for --compile
  --version        print the version and exit
  -V               print the version and more as SRFI 176's alist
  -h, --help       print this and exit
  --               end of options: the next argument is the file

QUASISCHEME_LIBRARY_PATH, a list of directories separated by colons,
is searched before the -L directories.  QUASISCHEME_THREAD_STACK_SIZE
is the control stack of each thread a program makes, in megabytes
(default 32; the main thread's is 256).  QUASISCHEME_NURSERY, in
kilobytes, is how much is allocated between collections (for testing).

The Lisp's init file (~/.sbclrc for SBCL) is loaded first, as the Lisp
itself would, so it can set up Quicklisp dists such as Ultralisp, ASDF's
search paths, and so on.

With a FILE, it is run as a program: for R6RS/R7RS, any (library ...) /
(define-library ...) forms are installed and the (import ...) program
after them is run; for R5RS the file is loaded.  (command-line) is
(FILE ARGUMENT ...).  Without a file or -e/-p, the REPL starts.
In the REPL, ,help lists the commands and ,q quits.

Scheme code can use Common Lisp packages as libraries:
  (import (prefix (cl common-lisp) cl:) (quasischeme lisp))
A (cl <package>) whose package isn't loaded loads the system of that
name first (see -l and --quicklisp; docs/interop.md).
")

(defvar *standard* :r7rs)
(defvar *compile-file* nil "--compile: the program to make an executable of.")
(defvar *compile-output* nil "-o: the executable's file name.")
(defvar *emit-lisp-file* nil "--emit-lisp: the program whose Lisp to write.")
(defvar *emit-lisp* nil "While --emit-lisp compiles: the stream COMPILE-THUNK writes each form to.")
(defvar *precompile-failed* nil "Did a library fail to precompile?")
(defvar *script* nil "Running as one of SRFI 22's script interpreters?")

(defun evaluate-string (text)
  "-e and -p: TEXT's forms, one by one, as at the REPL (so an import or a
definition holds for the next -e too); the last one's values."
  (ecase *standard*
    (:r7rs (quasischeme-api::r7rs-repl-eval (quasischeme-api:read-scheme-forms text)))
    (:r6rs (quasischeme-api::r6rs-repl-eval (quasischeme-api:read-scheme-forms text)))
    (:r5rs (r5rs:eval text))
    ((:r4rs :ieee :r3rs :r2rs :rrs)
     (quasischeme-api::ensure-psyntax)
     (let ((values (list qs:unspecific)) (qs:*fold-case* t))
       (dolist (form (quasischeme-api:read-scheme-forms text) (values-list values))
	 (setq values (multiple-value-list (qs-r7rs::eval-at-report-top-level *standard* form))))))
    (:guile (qsg:eval-string text))
    (:racket (qsr:eval-string text))
    (:chez (quasischeme-api::ensure-psyntax)
	   (let ((values (list qs:unspecific)))
	     (dolist (form (quasischeme-api:read-scheme-forms text) (values-list values))
	       (setq values (multiple-value-list (qs-r7rs::eval-at-chez-top-level form))))))))

(defun run-file (path)
  (ecase *standard*
    (:r7rs (r7rs:load path))
    (:r6rs (r6rs:load path))
    (:r5rs (r5rs:load path))
    ((:r4rs :ieee :r3rs :r2rs :rrs)
     (quasischeme-api::ensure-psyntax)
     (qs-r7rs::load-file-at-report-top-level *standard* path))
    (:guile (qsg:load-file path))
    (:racket (qsr:load-file path))
    (:chez (quasischeme-api::ensure-psyntax)
	   (qs-r7rs::load-file-at-chez-top-level path))))

(defun program-with-main (forms args)
  "FORMS, an R6RS or R7RS program after any libraries, with (main ARGS)
after its body, and what that needs imported, under a prefix."
  (let* ((libraries (loop while (or (qsl:keyword-head-p (car forms) "library")
				    (qsl:keyword-head-p (car forms) "define-library"))
			  collect (pop forms)))
	 (s (lambda (name) (qs:intern-scheme-symbol name)))
	 (q (funcall s "%srfi-22:quote")))
    (unless (qsl:keyword-head-p (car forms) "import")
      (die "~A: not a program" (car qs-r7rs:*command-line*)))
    (append libraries
	    (list (append (car forms)
			  (list (list (funcall s "prefix")
				      (list (funcall s "only") (list (funcall s "rnrs") (funcall s "base"))
					    (funcall s "quote"))
				      (funcall s "%srfi-22:")))))
	    (cdr forms)
	    (list (list (funcall s "main") (list q args))))))

(defun run-script (file)
  "SRFI 22: run FILE, then call its main with the command line; main's
value, if an exit status, is the process's.  Its script prelude is
skipped when FILE is read."
  (when (eq *standard* :chez)
    ;; Chez's scheme-script: the script at the top level, no main
    (run-file file)
    (finish-output)
    (uiop:quit 0))
  (let* ((args (copy-list qs-r7rs:*command-line*))
	 (status
	   (ecase *standard*
	     (:r5rs (r5rs:load file)
		    (r5rs:eval (format nil "(main '~A)" (quasischeme-api:write-to-string args))))
	     ((:r4rs :ieee :r3rs :r2rs :rrs)
	      (run-file file)
	      (evaluate-string (format nil "(main '~A)" (quasischeme-api:write-to-string args))))
	     (:r7rs (quasischeme-api::ensure-psyntax)
		    (let ((qs-r7rs::*include-directory*
			    (make-pathname :name nil :type nil :defaults (pathname file))))
		      (qs-r7rs::eval-forms (program-with-main (qs-r7rs::read-forms file) args))))
	     (:r6rs (quasischeme-api::ensure-psyntax)
		    (qsx:eval-forms (program-with-main (qsx::read-file-forms file) args))))))
    (finish-output)
    (if (and (integerp status) (<= 0 status 255))
	(uiop:quit status)
	(progn
	  (format *error-output* "~&quasischeme: main returned ~A, not an exit status~%"
		  (quasischeme-api:write-to-string status))
	  (finish-output *error-output*)
	  (uiop:quit 70)))))

;;; SRFI 22's script interpreters: this program, run as one of these
;;; names (a link to it, say), is FILE ARG ... and calls FILE's main.
(defparameter *script-interpreters*
  '(("scheme-r4rs" . :r4rs) ("scheme-r5rs" . :r5rs) ("scheme-ieee-1178-1990" . :ieee)
    ("scheme-srfi-0" . :r5rs) ("scheme-r6rs" . :r6rs) ("scheme-r7rs" . :r7rs)
    ;; Chez Scheme's script interpreter (its scripts have no main)
    ("scheme-script" . :chez)))

;;; Chez Scheme's own command: run as chez, scheme or petite (a link to
;;; this program), the arguments are Chez's (chez --help), for programs
;;; that drive Chez, such as Idris 2's build.
(defparameter *chez-commands* '("chez" "scheme" "petite" "chez-scheme" "chezscheme"))

(defun chez-command-p ()
  (let ((argv0 (car (uiop:raw-command-line-arguments))))
    (and argv0 (member (file-namestring argv0) *chez-commands* :test #'string=))))

(defvar *chez-quiet* nil)

(defvar *userinit* t
  "Whether to load the Lisp's init file; --no-userinit clears it.")

(defun parse-chez-arguments (args)
  "Chez's command line: [option ...] [file ...], or --script/--program
FILE ARG ...  Returns as PARSE-ARGUMENTS does; the files before any
--script or --program are loaded first, as actions."
  (let ((actions '()))
    (loop
      (when (null args) (return))
      (let ((a (pop args)))
	(flet ((value () (or (pop args) (die "~A needs an argument" a))))
	  (cond ((string= a "--")
		 ;; the rest are (command-line-arguments)
		 (return-from parse-chez-arguments (values (nreverse actions) nil args t)))
		((member a '("-q" "--quiet") :test #'string=) (setq *chez-quiet* t))
		((string= a "--no-userinit") (setq *userinit* nil)) ; ours, not Chez's
		((member a '("--script" "--program") :test #'string=)
		 (let ((file (value)))
		   (setq *script* t)
		   (return-from parse-chez-arguments
		     (values (nreverse actions) file args nil))))
		((string= a "--libdirs")
		 (dolist (dir (uiop:split-string (value) :separator ":"))
		   (when (plusp (length dir)) (add-library-path dir))))
		((member a '("--optimize-level" "--libexts" "-b" "--boot" "--eehistory")
			 :test #'string=)
		 (value))
		((member a '("--compile-imported-libraries" "--import-notify" "--debug-on-exception"
			     "--enable-object-counts" "--retain-static-relocation" "--verbose"
			     "--eedisable" "--enable-arithmetic-left-associative"
			     "--enable-error-source-expression" "--disable-library-timestamps")
			 :test #'string=))
		((string= a "--version")
		 (format *error-output* "~A~%" "10.2.0") (uiop:quit 0))
		((member a '("-h" "--help") :test #'string=)
		 (format t "usage: ~A [option ...] [file ...] | --script FILE ARG ... | --program FILE ARG ...~%~
                            (Quasischeme's Chez mode: docs/chez.md)~%"
			 (file-namestring (car (uiop:raw-command-line-arguments))))
		 (uiop:quit 0))
		;; anything else, an unknown option too, is a file to load, as Chez's
		(t (push (list :load a) actions))))))
    (values (nreverse actions) nil '() t)))

(defun parse-chez-arguments* (args)
  "PARSE-CHEZ-ARGUMENTS' values, as a list: Chez's REPL runs after the
files are loaded, unless a script ran."
  (multiple-value-bind (actions file file-args interactive) (parse-chez-arguments args)
    (list actions file file-args (and interactive (null file)))))

;;; Guile's command line is Guile's own: (ice-9 command-line)'s
;;; compile-shell-switches, which guile's main calls too, makes it an
;;; expression (loading, -c, -e's function, the REPL, (quit)), evaluated in
;;; (guile-user).  It's loaded from the Guile installation, as the rest of
;;; --guile's modules are.

(defun parse-guile-arguments (args)
  "As PARSE-CHEZ-ARGUMENTS*, for Guile's command line ARGS: one action,
running them."
  (list (list (list :guile-command-line args)) nil '() nil))

(defun run-guile-command-line (args)
  ;; the REPL Guile's switches end in, ((@ (ice-9 top-repl) top-repl)), is the line editor's
  ;; (src/repl/guile.lisp), which runs Guile's own REPL reading from it
  (qsg::obarray-define (qsg::ssym "%quasischeme-top-repl")
		       (lambda ()
			 (quasischeme-repl:run-repl :guile)
			 qsg::*unspecified*))
  ;; the script, loaded by load/lang, compiled into the cache as guile
  ;; auto-compiles it (src/guile/boot.lisp, *CACHEABLE-LOAD*), not each run
  (setq qsg::*auto-compile*
	(not (or (equal (uiop:getenv "GUILE_AUTO_COMPILE") "0")
		 (member "--no-auto-compile"
			 (subseq args 0 (position-if-not (lambda (a) (uiop:string-prefix-p "-" a)) args))
			 :test #'string=))))
  ;; ALONE: nothing else is loaded, nor a REPL run, after it
  (qsg::obarray-define (qsg::ssym "%quasischeme-cacheable")
		       (lambda (load alone)
			 (lambda (&rest args)
			   (let ((qsg::*cacheable-load* (if (qsg::truthy alone) :script :load)))
			     (apply load args)))))
  (qsg:eval-string
   (format nil "(primitive-eval
		 (let* ((x ((@ (ice-9 command-line) compile-shell-switches) '(~{~S~^ ~}) \"guile\"))
			(repl '(@ (ice-9 top-repl) top-repl))
			(load '(@@ (ice-9 command-line) load/lang))
			(alone (= 1 (let count ((x x))
				      (cond ((equal? x repl) 2)
					    ((equal? x load) 1)
					    ((pair? x) (+ (count (car x)) (count (cdr x))))
					    (else 0))))))
		   (let walk ((x x))
		     (cond ((equal? x repl) '%quasischeme-top-repl)
			   ((equal? x load) (list '%quasischeme-cacheable x alone))
			   ((pair? x) (cons (walk (car x)) (walk (cdr x))))
			   (else x)))))"
	   (cons "guile" args))))

;;; Guile's and Racket's own commands, as Chez's: run as guile or racket
;;; (a link to this program), the arguments are theirs.
(defparameter *guile-commands* '("guile"))
(defparameter *racket-commands* '("racket"))

(defun command-name-p (names)
  (let ((argv0 (car (uiop:raw-command-line-arguments))))
    (and argv0 (member (file-namestring argv0) names :test #'string=))))

(defun script-interpreter-standard ()
  (let ((argv0 (car (uiop:raw-command-line-arguments))))
    (and argv0
	 (cdr (assoc (file-namestring argv0) *script-interpreters* :test #'string=)))))

;;; Executables: --compile FILE [-o OUT] (and SRFI 138's compile-r7rs, a
;;; link to this program) makes an image of this program, as the
;;; executable, with as much of FILE's work done as the mode allows, so
;;; that it starts fast and needs neither the repository, the caches nor
;;; this program:
;;;
;;;   R7RS, R6RS    the libraries FILE defines installed, expanded and
;;;                 compiled, and the program itself expanded and compiled
;;;                 (not run); the libraries it imports are invoked, in
;;;                 order, when it starts
;;;   R5RS and the older reports, Chez
;;;                 FILE's forms expanded one by one at the mode's top
;;;                 level and compiled, not run; the libraries they
;;;                 import are invoked when it starts
;;;   Guile         the program's modules loaded; its forms expanded and
;;;                 compiled natively, those that define modules and
;;;                 macros also run (as Guile's compile-file does)
;;;   Racket        the expander instantiated, FILE's module declared (so
;;;                 compiled) with the collection modules it requires
;;;                 instantiated; the module runs when it starts
;;;
;;; Libraries' bodies and the program run when the executable starts,
;;; as they would from source.

(defvar *compiled-program* nil
  "What a compiled executable runs: a function of no arguments.")

(defvar *recorded-top-level* nil
  "While a program is compiled at a top level: the core forms of its forms, newest first.")
(defvar *recorded-libraries* nil
  "...and the names of the libraries its forms refer to, newest first.")

(defun compile-thunk (form)
  "FORM, a Lisp form as QSX::TRANSLATE-TOP-LEVEL makes them, compiled to a
function of no arguments that runs it as HOST-EVAL would."
  (when *emit-lisp*
    (format *emit-lisp* "~A~%" (string-left-trim '(#\Newline) (quasischeme-repl::lisp-text form))))
  (let ((thunk
	  (and (< (qsx::tree-size form) qsx::*interpret-limit*)
	       (handler-case
		   (handler-bind ((warning #'muffle-warning))
		     (let ((*error-output* (make-broadcast-stream))
			   (lambda `(lambda () ,form)))
		       (if qsx::*full-continuations*
			   (qsx::call-with-full-policy (lambda () (compile nil lambda)))
			   (compile nil lambda))))
		 (error () nil)))))
    (or thunk
	;; too big, or SBCL can't compile it: evaluated when it runs
	(lambda () (handler-bind ((warning #'muffle-warning)) (qsx::eval-compiled-or-interpreted form))))))

(defun run-compiled-forms (thunks)
  (dolist (thunk thunks)
    (qsx::run-top-level thunk)))

(defun invoke-libraries (names)
  (dolist (name names)
    (funcall (qsx:host-ref "psyntax:library-export-bindings") name)))

(defun compile-program-forms (forms)
  "FORMS, an R6RS top-level program (imports first), expanded and compiled;
a function that invokes its libraries and runs it."
  (let* ((expanded (funcall (qsx:host-ref "psyntax:expand-r6rs-top-level") forms))
	 (names (mapcar #'second (first expanded)))
	 (thunks (mapcar #'compile-thunk (let ((qsx::*closed-program* t))
					   (qsx::translate-top-level (second expanded))))))
    (lambda ()
      (invoke-libraries names)
      (run-compiled-forms thunks))))

(defun import-set-library-name (set)
  "The library name an import set (only (foo bar) x) is of, or NIL."
  (loop while (and (consp set) (symbolp (car set))
		   (member (qs:scheme-symbol-name (car set))
			   '("only" "except" "prefix" "rename" "for" "library") :test #'string=))
	do (setq set (cadr set)))
  (and (consp set) (symbolp (car set))
       ;; a trailing version reference isn't part of the name
       (let ((name (loop for x in set while (symbolp x) collect x)))
	 name)))

(defun record-top-level (form)
  "Stands for QSX:EVAL-TOP-LEVEL while a program is compiled: FORM is
expanded (so what it defines is known to the forms after it), and its code
compiled and kept, not run."
  (let ((core (funcall (qsx:host-ref "psyntax:expand-top-level") form))
	(source (funcall (qsx:host-ref "psyntax:interaction-source-name"))))
    (pushnew source *recorded-libraries* :test #'equal)
    (labels ((imports (f)
	       (when (and (consp f) (symbolp (car f)))
		 (cond ((string= (qs:scheme-symbol-name (car f)) "import")
			(dolist (set (cdr f))
			  (let ((name (import-set-library-name set)))
			    (when name (pushnew name *recorded-libraries* :test #'equal)))))
		       ((and (string= (qs:scheme-symbol-name (car f)) "begin") (listp (cdr f)))
			(mapc #'imports (cdr f)))))))
      (imports (if (qs::annotation-p form) (qs::annotation-stripped form) form)))
    (push core *recorded-top-level*)
    qs:unspecific))

(defun closed-world-p ()
  "Whether a compiled program's top level is a closed world
(QSX::CLOSE-TOP-LEVEL): unless QUASISCHEME_CLOSED_WORLD=0."
  (not (equal (uiop:getenv "QUASISCHEME_CLOSED_WORLD") "0")))

(defun compile-top-level-file (file)
  "FILE loaded at the top level of *STANDARD*, but its forms only expanded
and compiled; a function that runs them."
  (let ((*recorded-top-level* '()) (*recorded-libraries* '()))
    (sb-int:encapsulate 'qsx:eval-top-level 'record
			(lambda (function form) (declare (ignore function)) (record-top-level form)))
    (unwind-protect (run-file file)
      (sb-int:unencapsulate 'qsx:eval-top-level 'record))
    (let* ((names (reverse *recorded-libraries*))
	   (cores (reverse *recorded-top-level*))
	   (cores (if (closed-world-p) (qsx::close-top-level cores) cores))
	   (thunks (let ((qsx::*top-level-self-calls* t))
		     (loop for core in cores
			   append (mapcar #'compile-thunk (qsx::translate-top-level core))))))
      (lambda ()
	(invoke-libraries names)
	(run-compiled-forms thunks)))))

(defun compile-r7rs-program (file)
  (let ((qs-r7rs::*include-directory* (make-pathname :name nil :type nil :defaults (truename file))))
    (multiple-value-bind (libraries imports body)
	(qs-r7rs::split-program (qs-r7rs::read-forms file))
      (dolist (l libraries) (qsx:eval-library (qs-r7rs::library-form l)))
      (compile-program-forms
       (cons (cons (qs:intern-scheme-symbol "import") (mapcar #'qs-r7rs::translate-import-set imports))
	     body)))))

(defun compile-r6rs-program (file)
  (let ((forms (qsx::read-file-forms file)))
    (loop while (qsl:keyword-head-p (car forms) "library")
	  do (qsx:eval-library (pop forms)))
    (if forms
	(compile-program-forms forms)
	(lambda () qs:unspecific))))

;;; Guile: the forms of FILE are expanded as Guile's compile-file does,
;;; each after the ones before it; those that make modules and macros
;;; (the expansion of the rest may depend on them) are also run

(defparameter *guile-compile-time-heads*
  '("define-module" "use-modules" "use-syntax" "define-syntax" "define-syntax-rule" "define-macro"
    "define-inlinable" "eval-when" "import" "set-current-module" "define-record-type"
    "define-syntax-parameter" "define-once")
  "Heads of the forms a Guile program has run when it is compiled.")

(defun compile-guile-program (file)
  (qsg:boot)
  (let* ((text (uiop:read-file-string file))
	 (name (namestring (truename file)))
	 (module qsg::*current-module*)
	 (thunks '())
	 (stream (make-string-input-stream text)))
    (flet ((head-p (form)
	     (and (consp form) (symbolp (car form)) (qs:scheme-symbol-p (car form))
		  (member (qs:scheme-symbol-name (car form)) *guile-compile-time-heads* :test #'string=))))
      (let ((qsg::*current-load-file* name) (qsg::*guile-fold-case* nil))
	(loop for form = (qsg::guile-read stream)
	      until (eq form qs:eof-object)
	      do (when (and (consp form) (not (gethash form qsg::*source-properties*)))
		   (setf (gethash form qsg::*source-properties*)
			 (list (cons (qsg::ssym "filename") name) (cons (qsg::ssym "line") 0)
			       (cons (qsg::ssym "column") 0))))
		 (let* ((tree (cond ((qsg::node-type form) form)
				    ((eq (qsg::current-transformer) #'qsg::pre-expand) (qsg::pre-expand form))
				    (t (funcall (qsg::current-transformer) form (qsg::ssym "c")
						(list (qsg::ssym "compile") (qsg::ssym "load"))))))
			(lisp (qsg::translate-top-level (qsg::tree-il->core tree)))
			(these (mapcar #'compile-thunk lisp)))
		   (when (head-p form)
		     (qsg::call-with-guile-catch
		      (lambda () (handler-bind ((warning #'muffle-warning))
				   (run-compiled-forms these)))))
		   (setq thunks (append (reverse these) thunks))))))
    (setq thunks (nreverse thunks))
    (setq qsg::*current-module* module)
    (lambda ()
      (let ((qsg::*current-load-file* name))
	(qsg::call-with-guile-catch (lambda () (run-compiled-forms thunks)))))))

;;; Racket: see QSR::LINKLET-PREPARE-MODULE (src/racket/linklet/boot.lisp)

(defun compile-racket-program (file)
  (let ((path (namestring (truename file))))
    (qsr::boot)
    (funcall 'qsr::linklet-prepare-module path)
    (lambda ()
      (qsr:load-file path))))

(defun compile-program (file)
  "FILE compiled in the mode of *STANDARD*: a function that runs it."
  (ecase *standard*
    (:r7rs (compile-r7rs-program file))
    (:r6rs (compile-r6rs-program file))
    ((:r5rs :r4rs :ieee :r3rs :r2rs :rrs :chez)
     (quasischeme-api::ensure-psyntax)
     (compile-top-level-file file))
    (:guile (compile-guile-program file))
    (:racket (compile-racket-program file))))

(defun main-stack-size ()
  "The size of the control stack the main thread has."
  #+sbcl (- (sb-sys:sap-int (sb-vm::current-thread-offset-sap sb-vm::thread-control-stack-end-slot))
	    (sb-sys:sap-int (sb-vm::current-thread-offset-sap sb-vm::thread-control-stack-start-slot)))
  #-sbcl nil)

(defun program-name (file)
  "FILE, a program's name as it was given, as Lisp's functions take it: its
wildcards are characters of the name.  (Guile's and Racket's take it as
it is.)"
  (if (and (find-if (lambda (c) (find c "*?[\\")) file) (not (member *standard* '(:guile :racket))))
      (namestring (uiop:parse-native-namestring file))
      file))

(defun build-executable (file output &aux (file (program-name file)))
  "Make FILE, a program in the mode of *STANDARD*, the executable OUTPUT."
  (unless (probe-file file) (die "no such file: ~A" file))
  (quasischeme-api::ensure-psyntax)
  (setq *compiled-program*
	(handler-bind ((serious-condition #'report-and-exit))
	  (compile-program file)))
  ;; for include in the body, when it runs
  (setf qs-r7rs::*include-directory*
	(make-pathname :name nil :type nil :defaults (truename file)))
  ;; The image keeps the thread stack size (UIOP saves the runtime's
  ;; options), and so the main thread of the executable would have the
  ;; size LIMIT-THREAD-STACKS gave the threads: the main one's own again
  ;; (a start of the executable lowers the threads' once more).
  #+sbcl
  (let ((size (main-stack-size)))
    (when (and size (plusp size))
      (setf (qs::thread-stack-size) size)))
  (setq uiop:*image-entry-point* #'run-compiled-program)
  (uiop:dump-image (or output (namestring (make-pathname :type nil :defaults file)))
		   :executable t))

(defun emit-lisp (file output &aux (file (program-name file)))
  "Write the Common Lisp that FILE, a program in the mode of *STANDARD*,
compiles to: to the file OUTPUT, or the standard output."
  (unless (probe-file file) (die "no such file: ~A" file))
  (when (eq *standard* :racket)
    (die "--emit-lisp: not for Racket's modules yet"))
  (quasischeme-api::ensure-psyntax)
  (flet ((emit (stream)
	   (format stream ";;; The Common Lisp that ~A compiles to (~(~A~), ~:[escape-only~;full~] continuations)~%~%"
		   file *standard* qsx::*full-continuations*)
	   (let ((*emit-lisp* stream))
	     (handler-bind ((serious-condition #'report-and-exit))
	       (compile-program file)))
	   (finish-output stream)))
    (if output
	(with-open-file (s output :direction :output :if-exists :supersede)
	  (emit s))
	(emit *standard-output*))))

(defun compile-r7rs (args)
  (let ((output nil) (file nil))
    (loop while args do
      (let ((a (pop args)))
	(flet ((value () (or (pop args) (die "~A needs an argument" a))))
	  (cond ((string= a "-I")
		 (setf qsx:*library-path*
		       (cons (namestring (uiop:ensure-directory-pathname
					  (uiop:parse-native-namestring (value))))
			     qsx:*library-path*)))
		((string= a "-A") (add-library-path (value)))
		((string= a "-D") (push (value) qsl:*scheme-features*))
		((string= a "-o") (setq output (value)))
		((string= a "-V") (print-version-alist) (uiop:quit 0))
		((or file (and (plusp (length a)) (char= (char a 0) #\-)))
		 (die "usage: compile-r7rs [-I dir] [-A dir] [-D feature] [-o output] file"))
		(t (setq file a))))))
    (unless file
      (die "usage: compile-r7rs [-I dir] [-A dir] [-D feature] [-o output] file"))
    (setq *standard* :r7rs)
    (build-executable file output)))

(defun limit-thread-stacks ()
  "Threads' control stacks: QUASISCHEME_THREAD_STACK_SIZE megabytes, or
32 (the main thread's is 256), since making a thread takes time in
proportion (qs:limit-thread-stack-size)."
  (let ((mb (or (ignore-errors (parse-integer (uiop:getenv "QUASISCHEME_THREAD_STACK_SIZE"))) 32)))
    (qs:limit-thread-stack-size (* mb 1024 1024))))

#+linux
(defconstant +nursery-size+ (* 64 1024 1024)
  "Bytes allocated between collections while little is live.")

#+linux
(defvar *largest-nursery* +nursery-size+
  "ADJUST-NURSERY's limit, SET-NURSERY's.")

#+linux
(defun adjust-nursery ()
  "After a collection: the next comes after half as much is allocated as is
live, but not before +NURSERY-SIZE+.  A program with a lot live collects
no more often than it would have."
  #+sbcl (setf (sb-ext:bytes-consed-between-gcs)
	       (min *largest-nursery* (max +nursery-size+ (floor (sb-kernel:dynamic-usage) 2)))))

(defun set-nursery ()
  "How much is allocated between collections: QUASISCHEME_NURSERY
kilobytes, if set (small, a collection is frequent, to find what goes
wrong across one: tests/fuzz/difftest.py's gc-stress), or else, on Linux,
ADJUST-NURSERY's.  SBCL's 200 MB, of a 4 GB heap, is so much that most
programs end before the first collection, each page they allocate being
a page fault, which zeroes it (2 microseconds for 4 KB) and isn't in the
processor's cache: a third of the time of programs that allocate
steadily.  And the heap is made of 2 MB pages where the kernel leaves
that to the program (transparent huge pages, madvise).  On macOS a
smaller nursery cost more than it saved (docs/optimizations.md), so it's
always the largest there: 400 MB, or a tenth of the heap if that's less."
  (let ((kb (ignore-errors (parse-integer (uiop:getenv "QUASISCHEME_NURSERY")))))
    #+sbcl
    (cond ((and kb (plusp kb))
	   ;; (a saved image has the hook already)
	   #+linux (setq sb-ext:*after-gc-hooks* (remove 'adjust-nursery sb-ext:*after-gc-hooks*))
	   (setf (sb-ext:bytes-consed-between-gcs) (* kb 1024)))
	  (t (let ((largest (max (sb-ext:bytes-consed-between-gcs)
				 (min 400000000 (floor (sb-ext:dynamic-space-size) 10)))))
	       #-linux (setf (sb-ext:bytes-consed-between-gcs) largest)
	       #+linux (setf *largest-nursery* (max +nursery-size+ largest)))
	     #+linux
	     (pushnew 'adjust-nursery sb-ext:*after-gc-hooks*)
	     #+linux
	     (adjust-nursery)))
    #+(and sbcl linux)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "madvise" (function sb-alien:int sb-alien:unsigned-long sb-alien:unsigned-long sb-alien:int))
     sb-vm:dynamic-space-start (sb-ext:dynamic-space-size)
     14)				; MADV_HUGEPAGE; refused, it changes nothing
    #+(and sbcl linux) (keep-nursery-memory)
    kb))

#+(and sbcl linux)
(defun keep-nursery-memory ()
  "Have SBCL give the heap's free memory back to the system after a
collection of generation 2 or older only, not of 1 too.  That one comes
every few collections, with little live, and the next 64 MB allocated were
page faults again, each zeroing its page: half as slow again as memory
that's kept, in one round of three or four.  (gencgc.c's
small_generation_limit, a signed char; an SBCL without it is left as it
is.)"
  (let ((address (sb-sys:find-foreign-symbol-address "small_generation_limit")))
    (when (and address (= (sb-sys:signed-sap-ref-8 (sb-sys:int-sap address) 0) 1))
      (setf (sb-sys:signed-sap-ref-8 (sb-sys:int-sap address) 0) 2))))

(defun set-program-arguments (argv0 args)
  "What (command-line), Guile's (program-arguments) and Racket's
current-command-line-arguments are."
  (setf qs-r7rs:*command-line* (cons argv0 args)
	qsg:*program-arguments* (cons argv0 args))
  (let ((parameter (and (boundp 'qsr::*current-command-line-arguments*)
			(symbol-value 'qsr::*current-command-line-arguments*))))
    (when parameter
      (funcall parameter (coerce args 'simple-vector))))
  ;; the saved image's current directory is the build's
  (when (boundp 'qsr::*current-directory*)
    (funcall (symbol-value 'qsr::*current-directory*)
	     (funcall 'qsr::make-rpath (namestring (uiop:getcwd))))))

(defun run-compiled-program ()
  (qs:disable-float-traps)
  (limit-thread-stacks)
  (set-nursery)
  (qs::set-compact-length)
  (configure-installation-directory)
  (set-program-arguments (car (uiop:raw-command-line-arguments)) (uiop:command-line-arguments))
  (handler-bind ((serious-condition
		   (lambda (e) (if (interrupt-p e) (uiop:quit 130) (report-and-exit e)))))
    (funcall *compiled-program*))
  (finish-output)
  (uiop:quit 0))

(defvar *lisp-repl* nil "--lisp: the Lisp's own REPL rather than Scheme's.")

(defun lisp-repl ()
  "The Lisp's own REPL, its debugger on, in CL-USER: what SLIME and SLY
start as an inferior Lisp and load Swank or Slynk into."
  #+sbcl (progn
	   (sb-ext:enable-debugger)
	   (let ((*package* (find-package "COMMON-LISP-USER")))
	     (sb-impl::toplevel-repl nil)))
  #-sbcl (die "--lisp needs SBCL"))

(defun repl ()
  "The REPL, in the language of *STANDARD* (src/repl/): ,language moves
to the others, ,help lists the commands."
  (setq quasischeme-repl:*quiet* *chez-quiet*)
  (if (eq *standard* :racket)
      ;; Racket's own REPL, as `racket' runs it: its banner, its prompt
      (let ((status (quasischeme-repl::racket-repl-main)))
	(finish-output)
	(uiop:quit status))
      (quasischeme-repl:run-repl
       *standard*
       :banner (and (not *chez-quiet*)
		    (format nil "Quasischeme ~A (~(~A~)) on ~A ~A" *version* *standard*
			    (lisp-implementation-type) (lisp-implementation-version))))))

(defun print-version-alist ()
  "SRFI 176's version output: one property to a line.  If the output goes
away (quasischeme -V | head -1), exit quietly, with failure, as SRFI 176
asks when not all of it was written."
  (handler-case
      (progn
	(dolist (property (qs-r7rs:version-alist))
	  (funcall qs:*scheme-write* property *standard-output*)
	  (terpri))
	(funcall qs:*scheme-write* (list (qs-r7rs::sym "git-commit") *build-git-commit*)
		 *standard-output*)
	(terpri)
	(finish-output))
    (stream-error () (uiop:quit 1 nil))))

(defun die (control &rest args)
  (format *error-output* "~&quasischeme: ~?~%" control args)
  (finish-output *error-output*)
  (uiop:quit 64))

(defun installation-root-p (directory)
  (uiop:directory-exists-p (merge-pathnames "src/srfi/" directory)))

(defun installation-next-to (executable)
  (when executable
    (let ((file (uiop:file-exists-p (merge-pathnames executable (uiop:getcwd)))))
      (when file
        (let ((directory (uiop:pathname-directory-pathname file)))
          (find-if #'installation-root-p
                   (list directory (uiop:pathname-parent-directory-pathname directory))))))))

(defun executable-file-p (file)
  (let ((name (uiop:native-namestring file)))
    #+sbcl (eql 0 (ignore-errors (sb-posix:access name sb-posix:x-ok)))
    #-sbcl (zerop (nth-value 2 (uiop:run-program (list "test" "-x" name)
                                                :ignore-error-status t)))))

(defun invoked-executable ()
  (let ((name (car (uiop:raw-command-line-arguments))))
    (when name
      (let ((path (uiop:parse-native-namestring name)))
        (if (pathname-directory path)
            path
            (loop for entry in (uiop:split-native-pathnames-string (or (uiop:getenv "PATH") ""))
                  for directory = (if entry (uiop:ensure-directory-pathname entry) (uiop:getcwd))
                  for file = (uiop:file-exists-p (merge-pathnames path
                                                       (merge-pathnames directory (uiop:getcwd))))
                  when (and file (executable-file-p file)) return file))))))

(defun resolve-installation-directory ()
  "Find the directory from which this image should load its shipped sources."
  (let ((home (uiop:getenvp "QUASISCHEME_HOME")))
    (if home
        (let* ((pathname (uiop:parse-native-namestring
                           (if (uiop:string-suffix-p home "/")
                               home (concatenate 'string home "/"))))
               (directory (merge-pathnames pathname (uiop:getcwd))))
          (unless (installation-root-p directory)
            (die "QUASISCHEME_HOME has no src/srfi/ directory: ~A" home))
          (truename directory))
        (or #+sbcl (installation-next-to sb-ext:*runtime-pathname*)
            ;; A Racket cache image is re-executed with the original argv.
            (installation-next-to (invoked-executable))
            (qs::installation-directory)))))

(defun configure-installation-directory ()
  (setf qs::*installation-directory* (resolve-installation-directory))
  (qsg::relocate-bundled-load-path))

(defun add-library-path (dir)
  (let ((dir (namestring (uiop:ensure-directory-pathname (uiop:parse-native-namestring dir)))))
    (setf qsx:*library-path* (append qsx:*library-path* (list dir)))))

(defun akku-library-directory ()
  "The .akku/lib of the Akku project the current directory is in."
  (loop for dir = (uiop:getcwd) then (uiop:pathname-parent-directory-pathname dir)
	for lib = (merge-pathnames ".akku/lib/" dir)
	when (uiop:directory-exists-p lib) return (namestring lib)
	when (equal dir (uiop:pathname-parent-directory-pathname dir))
	  do (die "--akku: no .akku/lib here or above (run akku install first)")))

(defvar *racket-arguments* nil
  "racket's command line, after --racket (or all of it, run as racket):
run by QSR::RUN-RACKET-COMMAND-LINE.")
(defvar *racket-command-line* nil "Whether there is one.")

(defun native-arguments (actions interactive parsed)
  "PARSE-ARGUMENTS' values: ACTIONS (ours, reversed) and INTERACTIVE, with
those of PARSED, a list of the mode's own parser's values."
  (destructuring-bind (more file file-args more-interactive) parsed
    (values (append (reverse actions) more) file file-args (or interactive more-interactive))))

(defun take-emit-lisp (args)
  "ARGS, a mode's own command line, without --emit-lisp FILE (and its -o
OUT), which are ours: set from them."
  (let ((at (position "--emit-lisp" args :test #'string=)))
    (if (null at)
	args
	(let ((rest (append (subseq args 0 at) (nthcdr (+ at 2) args))))
	  (setq *emit-lisp-file* (or (nth (1+ at) args) (die "--emit-lisp needs an argument")))
	  (let ((o (position-if (lambda (a) (member a '("-o" "--output") :test #'string=)) rest)))
	    (when o
	      (setq *compile-output* (or (nth (1+ o) rest) (die "-o needs an argument"))
		    rest (append (subseq rest 0 o) (nthcdr (+ o 2) rest)))))
	  rest))))

(defun parse-arguments (args)
  "Returns (values actions file file-args interactive), ACTIONS being a
list of (:eval text) / (:print text)."
  (let ((actions '()) (interactive nil))
    (loop
      (when (null args) (return))
      (let ((a (pop args)))
	(flet ((value ()
		 (or (pop args) (die "~A needs an argument" a))))
	  (cond ((string= a "--") (return))
		((string= a "--r7rs") (setq *standard* :r7rs))
		((string= a "--r6rs") (setq *standard* :r6rs))
		((string= a "--r5rs") (setq *standard* :r5rs))
		((string= a "--r4rs") (setq *standard* :r4rs))
		((member a '("--ieee" "--ieee-1178") :test #'string=) (setq *standard* :ieee))
		((string= a "--r3rs") (setq *standard* :r3rs))
		((string= a "--r2rs") (setq *standard* :r2rs))
		((string= a "--rrs") (setq *standard* :rrs))
		;; the rest is the language's own command line
		((string= a "--chez")
		 (setq *standard* :chez)
		 (return-from parse-arguments
		   (native-arguments actions interactive (parse-chez-arguments* (take-emit-lisp args)))))
		((string= a "--guile")
		 (setq *standard* :guile)
		 (return-from parse-arguments
		   (native-arguments actions interactive (parse-guile-arguments (take-emit-lisp args)))))
		((or (string= a "--racket") (uiop:string-prefix-p "--racket=" a))
		 (setq *standard* :racket)
		 (handler-case (qsr:select-strategy (and (find #\= a) (subseq a (1+ (position #\= a)))))
		   (error (e) (die "~A" e)))
		 (when (member "--emit-lisp" args :test #'string=)
		   (die "--emit-lisp: not for Racket's modules yet"))
		 (setq *racket-arguments* args *racket-command-line* t)
		 (return-from parse-arguments (values (nreverse actions) nil '() interactive)))
		((member a '("-e" "--eval") :test #'string=) (push (list :eval (value)) actions))
		((member a '("-p" "--print") :test #'string=) (push (list :print (value)) actions))
		((member a '("-L" "--library-path") :test #'string=) (add-library-path (value)))
		((string= a "--akku") (add-library-path (akku-library-directory)))
		((member a '("-l" "--lisp-system") :test #'string=)
		 (push (list :lisp-system (value)) actions))
		((string= a "--quicklisp") (push (list :quicklisp nil) actions))
		((string= a "--linklets") (push (list :linklets (value)) actions))
		((string= a "--precompile-srfi") (push (list :precompile nil) actions))
		((string= a "--precompile") (push (list :precompile (value)) actions))
		((string= a "--no-userinit") (setq *userinit* nil))
		((string= a "--compile") (setq *compile-file* (value)))
		((string= a "--emit-lisp") (setq *emit-lisp-file* (value)))
		((member a '("-o" "--output") :test #'string=) (setq *compile-output* (value)))
		((string= a "-D") (push (value) qsl:*scheme-features*))
		((string= a "--continuations=full")
		 (setf (symbol-value (find-symbol "*FULL-CONTINUATIONS*" "QUASISCHEME-PSYNTAX")) t))
		((string= a "--continuations=escape")
		 (setf (symbol-value (find-symbol "*FULL-CONTINUATIONS*" "QUASISCHEME-PSYNTAX")) nil))
		((member a '("-i" "--interactive") :test #'string=) (setq interactive t))
		((string= a "--lisp") (setq *lisp-repl* t))
		((member a '("-h" "--help") :test #'string=)
		 (write-string *usage*) (uiop:quit 0))
		((string= a "--version")
		 (format t "Quasischeme ~A~%" *version*) (uiop:quit 0))
		((string= a "-V")
		 (print-version-alist) (uiop:quit 0))
		((and (> (length a) 1) (char= (char a 0) #\-))
		 (die "unknown option ~A (try --help)" a))
		(t (push a args) (return))))))
    (values (nreverse actions) (car args) (cdr args) interactive)))

#+sbcl
(defparameter *build-sbcl-home* (sb-int:sbcl-homedir-pathname)
  "Where SBCL's contrib modules were when the image was built.  A saved
executable doesn't know (it isn't the sbcl runtime), and Quicklisp, or a
system being loaded, may REQUIRE contribs such as SB-POSIX.")

(defun find-sbcl-contribs ()
  #+sbcl
  (flet ((has-contribs-p (home)
	   (and home (eq (car (pathname-directory home)) :absolute)
		(directory (merge-pathnames "contrib/sb-posix.*" home)))))
    (unless (has-contribs-p (sb-int:sbcl-homedir-pathname))
      (when (has-contribs-p *build-sbcl-home*)
	(setf sb-sys::*sbcl-homedir-pathname* *build-sbcl-home*)))))


(defun user-init-file ()
  "The init file the host Lisp itself would load, if there is one."
  (let ((home (user-homedir-pathname)))
    (probe-file
     (merge-pathnames
      #+sbcl ".sbclrc" #+ccl "ccl-init.lisp" #+ecl ".eclrc" #+clisp ".clisprc.lisp"
      #-(or sbcl ccl ecl clisp) ".lisprc"
      home))))

(defun load-user-init-file ()
  "Load the user's init file, in CL-USER as the Lisp would; an error in it
is reported, and the program runs anyway."
  (let ((file (user-init-file)))
    (when file
      (handler-case
	  (let ((*package* (find-package "CL-USER")))
	    (load file))
	(error (e)
	  (format *error-output* "~&quasischeme: error loading ~A: ~A~%"
		  (namestring file) e)
	  (finish-output *error-output*))))))

(defun load-quicklisp ()
  (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
    (unless (probe-file setup)
      (die "--quicklisp: no ~A" (namestring setup)))
    (load setup)))

(defun report-and-exit (e &aux (*error-output* sb-sys:*stderr*))
  ;; (to the process's stderr: E may be signalled where *ERROR-OUTPUT*
  ;; is bound to silence a compiler's notes)
  ;; Guile's (exit n), not caught: the program's exit status
  (let ((status (and (eq *standard* :guile) (qsg::quit-status e))))
    (when status
      (finish-output)
      (uiop:quit status)))
  (case *standard*
    (:chez (format *error-output* "~&~A~%" (qs-r7rs::chez-error-text e)))
    (:guile (format *error-output* "~&~A" (qsg:error-text e)))
    (t
      (format *error-output* "~&Error: ~A~%" (quasischeme-api:error-message e))))
  (finish-output *error-output*)
  (uiop:quit (if (eq *standard* :guile) 1 70)))

(defun interrupt-p (condition)
  "Control-C?"
  #+sbcl (typep condition 'sb-sys:interactive-interrupt)
  #+ccl (typep condition 'ccl:interrupt-signal-condition)
  #-(or sbcl ccl) (progn condition nil))

(defun main ()
  (qs:disable-float-traps)
  (limit-thread-stacks)
  (set-nursery)
  (qs::set-compact-length)
  (find-sbcl-contribs)
  (configure-installation-directory)
  (dolist (dir (uiop:split-string (or (uiop:getenv "QUASISCHEME_LIBRARY_PATH") "") :separator ":"))
    (when (plusp (length dir)) (add-library-path dir)))
  (when (equal (file-namestring (car (uiop:raw-command-line-arguments))) "compile-r7rs")
    (compile-r7rs (uiop:command-line-arguments)))
  (multiple-value-bind (actions file file-args interactive)
      (let ((standard (script-interpreter-standard))
	    (args (uiop:command-line-arguments)))
	(cond ((chez-command-p)
	       (setq *standard* :chez)
	       (values-list (parse-chez-arguments* args)))
	      ((command-name-p *guile-commands*)
	       (setq *standard* :guile)
	       (values-list (parse-guile-arguments args)))
	      ((command-name-p *racket-commands*)
	       (setq *standard* :racket)
	       (qsr:select-strategy)
	       (setq *racket-arguments* args *racket-command-line* t)
	       (values '() nil '() nil))
	      ((null standard) (parse-arguments args))
	      ((null args) (die "usage: ~A FILE [ARGUMENT ...]"
				(file-namestring (car (uiop:raw-command-line-arguments)))))
	      (t (setq *standard* standard *script* t)
		 (values '() (car args) (cdr args) nil))))
    (when (and *userinit* (not *compile-file*)) (load-user-init-file))
    ;; Chez reads 2.a as a symbol, and #!r6rs is strict
    (when (eq *standard* :chez) (setq qs:*chez-reader* t))
    ;; With no program, SRFI 193's ("") as in Chez.  A script's name is
    ;; made absolute before it runs, in case it changes directory.
    (setf qs-r7rs:*command-line* (cons (or file "") file-args)
	  qsg:*program-arguments* (if file (cons file file-args) (list "quasischeme")))
    (when file
      (setf qs-r7rs:*script-file*
            (namestring (merge-pathnames (uiop:parse-native-namestring file) (uiop:getcwd)))))
    (let ((parameter (and (boundp 'qsr::*current-command-line-arguments*)
			  (symbol-value 'qsr::*current-command-line-arguments*))))
      (when (and parameter file)
	(funcall parameter (coerce file-args 'simple-vector))))
    (when (member *standard* '(:r5rs :r4rs :ieee :r3rs :r2rs :rrs)) (setf qs:*fold-case* t))
    ;; Guile's native bytevector accessors take unaligned indexes; the
    ;; image was saved with Guile booted, which allowed them
    (setf qs-r6rs::*native-alignment* (not (eq *standard* :guile)))
    (when (eq *standard* :guile) (qsg::add-environment-load-path))
    (handler-bind ((serious-condition
		     (lambda (e)
		       (if (interrupt-p e)
			   (uiop:quit 130)
			   (report-and-exit e)))))
      (dolist (action actions)
	(destructuring-bind (kind text) action
	  (case kind
	    (:lisp-system (quasischeme-interop:load-lisp-system text))
	    ;; with --compile, an empty one isn't the REPL guile would start
	    (:guile-command-line (unless (and (or *compile-file* *emit-lisp-file*) (null text))
				   (run-guile-command-line text)))
	    ;; a file of linklet forms (tests/racket/linklets/), with --racket
	    (:linklets (qsr:load-file text) (finish-output) (uiop:quit 0))
	    (:quicklisp (load-quicklisp))
	    (:load (let ((file (program-name text)))
		     (unless (probe-file file) (die "no such file: ~A" text))
		     (run-file file)))
	    (:precompile
	     (multiple-value-bind (ok failed)
		 (if text
		     (quasischeme-api:precompile-libraries
		      :directory (uiop:ensure-directory-pathname (uiop:parse-native-namestring text)))
		     (quasischeme-api:precompile-libraries))
	       (declare (ignore ok))
	       (when (plusp failed) (setq *precompile-failed* t))))
	    (t
	     (let ((values (multiple-value-list (evaluate-string text))))
	       (when (eq kind :print)
		 (dolist (v values)
		   (funcall qs:*scheme-write* v *standard-output*)
		   (terpri))))))))
      (when *compile-file*
	(when file (die "--compile takes the program's name, not also ~A" file))
	(build-executable *compile-file* *compile-output*))
      (when *emit-lisp-file*
	(when file (die "--emit-lisp takes the program's name, not also ~A" file))
	(emit-lisp *emit-lisp-file* *compile-output*)
	(uiop:quit 0))
      (when (and *racket-command-line* (not *lisp-repl*))
	(uiop:quit (qsr::run-racket-command-line
		    *racket-arguments*
		    :repl (lambda (&key init-file)
			    (quasischeme-repl::racket-command-line-repl :init-file init-file)))))
      (when file
	(let ((name (program-name file)))
	  (unless (probe-file name) (die "no such file: ~A" file))
	  (if *script* (run-script name) (run-file name)))))
    (finish-output)
    (cond (*lisp-repl* (lisp-repl))
	  ;; -l and --quicklisp only set up: with no program, the REPL
	  ((or interactive
	       (and (null file)
		    (every (lambda (a) (member (car a) '(:lisp-system :quicklisp))) actions)))
	   (repl)))
    (finish-output)
    (uiop:quit (if *precompile-failed* 1 0))))

;;; Initialize everything now, at build time, so it's in the saved image:
;;; Guile's boot-9 too, if a Guile installation is there to load it from.
(quasischeme-interop:boot)
;;; and (chezscheme) invoked: a program importing it would otherwise run
;;; its body, seconds of it, every time
(funcall (qsx:host-ref "psyntax:library-export-bindings") (list (qs:intern-scheme-symbol "chezscheme")))
(handler-case (progn (qsg:boot)
		     ;; and Guile's REPL, (system repl repl), set up for the line
		     ;; editor: loading it in a new build (its cache being stale)
		     ;; would take a minute before the first prompt
		     (quasischeme-repl::install-guile-hooks))
  (error (e) (format *error-output* "~&;; Guile not booted into the image: ~A~%" e)))
