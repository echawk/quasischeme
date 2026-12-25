; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-
;;;; A file's definitions compiled together (QSM-0.50).
;;;;
;;;; Loaded form by form, each procedure of a file is compiled apart from
;;;; the others: a call of one by another reads its variable, checks what
;;;; it holds, and is a call of an unknown procedure; so is each read of a
;;;; variable whose value never changes.  Guile compiles a file as one, and
;;;; its letrectify pass makes the definitions of a declarative module (what
;;;; define-module makes, unless told otherwise) that are made once and
;;;; never assigned one letrec*, so that its optimizer sees them all.  This
;;;; is the same for the native compiler: a file whose forms expand without
;;;; running any of them, as they must for Guile's compile-file, is
;;;;
;;;;   (letrec* ((f' (lambda ...))
;;;;             (_ (%guile-define! 'module 'f f'))
;;;;             ...)
;;;;     ...)
;;;;
;;;; in which the file's references to f are to f'.  The module's variables
;;;; are defined all the same, for other modules and for eval.
;;;;
;;;; A script runs in (guile-user), which isn't declarative: there Guile
;;;; reads the variables, since anything may define them again.  Here a
;;;; script's definitions are taken as fixed too, if nothing in its text
;;;; could change them but a set! or another define, which are seen
;;;; (*REDEFINING-NAMES*).  (A procedure used before its definition works
;;;; then, as in a module, where Guile has an unbound variable.)  QUASISCHEME_GUILE_UNITS=0 turns all this off.

(in-package "QUASISCHEME-GUILE")

(defparameter *unit-text-limit* 400000
  "The longest file, in characters, whose definitions are compiled together.")

(defparameter *unit-size-limit* 60000
  "The most core code, in conses, compiled as one: a file of more is
compiled form by form.")

(defparameter *redefining-names*
  '("eval" "primitive-eval" "local-eval" "eval-string" "the-environment" "eval-in-module"
    "load" "primitive-load" "primitive-load-path" "load-from-path" "load-in-vicinity" "load-compiled"
    "current-module" "set-current-module" "save-module-excursion" "resolve-module" "module-define!"
    "module-set!" "module-variable" "module-local-variable" "module-ensure-local-variable!"
    "module-remove!" "module-add!" "module-map" "module-for-each" "module-obarray" "toplevel-define!"
    "variable-set!" "define!" "interaction-environment" "user-modules-declarative?" "reload-module"
    "start-repl" "top-repl" "compile" "compile-file" "load-thunk-from-memory" "load-thunk-from-file"
    "defined?" "define-module" "read-enable" "read-hash-extend" "call-with-new-thread")
  "Names in a script's text that may mean its definitions change, or are
asked about, while it runs: its forms are compiled apart then.")

(defun text-names (text)
  "The set of TEXT's tokens, near enough: strings' and comments' words too."
  (let ((table (make-hash-table :test 'equal)) (start nil))
    (flet ((delimiter-p (c) (or (member c '(#\( #\) #\[ #\] #\" #\; #\' #\` #\, #\@ #\{ #\})) (char<= c #\Space))))
      (loop for i from 0 to (length text)
	    for c = (if (< i (length text)) (char text i) #\Space)
	    do (cond ((delimiter-p c)
		      (when start (setf (gethash (subseq text start i) table) t start nil)))
		     ((null start) (setq start i)))))
    table))

(defun fixed-definitions-p (module kind text)
  "Whether MODULE's variables that a file (its TEXT, loaded as KIND, a
*CACHEABLE-LOAD*) defines once and doesn't assign keep their values."
  (and (module-p* module)
       (let ((declarative (root-value "module-declarative?")))
	 (or (and declarative (truthy (funcall declarative module)))
	     (and (eq kind :script)
		  (let ((names (text-names text)))
		    (notany (lambda (n) (gethash n names)) *redefining-names*)))))))

(defun tree-items (tree)
  "The top-level forms of TREE, a file's form expanded: a begin's are its own."
  (let ((items '()))
    (labels ((walk (x) (loop while (eq (node-type x) :seq)
			     do (walk (node-field x 1)) (setq x (node-field x 2)))
	       (push x items)))
      (walk tree))
    (nreverse items)))

(defun map-tree-il (function trees)
  "Call FUNCTION on each node of TREES, once."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
	       (loop until (or (atom x) (gethash x seen))
		     do (setf (gethash x seen) t)
			(walk (car x)) (setq x (cdr x)))
	       (let ((type (and (not (consp x)) (node-type x))))
		 (when (and type (not (eq type :const)) (not (gethash x seen)))
		   (setf (gethash x seen) t)
		   (funcall function type x)
		   ;; not the source (field 0) nor a lambda's meta (field 1)
		   (loop for i from (if (eq type :lambda) 2 1)
			   below (if (grecord-p x) (grecord-field-count x) (length (gstruct-slots x)))
			 do (walk (node-field x i)))))))
      (walk trees))))

(defun fixed-names (items module)
  "The names ITEMS, a file's top-level forms, define in MODULE once, among
themselves, and never assign: a list."
  (let ((definitions (make-hash-table :test 'eq)) (changed (make-hash-table :test 'eq))
	(*compile-module* module))
    (map-tree-il (lambda (type x)
		   (case type
		     (:toplevel-define (incf (gethash (node-field x 2) definitions 0)))
		     ((:toplevel-set :module-set) (setf (gethash (node-field x 2) changed) t))))
		 items)
    (loop for x in items
	  for name = (and (eq (node-type x) :toplevel-define) (node-field x 2))
	  when (and name (= (gethash name definitions) 1) (not (gethash name changed))
		    (eq (node-module x) module))
	    collect name)))

(defun unit-core (items module)
  "The core form of ITEMS, a file's top-level forms, all of MODULE's: its
fixed definitions a body's, as psyntax makes one (DEFINITIONS-AS-LETREC)."
  (let* ((*lexicals* (make-hash-table :test 'eq))
	 (*compile-module* module)
	 (names (fixed-names items module))
	 (*unit-variables* (let ((table (make-hash-table :test 'eq)))
			     (dolist (n names table) (setf (gethash n table) (unit-lexical n)))))
	 (*unit-module* module)
	 (variables (mapcar (lambda (n) (gethash n *unit-variables*)) names))
	 (lambdas '())
	 (statements '()))
    (when (and names (truthy (funcall (root-value "module-declarative?") module)))
      (push (list (core "%guile-fix!") (quoted module) (quoted names)) statements))
    (dolist (x items)
      (let ((core (compile-tree-il x))
	    (v (and (eq (node-type x) :toplevel-define) (eq (node-module x) module)
		    (gethash (node-field x 2) *unit-variables*))))
	(if (null v)
	    (push core statements)
	    ;; (%guile-define! 'module 'name value): the value's properties
	    ;; are noted as it is defined, so that V is bound to a lambda
	    (destructuring-bind (define mod name value) core
	      (let ((inner value))
		(loop while (and (consp inner) (eq (car inner) (core "%guile-with-meta")))
		      do (setq inner (second inner)))
		;; the procedures first, as in Guile's modules: making one
		;; does nothing, and none is used before it's made
		(if (and (consp inner) (eq (car inner) (core "lambda")))
		    (push (list (core "set!") v inner) lambdas)
		    (push (list (core "set!") v inner) statements))
		(push (list define mod name (subst v inner value :test #'eq)) statements))))))
    (if (null variables)
	(cons (core "begin") (nreconc lambdas (nreverse statements)))
	(cons (list (core "lambda") variables (cons (core "begin") (nreconc lambdas (nreverse statements))))
	      (mapcar (constantly (quoted (ssym "%letrec*-undefined"))) variables)))))

(defun eval-unit (core kept module)
  "Run CORE, a UNIT-CORE of MODULE's, compiled into KEPT (an INCREMENTAL-CACHE) if there is one."
  (if kept
      (progn (note-last-form kept t)
	     (eval-core-keeping core kept module))
      (eval-translated (translate-unit core module))))

(defun expand-file-forms (filename text)
  "The forms of TEXT, FILENAME's, expanded as compile-file does: a list of
(tree . the module current after it).  NIL if one can't be so, or needs
what an earlier one does when it runs."
  (handler-case
      (let ((expanded '()) (*guile-fold-case* nil) (*curly-infix* nil) (*bracket-lists* nil))
	(call-with-guile-catch
	 (lambda ()
	   (map-load-forms
	    (lambda (form &rest position)
	      (declare (ignore position))
	      (push (cons (expand-to-compile form) *current-module*) expanded))
	    filename text)))
	(nreverse expanded))
    ((or error guile-throw) (e)
      (when *trace-cache* (format *trace-output* "~&;; ~A form by form: ~A~%" filename e))
      nil)))

(defun load-as-unit (filename text kept kind)
  "Load TEXT, FILENAME's, as one unit, if it can be: the last form's value
and true.  Else NIL and NIL, with nothing of it run."
  (when (or (not (file-units-p)) (> (length text) *unit-text-limit*))
    (return-from load-as-unit (values nil nil)))
  (let* ((module *current-module*)
	 (expanded (expand-file-forms filename text))
	 (last (cdr (car (last expanded)))))
    (flet ((give-up (why)
	     (when *trace-cache* (format *trace-output* "~&;; ~A form by form: ~A~%" filename why))
	     (setq *current-module* module)
	     (return-from load-as-unit (values nil nil))))
      (unless expanded (give-up "not expanded"))
      (unless (fixed-definitions-p last kind text) (give-up "its definitions may change"))
      ;; what changes the module (define-module, or what define-library
      ;; begins with) runs first, apart: code can refer to the module only
      ;; once there is one
      (let* ((changes (loop for (nil . m) in expanded for i from 0
			    for before = module then after
			    for after = m
			    unless (eq before after) maximize i))
	     (changing (and changes (tree-items (car (nth changes expanded)))))
	     (definition (position :toplevel-define changing :key #'node-type))
	     (first (append (mapcar #'car (subseq expanded 0 (or changes 0))) (subseq changing 0 definition)))
	     (items (append (and definition (nthcdr definition changing))
			    (loop for (tree) in (nthcdr (if changes (1+ changes) 0) expanded)
				  append (tree-items tree)))))
	(when (null items) (give-up "nothing in it"))
	(let ((core (unit-core items last)))
	  (when (> (qsx::tree-size core) *unit-size-limit*) (give-up "too big"))
	  (setq *current-module* module)
	  (loop for tree in first
		do (when kept (note-last-form kept nil))
		   (if kept (eval-keeping tree kept) (primitive-eval tree)))
	  (setq *current-module* last)
	  (values (eval-unit core kept last) t))))))
