; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-
;;;; cpspecialize: copies of a procedure for the procedures passed to it.
;;;;
;;;;   (define (count p l)
;;;;     (let loop ((l l) (n 0))
;;;;       (cond ((null? l) n) ((p (car l)) (loop (cdr l) (+ n 1))) (else (loop (cdr l) n)))))
;;;;   (count (lambda (x) (< x k)) l)
;;;;
;;;; In COUNT, p is a call of an unknown procedure: through the function
;;;; object, its type unknown, and a site where a continuation may be
;;;; captured.  At the call of COUNT the procedure is known.  This pass,
;;;; after cp0 has run once (OPTIMIZE-CORE, src/cp0.lisp), gives such a
;;;; call a copy of COUNT without the parameter, in whose body p is the
;;;; procedure itself:
;;;;
;;;;   ((lambda (p1) (letrec ((count1 (lambda (l) ... (p1 (car l)) ...))) (count1 l)))
;;;;    (lambda (x) (< x k)))
;;;;
;;;; and cp0 runs again, to inline p1 where it's small.  A primitive, or a
;;;; procedure of the form's own that the letrec of COUNT can see too, needs
;;;; no variable, and all calls with the same ones share a copy, a further
;;;; binding of that letrec.
;;;;
;;;; A copy is made if
;;;;
;;;;  - the called procedure is known: bound once and for all to a lambda of
;;;;    as many parameters as the call has arguments, not too big;
;;;;  - the argument is a lambda expression, a variable known to be bound to
;;;;    one, a primitive, or an imported procedure cp0 can inline;
;;;;  - the parameter is never assigned, and is called in the body, or
;;;;    passed on where it's called: to a known procedure or to a primitive
;;;;    that calls it (map, for-each, ...);
;;;;  - a procedure that calls itself passes the parameter on as it is.  (A
;;;;    procedure in continuation-passing style makes a new one for each
;;;;    call: there would be no end of copies.)
;;;;
;;;; An argument that isn't such a procedure but makes one, a call of
;;;; (define (row->func n) (lambda (row) ...)) say, is inlined first: what
;;;; it does before the lambda expression goes around the call, in the
;;;; order it was in.  The same goes for a let's variable that's called.
;;;; Such a made procedure isn't itself copied: it closes over what its
;;;; maker bound, and copies closing over that and an argument's variables
;;;; besides cost more than the direct calls save (the graphs benchmark).
;;;;
;;;; In a copy of a procedure, no other copy of the same procedure is made,
;;;; so the copying ends; *SPECIALIZE-BUDGET* bounds what it adds.
;;;;
;;;; Soundness: the copy's variables are renamed, and what it refers to
;;;; outside itself is visible where it's put, since the original is.  The
;;;; argument is evaluated once, before the call, as it was; a parameter
;;;; keeps its identity, as it's a variable bound to that one procedure.
;;;;
;;;; QUASISCHEME_SPECIALIZE=0 turns the pass off.  It's all portable: a
;;;; direct call in core Scheme is one in every Lisp's code.

(in-package "QUASISCHEME-PSYNTAX")

(defvar *specialize* :unset
  "Whether to specialize: QUASISCHEME_SPECIALIZE=0 says not.")

#+sbcl (pushnew (lambda () (setq *specialize* :unset)) sb-ext:*init-hooks*)

(defun specialize-p ()
  (when (eq *specialize* :unset)
    (setq *specialize* (not (equal (uiop:getenv "QUASISCHEME_SPECIALIZE") "0"))))
  *specialize*)

(defparameter *specialize-size-limit* 400
  "The largest procedure, in conses, that is copied.")

(defparameter *specialize-budget* 3000
  "How many conses of copies a top-level form may get, beyond its own size.")

(defvar *specializations* 0 "How many copies have been made, for the tests.")

(defstruct (spec-scope (:constructor make-spec-scope (depth)))
  "A letrec of lambdas being walked: how deep it is, the copies to add to
it, and which procedure and arguments each is for."
  depth (extra '()) (copies '()))

(defun replace-variables (e alist)
  "E with each variable that is a key of ALIST replaced by its value."
  (labels ((walk (e)
	     (cond ((symbolp e) (let ((r (assoc e alist :test #'eq))) (if (and r e) (cdr r) e)))
		   ((atom e) e)
		   ((quote-p e) e)
		   ;; conses, not a list: (a b . rest) is a lambda's formals
		   (t (cons (walk (car e)) (walk-rest (cdr e))))))
	   (walk-rest (l) (if (atom l) (walk l) (cons (walk (car l)) (walk-rest (cdr l))))))
    (walk e)))

(defun called-by-primitive-p (name i)
  (let ((entry (assoc name *dx-procedure-arguments* :test #'string=)))
    (and entry (member i (cdr entry)))))

(defun cpspecialize (form)
  "FORM, cp0's output, with calls that pass known procedures made calls of
copies.  Second value: whether there are any.  *VI* is FORM's."
  (let ((lambdas (make-hash-table :test 'eq))	; known procedure's variable -> its lambda
	(scopes (make-hash-table :test 'eq))	; ... -> the SPEC-SCOPE it's bound in, if one
	(depths (make-hash-table :test 'eq))	; ... -> how deep it's bound
	(uses (make-hash-table :test 'eq))	; ... -> a list: is each parameter worth it?
	(depth 0)
	(active '())				; the procedures whose copy this is in
	(makes '())				; the procedures made here (MADE)
	(local-copies '())			; ((procedure . arguments) . copy), in this copy
	(budget (+ *specialize-budget* (tree-size form)))
	(changed nil))
    (labels
	((candidate (v init &optional scope)
	   (when (and (not (assigned-p v)) (cp-lambda-p init) (proper-list-p (cadr init)))
	     (setf (gethash v lambdas) init (gethash v scopes) scope (gethash v depths) depth)))

	 ;; Is parameter number I of the known procedure V one to copy for?
	 (useful-p (v i)
	   (multiple-value-bind (known found) (gethash v uses)
	     (let ((known (if found
			      known
			      (setf (gethash v uses)
				    (make-list (length (cadr (gethash v lambdas))) :initial-element :unknown)))))
	       (when (eq (nth i known) :unknown)
		 (setf (nth i known) nil)	; while it's being found out
		 (setf (nth i known) (parameter-useful-p v i)))
	       (nth i known))))
	 (parameter-useful-p (v i)
	   (let* ((l (gethash v lambdas)) (p (nth i (cadr l))))
	     (and (not (assigned-p p)) (called-p p (cddr l) v i))))
	 ;; Is the variable P called in FORMS, or passed to where it is?  Not
	 ;; if a call of the procedure SELF has something else at place I.
	 (called-p (p forms &optional self i)
	   (let ((called nil) (constant t))
	     (labels ((walk (e)
			(cond ((atom e))
			      ((quote-p e))
			      ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
			       (case (cp-keyword (car e))
				 (:lambda (mapc #'walk (cddr e)))
				 (:case-lambda (dolist (c (cdr e)) (mapc #'walk (cdr c))))
				 ((:letrec :letrec*)
				  (when (vi-lambda-letrec (vi (car (car (cadr e)))))
				    (dolist (b (cadr e))
				      (unless (gethash (car b) lambdas) (candidate (car b) (cadr b)))))
				  (dolist (b (cadr e)) (walk (cadr b)))
				  (mapc #'walk (cddr e)))
				 (t (mapc #'walk (cdr e)))))
			      (t
			       (cond ((eq (car e) p) (setq called t))
				     ((and self (eq (car e) self))
				      (unless (eq (nth i (cdr e)) p) (setq constant nil)))
				     ((symbolp (car e))
				      (loop for a in (cdr e) for j from 0
					    when (eq a p)
					      do (let ((name (primitive-call-name e))
						       (l (gethash (car e) lambdas)))
						   (when (or (and name (called-by-primitive-p name j))
							     (and l (= (length (cadr l)) (length (cdr e)))
								  (useful-p (car e) j)))
						     (setq called t))))))
			       (mapc #'walk e)))))
	       (mapc #'walk forms)
	       (and called constant))))

	 (procedure-argument-p (a)
	   (cond ((symbolp a)
		  (or (gethash a lambdas)
		      (cp-primitive-p a)
		      (and a (not (vi a)) (eq (first (library-inline a)) :lambda))))
		 (t (cp-lambda-p a))))

	 ;; What E's value is, if it's a lambda expression inside lets, letrecs
	 ;; and begins; and what puts those around another expression.
	 (unwrapped (e)
	   (flet ((inside (forms rebuild)
		    (multiple-value-bind (l wrap) (unwrapped (car (last forms)))
		      (and l (values l (lambda (x) (funcall rebuild (append (butlast forms) (list (funcall wrap x)))))))))
		  (let-p (e)
		    (and (cp-lambda-p (car e)) (proper-list-p (cadr (car e)))
			 (= (length (cadr (car e))) (length (cdr e))))))
	     (cond ((atom e) nil)
		   ((cp-lambda-p e) (values e #'identity))
		   ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		    (case (cp-keyword (car e))
		      (:begin (inside (cdr e) (lambda (forms) (cons (car e) forms))))
		      ((:letrec :letrec*)
		       (inside (cddr e) (lambda (forms) (list* (car e) (cadr e) forms))))))
		   ((let-p e)
		    (inside (cddr (car e))
			    (lambda (forms) (cons (list* (car (car e)) (cadr (car e)) forms) (cdr e))))))))
	 ;; The same of a call of a known procedure whose value is a lambda
	 ;; expression: the call, inlined.
	 (made (e)
	   (let ((l (and (consp e) (symbolp (car e)) (gethash (car e) lambdas))))
	     (when (and l (= (length (cadr l)) (length (cdr e))) (not (member (car e) active))
			(<= (tree-size l) (min *specialize-size-limit* budget))
			(unwrapped (cons (list* (car l) (cadr l) (cddr l)) (cdr e))))
	       (decf budget (tree-size l))
	       (push (car e) active)
	       (let ((copy (walk (alpha-copy l))))
		 (pop active)
		 (setq changed t)
		 (unwrapped (cons copy (cdr e)))))))
	 ;; ARGS, a call's or a let's, each one that makes a procedure, at a
	 ;; place WANTED says yes to, now that procedure; and what puts the
	 ;; rest of the making around the call.  All is done in the order it
	 ;; was, left to right: what's before such an argument is bound to a
	 ;; variable before it, unless it's no matter when.
	 (with-made (args wanted)
	   (let* ((wrappers '())
		  (made (loop for a in args for i from 0
			      collect (and (consp a) (not (cp-lambda-p a)) (funcall wanted i)
					   (multiple-value-bind (l wrap) (unwrapped a)
					     (unless l (multiple-value-setq (l wrap) (made a)))
					     (and l (cons l wrap))))))
		  (last (position nil made :test-not #'eq :from-end t)))
	     (values (loop for a in args for m in made for i from 0
			   collect (cond (m (push (cdr m) wrappers) (car m))
					 ((or (null last) (> i last) (quote-p a) (cp-lambda-p a)
					      (and (atom a) (not (assigned-p a))))
					  a)
					 (t (let ((v (make-lexical "a")) (a a) (info (make-vi)))
					      (setf (vi-binds info) 1 (vi-kind info) :param (gethash v *vi*) info)
					      (push (lambda (e) (list (list (sym "lambda") (list v) e) a)) wrappers)
					      v))))
		     (lambda (e) (dolist (w wrappers e) (setq e (funcall w e)))))))

	 (find-copy (v key scope)
	   (flet ((same (c) (and (eq (car (car c)) v) (equal (cdr (car c)) key))))
	     (cdr (or (find-if #'same local-copies)
		      (and scope (find-if #'same (spec-scope-copies scope)))))))

	 ;; The lambda L without the parameters at the places in KEY, ((place
	 ;; . variable) ...), whose variables they are in the body instead.
	 (copy-lambda (l key)
	   (let ((l (alpha-copy l)))
	     (list* (car l)
		    (loop for p in (cadr l) for i from 0 unless (assoc i key) collect p)
		    (replace-variables (cddr l) (loop for (i . v) in key collect (cons (nth i (cadr l)) v))))))

	 (call-copy (copy key args)
	   (cons copy (loop for a in args for i from 0 unless (assoc i key) collect a)))

	 (specialized (e)
	   ;; the call E, its parts walked, or what replaces it
	   (let* ((v (car e)) (l (gethash v lambdas)))
	     (cond ((or (null l) (/= (length (cadr l)) (length (cdr e))) (member v makes)) e)
		   ;; in a copy of it: perhaps a call of that one
		   ((or (member v active) (> (tree-size l) (min *specialize-size-limit* budget)))
		    (specialized-call e))
		   (t (multiple-value-bind (args wrap) (with-made (cdr e) (lambda (i) (useful-p v i)))
			(funcall wrap (specialized-call (cons v args))))))))
	 (specialized-call (e)
	   (let* ((v (car e)) (args (cdr e)) (l (gethash v lambdas)) (scope (gethash v scopes)))
	     (if (notany #'procedure-argument-p args)
		 e
		 (let ((places (loop for a in args for i from 0
				     when (and (procedure-argument-p a) (useful-p v i)) collect i)))
		   (if (null places)
		       e
		       (specialize-at e v args l scope places))))))
	 (specialize-at (e v args l scope places)
	   (let* ((variables '())
		  (key (loop for i in places for a = (nth i args)
			     collect (cons i (if (symbolp a)
						 a
						 (let ((k (fresh-variable (nth i (cadr l)))))
						   (push (cons k a) variables)
						   k)))))
		  (copy (and (null variables) (find-copy v key scope)))
		  (size (tree-size l)))
	     (cond
	       (copy (call-copy copy key args))
	       ((or (member v active) (> size *specialize-size-limit*) (> size budget)) e)
	       (t
		(decf budget size)
		(incf *specializations*)
		(setq changed t)
		(let ((copy (fresh-variable v)) (new (copy-lambda l key)))
		  (cond
		    ;; seen from the procedure's own letrec: a binding there
		    ((and scope (null variables)
			  (loop for (nil . a) in key
				always (or (not (vi a)) (<= (gethash a depths) (spec-scope-depth scope)))))
		     (push (cons (cons v key) copy) (spec-scope-copies scope))
		     (let ((depth-here depth) (local-here local-copies))
		       (setq depth (spec-scope-depth scope) local-copies '())
		       (push v active)
		       (push (list copy (walk new)) (spec-scope-extra scope))
		       (pop active)
		       (setq depth depth-here local-copies local-here))
		     (call-copy copy key args))
		    (t
		     (incf depth)
		     (loop for (k . a) in variables do (candidate k a))
		     (push (cons (cons v key) copy) local-copies)
		     (push v active)
		     (let ((new (walk new)))
		       (pop active)
		       (pop local-copies)
		       (decf depth)
		       (let ((body (list (sym "letrec") (list (list copy new)) (call-copy copy key args))))
			 (if variables
			     (cons (list (sym "lambda") (mapcar #'car variables) body) (mapcar #'cdr variables))
			     body))))))))))

	 (walk-body (forms) (mapcar #'walk forms))
	 (walk (e)
	   (cond ((atom e) e)
		 ((and (symbolp (car e)) (not (vi (car e))) (cp-keyword (car e)))
		  (case (cp-keyword (car e))
		    ((:quote :primitive) e)
		    ((:set! :define) (list (car e) (cadr e) (walk (caddr e))))
		    (:lambda (incf depth)
		     (prog1 (list* (car e) (cadr e) (walk-body (cddr e))) (decf depth)))
		    (:case-lambda (incf depth)
		     (prog1 (cons (car e) (mapcar (lambda (c) (cons (car c) (walk-body (cdr c)))) (cdr e)))
		       (decf depth)))
		    ((:letrec :letrec*)
		     (incf depth)
		     (let ((scope (and (cadr e) (vi-lambda-letrec (vi (car (car (cadr e))))) (make-spec-scope depth))))
		       (when scope
			 (dolist (b (cadr e)) (candidate (car b) (cadr b) scope)))
		       (let ((bindings (mapcar (lambda (b) (list (car b) (walk (cadr b)))) (cadr e)))
			     (body (walk-body (cddr e))))
			 (decf depth)
			 (list* (car e) (append bindings (and scope (reverse (spec-scope-extra scope)))) body))))
		    (t (cons (car e) (walk-body (cdr e))))))
		 ;; a let
		 ((and (cp-lambda-p (car e)) (proper-list-p (cadr (car e)))
		       (= (length (cadr (car e))) (length (cdr e))))
		  (multiple-value-bind (inits wrap)
		      (with-made (walk-body (cdr e))
			(lambda (i) (let ((v (nth i (cadr (car e)))))
				      (and (not (assigned-p v)) (called-p v (cddr (car e)))))))
		    (incf depth)
		    (loop for v in (cadr (car e)) for a in inits for old in (cdr e)
			  do (candidate v a)
			     (when (and (cp-lambda-p a) (not (cp-lambda-p old))) (push v makes)))
		    (prog1 (funcall wrap (cons (list* (car (car e)) (cadr (car e)) (walk-body (cddr (car e)))) inits))
		      (decf depth))))
		 ((symbolp (car e)) (specialized (cons (car e) (walk-body (cdr e)))))
		 (t (walk-body e)))))
      (let ((new (walk form)))
	(values (if changed new form) changed)))))
