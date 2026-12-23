; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-PSYNTAX -*-

;;;; Continuations that are only returned to.
;;;;
;;;; (call/cc (lambda (k) body)): where BODY calls K as the last thing it
;;;; does, as an early exit from a loop often is, that call only returns,
;;;; and (k x) is x:
;;;;
;;;;   (call/cc (lambda (return)
;;;;     (let loop ((l l))
;;;;       (cond ((null? l) #f) ((p (car l)) (return (car l))) (else (loop (cdr l)))))))
;;;;
;;;; The loop's body is in tail position of the call/cc since every call of
;;;; the loop is.  The same goes for a procedure's parameter that is always its caller's
;;;; own continuation: each call of it is a tail call that passes it a
;;;; call/cc's K, or such a parameter of the caller's, whose continuation
;;;; the call is in.  When no other use of K is left, there's no call/cc
;;;; either.  (ctak and fibc in bench/ are made of these.)
;;;;
;;;; A small procedure that some calls pass their own continuation and
;;;; others another is copied for the first.
;;;;
;;;; A pass over the core forms of CC-TRANSFORM, before the rest: it takes
;;;; core Scheme and gives it.

(in-package "QUASISCHEME-PSYNTAX")

(defun call/cc-lambda (e)
  "The (lambda (k) body) of E, a call of call/cc with one, or NIL."
  (and (consp e) (consp (cdr e)) (null (cddr e)) (lambda-form-p (cadr e))
       (let ((formals (cadr (cadr e))))
	 (and (consp formals) (null (cdr formals)) (symbolp (car formals))))
       (or (member (primitive-name (car e)) '("call-with-current-continuation" "call/cc") :test #'equal)
	   ;; --racket's, given no prompt tag
	   (and (scheme-symbol-p (car e))
		(member (qs:scheme-symbol-name (car e))
			'("racket:call-with-current-continuation" "racket:call/cc"
			  "racket:call-with-escape-continuation" "racket:call/ec")
			:test #'string=)))
       (cadr e)))

(defun contains-call/cc-p (e)
  (cond ((atom e) nil)
	((quote-form-p e) nil)
	((call/cc-lambda e) t)
	(t (loop while (consp e) thereis (contains-call/cc-p (pop e))))))

(defparameter *continuation-clone-size* 300
  "The largest lambda, in conses, copied for the calls that pass it their
own continuation, when others don't.")

(defparameter *continuation-clones* 20
  "The most such copies in a top-level form.")

(defun return-continuations (form)
  "FORM with the calls of continuations that only return made returns."
  (if (contains-call/cc-p form)
      (let ((clones (make-hash-table :test 'equal)))
	;; a copy's own calls may want another: each time round, copies
	;; of what the last one's call
	(loop
	  (multiple-value-bind (new cloned)
	      (let ((*safe-procedures* nil) (*known-procedures* nil))
		(find-safe-procedures form)	; which finds the known procedures
		(return-continuations-1 form (or *known-procedures* (make-hash-table :test 'eq)) clones))
	    (unless cloned (return new))
	    (setq form new))))
      form))

(defun variables-bound-once (form)
  "A table of the variables FORM binds once and never assigns."
  (let ((bound (make-hash-table :test 'eq)))
    (labels ((bind (v) (setf (gethash v bound) (if (gethash v bound) :again :once)))
	     (walk (e)
	       (cond ((atom e))
		     ((quote-form-p e))
		     ((lambda-form-p e) (mapc #'bind (formal-variables (cadr e))) (walk (caddr e)))
		     ((keyword-p (car e) "CASE-LAMBDA")
		      (dolist (c (cdr e)) (mapc #'bind (formal-variables (car c))) (walk (cadr c))))
		     ((keyword-p (car e) "LETREC")
		      (dolist (b (cadr e)) (bind (car b)) (walk (cadr b)))
		      (walk (caddr e)))
		     ((keyword-p (car e) "SET!") (setf (gethash (cadr e) bound) :again) (walk (caddr e)))
		     (t (loop while (consp e) do (walk (pop e)))))))
      (walk form))
    (maphash (lambda (v times) (when (eq times :again) (remhash v bound))) bound)
    bound))

(defun return-continuations-1 (form procedures clones)
  "RETURN-CONTINUATIONS, PROCEDURES the known procedures' variables ->
their lambdas; or, second value true, FORM with copies of procedures
(CLONES, (procedure . parameters) -> copy's variable) to do it again to."
  (let ((once (variables-bound-once form))
	(returned (make-hash-table :test 'eq)) ; parameter -> true while always the caller's continuation
	(live (make-hash-table :test 'eq))     ; K or such a parameter -> true if used otherwise
	(letrec-bound (make-hash-table :test 'eq))
	(within (make-hash-table :test 'eq))   ; known procedure -> what each call of it returns to
	(passed '())			       ; (K . parameter it's passed as)
	(copies '())			       ; (procedure copy lambda) made this time
	(pass :find) (changed nil) (cloned nil))
    ;; A PLACE is NIL for an expression not in tail position; else (KS), KS
    ;; the call/ccs' variables and the known procedures' parameters whose
    ;; values, if they're the caller's continuation, are its continuation:
    ;; :ALL until a call of the procedure it's in says otherwise.
    (labels ((proper-parameters (l)
	       (let ((formals (cadr l))) (and (listp formals) (null (cdr (last formals))) formals)))
	     (strike (v) (when (remhash v returned) (setq changed t)))
	     (returns-p (v place)
	       ;; whether V holds the continuation of what's at PLACE
	       (and place (symbolp v) (gethash v returned)
		    (or (eq (car place) :all) (member v (car place) :test #'eq))
		    t))
	     (clone (f args place)
	       ;; the copy of known procedure F for a call that passes some
	       ;; parameters its own continuation, which others don't
	       (let* ((l (gethash f procedures))
		      (own (loop for p in (cadr l) for a in args
				 when (and (gethash p once) (not (gethash p returned)) (returns-p a place))
				   collect p))
		      (key (cons f own)))
		 (cond ((null own) nil)
		       ((gethash key clones))
		       ((and (gethash f letrec-bound) (< (hash-table-count clones) *continuation-clones*)
			     (<= (tree-size l) *continuation-clone-size*))
			(let ((copy (fresh-from f)))
			  (push (list f copy (rename-binders l)) copies)
			  (setf (gethash key clones) copy))))))
	     (within-too (v place)
	       ;; PLACE, and V's extent
	       (if (and place (listp (car place))) (list (cons v (car place))) (or place (list (list v)))))
	     (called (f place)
	       ;; known procedure F is called at PLACE
	       (let ((old (gethash f within '(:all))) (ks (if place (car place) '())))
		 (unless (eq ks :all)
		   (let ((new (if (eq (car old) :all) ks (intersection (car old) ks :test #'eq))))
		     (when (or (eq (car old) :all) (/= (length new) (length (car old))))
		       (setf (gethash f within) (list new) changed t))))))
	     (value (e)			; a variable's, wherever it goes
	       (when (symbolp e)
		 (let ((l (gethash e procedures)))
		   (when l (called e nil) (mapc #'strike (formal-variables (cadr l)))))
		 (when (eq pass :live) (setf (gethash e live) t)))
	       e)
	     (walk-all (es) (mapcar (lambda (e) (walk e nil)) es))
	     (bind (v x)			; X, V's value
	       (if (and (lambda-form-p x) (eq (gethash v procedures) x))
		   `(,(car x) ,(cadr x)
		     ,(walk (caddr x) (reduce (lambda (place p) (within-too p place)) (proper-parameters x)
					      :initial-value (gethash v within '(:all)))))
		   (walk x nil)))
	     (walk (e place)		; PLACE NIL: not in tail position
	       (cond
		 ((atom e) (value e))
		 ((quote-form-p e) e)
		 ((keyword-p (car e) "PRIMITIVE") e)
		 ((lambda-form-p e) `(,(car e) ,(cadr e) ,(walk (caddr e) nil)))
		 ((keyword-p (car e) "CASE-LAMBDA")
		  `(,(car e) ,@(mapcar (lambda (c) (list (car c) (walk (cadr c) nil))) (cdr e))))
		 ((and (call/cc-lambda e) (gethash (car (cadr (cadr e))) once))
		  (let* ((l (cadr e)) (k (car (cadr l)))
			 (body (walk (caddr l) (within-too k (or place (list '()))))))
		    (if (and (eq pass :rewrite) (not (gethash k live)))
			body
			`(,(car e) (,(car l) ,(cadr l) ,body)))))
		 ((let-form-p e)
		  (let ((values (mapcar #'bind (cadr (car e)) (cdr e))))
		    `((,(car (car e)) ,(cadr (car e)) ,(walk (caddr (car e)) place)) ,@values)))
		 ((keyword-p (car e) "IF")
		  `(,(car e) ,(walk (cadr e) nil) ,@(mapcar (lambda (x) (walk x place)) (cddr e))))
		 ((keyword-p (car e) "BEGIN")
		  `(,(car e) ,@(loop for (x . more) on (cdr e) collect (walk x (if more nil place)))))
		 ((or (keyword-p (car e) "SET!") (keyword-p (car e) "DEFINE"))
		  `(,(car e) ,(cadr e) ,@(when (cddr e) (list (bind (cadr e) (caddr e))))))
		 ((keyword-p (car e) "LETREC")
		  (let* ((bindings (mapcar (lambda (b) (list (car b) (bind (car b) (cadr b)))) (cadr e)))
			 (body (walk (caddr e) place))
			 ;; every call of what it binds has been seen now
			 (new (remove-if-not (lambda (c) (assoc (car c) bindings :test #'eq)) copies)))
		    (setq copies (set-difference copies new))
		    `(,(car e) (,@bindings ,@(mapcar #'cdr new)) ,body)))
		 ;; K called with one value where it only returns
		 ((and (returns-p (car e) place) (consp (cdr e)) (null (cddr e)))
		  (let ((x (walk (cadr e) place)))
		    (if (eq pass :rewrite) x (list (car e) x))))
		 ((and (symbolp (car e)) (gethash (car e) procedures)
		       (proper-parameters (gethash (car e) procedures))
		       (= (length (cdr e)) (length (cadr (gethash (car e) procedures)))))
		  (when (eq pass :clone)
		    (let ((copy (clone (car e) (cdr e) place)))
		      (when copy
			(setq cloned t)
			(return-from walk (cons copy (mapcar (lambda (a) (walk a nil)) (cdr e)))))))
		  (called (car e) place)
		  (cons (car e)
			(loop for a in (cdr e) for p in (cadr (gethash (car e) procedures))
			      collect (cond ((and (gethash p returned) (returns-p a place))
					     (when (eq pass :live) (push (cons a p) passed))
					     (if (and (eq pass :rewrite) (not (gethash p live)))
						 `(,(sym "quote") ,qs:false)
						 a))
					    (t (strike p) (walk a nil))))))
		 (t (walk-all e))))
	     (find-continuations (e)
	       (cond ((or (atom e) (quote-form-p e)))
		     (t (when (keyword-p (car e) "LETREC")
			  (dolist (b (cadr e)) (setf (gethash (car b) letrec-bound) t)))
			(let ((l (call/cc-lambda e)))
			  (when (and l (gethash (car (cadr l)) once))
			    (setf (gethash (car (cadr l)) returned) t)))
			(loop while (consp e) do (find-continuations (pop e)))))))
      (find-continuations form)
      (maphash (lambda (f l) (declare (ignore f))
		 (dolist (v (proper-parameters l))
		   (when (gethash v once) (setf (gethash v returned) t))))
	       procedures)
      (loop do (setq changed nil) (walk form nil) while changed)
      (setq pass :clone)
      (let ((new (walk form nil)))
	(when cloned (return-from return-continuations-1 (values new t))))
      (setq pass :live)
      (walk form nil)
      (loop while (loop for (k . p) in passed
			  thereis (and (gethash p live) (not (gethash k live)) (setf (gethash k live) t))))
      (setq pass :rewrite)
      (walk form nil))))
