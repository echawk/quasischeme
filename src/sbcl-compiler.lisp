; -*- Mode: Lisp; Syntax: Common-Lisp; Package: SB-C -*-

;;;; SBCL's compiler, as it compiles big generated code.
;;;;
;;;; SB-C::SELECT-TAGGING (src/compiler/select-tagging.lisp, SBCL 2.6.9,
;;;; sbcl/sbcl at tag sbcl-2.6.9) and SB-C::MAP-ALL-DESTS (ir1util.lisp),
;;;; which it calls for every reference of every variable an argument
;;;; flows from, keep what they have seen in lists searched with MEMQ: a
;;;; function of a few thousand local functions (a macro's expansion,
;;;; INTERCAL's programs through Racket's intercal) took minutes there, 90%
;;;; of the time in MEMQ.  The same algorithms with sets that become hash
;;;; tables as they grow; nothing else changes.  Only where SBCL's
;;;; functions take the arguments the copies do and what they call is
;;;; there (2.6.9's source is what they follow).

#+sbcl
(in-package "SB-C")

;;; (SB-C is locked: unlocked while this file compiles and loads)
#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-ext:unlock-package "SB-C"))

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; SBCL's macros these use, which its build has but its image doesn't
  ;; (src/compiler/macros.lisp): DO-BLOCKS without ENDS, DO-NODES without
  ;; RESTART-P, POSITION-OR-LOSE; and the mv-let functional kind's bit,
  ;; which FUNCTIONAL-KIND-EQ tests
  (defmacro qs-do-blocks ((block-var component) &body body)
    (let ((n-component (gensym)) (n-tail (gensym)))
      `(let* ((,n-component ,component)
	      (,n-tail (component-tail ,n-component)))
	 (do ((,block-var (block-next (component-head ,n-component)) (block-next ,block-var)))
	     ((eq ,block-var ,n-tail) nil)
	   ,@body))))
  (defmacro qs-do-nodes ((node-var block) &body body)
    (let ((n-block (gensym)) (n-start (gensym)))
      `(do* ((,n-block ,block)
	     (,n-start (block-start ,n-block))
	     (,node-var (ctran-next ,n-start)
			(let ((next (node-next ,node-var)))
			  (if next (ctran-next next) (return)))))
	    (nil)
	 ,@body)))
  (defmacro qs-position-or-lose (&rest args)
    `(or (position ,@args) (error "shouldn't happen?")))
  (defparameter *qs-tagging-limit* 2000
    "The most tagged-or-untagged choices SELECT-TAGGING analyses in a component.")
  (defparameter *qs-mv-let-kind*
    (loop for i below 32
	  when (equal (decode-functional-kind-attributes (ash 1 i)) '(mv-let))
	    return (ash 1 i))))

#+sbcl
(when (and *qs-mv-let-kind*
	   ;; the two functions as this file's copies follow them, and what
	   ;; the copies call, whatever the release
	   (equal (mapcar #'princ-to-string (sb-kernel:%fun-lambda-list #'map-all-dests))
		  '("FUNCTION" "NODE" "&OPTIONAL" "(NTH-VALUE 0)"))
	   (equal (mapcar #'princ-to-string (sb-kernel:%fun-lambda-list #'select-tagging))
		  '("COMPONENT"))
	   (every (lambda (name) (let ((s (find-symbol name "SB-C"))) (and s (fboundp s))))
		  '("ADD-EDGE" "COMBINATION-ARG-TEMPLATE-POSITION" "COMBINATION-INFO"
		    "FUNCTIONAL-KIND" "LAMBDA-VARS" "LEAF-REFS" "LVAR-DEST" "LVAR-FUN-IS"
		    "MAKE-NET" "MAP-ALL-USES" "MIN-CUT" "NET-TABLE" "NET-TO"
		    "TAGGED-TEMPLATE-ARG-P" "TAGGED-TEMPLATE-RESULTS-P" "VOP-INFO-P"
		    "VOP-INFO-RELATED-ARGS")))
  (sb-ext:without-package-locks
    (handler-bind ((warning #'muffle-warning))
      (macrolet ((with-seen-set ((member-p note) &body body)
		   ;; MEMBER-P and NOTE on a set of objects: a list, made a hash
		   ;; table past 32 members
		   (let ((list (gensym "LIST")) (table (gensym "TABLE")) (n (gensym "N")))
		     `(let ((,list '()) (,table nil) (,n 0))
			(declare (fixnum ,n))
			(flet ((,member-p (x)
				 (if ,table (gethash x ,table) (memq x ,list)))
			       (,note (x)
				 (cond (,table (setf (gethash x ,table) t))
				       ((< ,n 32) (push x ,list) (incf ,n))
				       (t (setf ,table (make-hash-table :test 'eq))
					  (dolist (y ,list) (setf (gethash y ,table) t))
					  (setf (gethash x ,table) t)))))
			  (declare (ignorable #',member-p #',note))
			  ,@body)))))

	(defun map-all-dests (function node &optional (nth-value 0))
	  (declare (dynamic-extent function))
	  (with-seen-set (seen-p note-seen)
	    (labels ((call (node lvar nth-value)
		       (let ((continue (funcall function node lvar nth-value)))
			 (when continue
			   (when (valued-node-p node)
			     (recurse node (if (eq continue t)
					       0
					       continue))))))
		     (recurse-node (node lvar nth-value)
		       (cond ((and (combination-p node)
				   ;; Only the first value is used
				   (and nth-value
					(> nth-value 0))))
			     ((and (basic-combination-p node)
				   (eq (basic-combination-kind node) :local)
				   (not (seen-p node)))
			      (note-seen node)
			      (let ((fun (combination-lambda node)))
				(flet ((map-var (var)
					 (loop for ref in (leaf-refs var)
					       do
					       (recurse ref 0))))
				  (if (logtest (functional-kind fun) *qs-mv-let-kind*)
				      (if nth-value
					  (map-var (or (nth nth-value (lambda-vars fun))
						       (return-from recurse-node)))
					  (mapc #'map-var (lambda-vars fun)))
				      (map-var
				       (nth (qs-position-or-lose lvar
							      (basic-combination-args node))
					    (lambda-vars fun)))))))
			     ((and (combination-p node)
				   (lvar-fun-is (combination-fun node) '(values)))
			      (let* ((next-lvar (node-lvar node))
				     (next-dest (and next-lvar
						     (lvar-dest next-lvar))))
				(when next-dest
				  (recurse-node next-dest next-lvar
						(position lvar (combination-args node))))))
			     (t
			      (call node lvar nth-value))))
		     (recurse (node nth-value)
		       (let ((lvar (node-lvar node)))
			 (when lvar
			   (let ((dest (lvar-dest lvar)))
			     (recurse-node dest lvar nth-value))))))
	      (recurse node nth-value))))

	(defun select-tagging (component)
	  ;; a component with more choices than *QS-TAGGING-LIMIT*: each the
	  ;; tagged VOP, as the min cut makes it for a node on the tagged
	  ;; side (the analysis walks each choice's variables' references,
	  ;; quadratic in the component's size)
	  (let ((choices '()))
	    (qs-do-blocks (block component)
	      (qs-do-nodes (node block)
		(when (and (combination-p node) (consp (combination-info node)))
		  (push node choices))))
	    (when (> (length choices) *qs-tagging-limit*)
	      (dolist (node choices)
		(setf (combination-info node) (first (combination-info node))))
	      (return-from select-tagging nil)))
	  (let ((net (make-net)))
	    (qs-do-blocks (block component)
	      (qs-do-nodes (node block)
		(when (and (combination-p node)
			   (consp (combination-info node)))
		  (with-seen-set (seen-var-p note-var)
		    (with-seen-set (seen-lvar-p note-lvar)
		      (flet ((add-lvar (lvar)
			       (add-edge net lvar node 10)
			       (add-edge net node lvar 10))
			     (read-costs (lvar node)
			       (cond ((constant-lvar-p lvar)
				      (values 0 0))
				     ((combination-p node)
				      (let ((template (combination-info node)))
					(cond ((atom template)
					       (if (vop-info-p template)
						   (tagged-template-arg-p (combination-arg-template-position lvar node)
									  (combination-info node))
						   (values 1 0)))
					      ((/= (vop-info-related-args (car template)) -1)
					       (let ((pos (combination-arg-template-position lvar node)))
						 (if (logbitp pos (vop-info-related-args (car template)))
						     (values 0 0)
						     (tagged-template-arg-p pos (car template)))))
					      (t
					       ;; Flexible VOP, no costs
					       (values 0 0)))))
				     (t
				      (values 1 0)))))
			(loop for related fixnum = (vop-info-related-args (car (combination-info node)))
			      then (ash related -1)
			      for arg in (combination-args node)
			      do
			      (unless (or (constant-lvar-p arg)
					  (not (logbitp 0 related)))
				(add-lvar arg)
				(note-lvar arg)
				(let ((tagged 0)
				      (untagged 0))
				  (declare (fixnum tagged untagged))
				  (map-all-uses (lambda (use)
						  (cond ((combination-p use)
							 (let ((template (combination-info use)))
							   (unless (consp template)
							     (if (and (vop-info-p template)
								      (not (tagged-template-results-p template)))
								 (incf untagged)
								 (incf tagged)))))
							(t
							 (incf tagged))))
						arg
						:var-home
						(lambda (var)
						  (unless (seen-var-p var)
						    (note-var var)
						    (loop for ref in (leaf-refs var)
							  for lvar = (node-lvar ref)
							  do (when (and lvar
									(not (constant-lvar-p lvar)))
							       (map-all-dests
								(lambda (dest lvar nth-value)
								  (declare (ignorable nth-value))
								  (unless (seen-lvar-p lvar)
								    (note-lvar lvar)
								    (multiple-value-bind (tag untag) (read-costs lvar dest)
								      (incf tagged tag)
								      (incf untagged untag))
								    nil))
								ref))))))
				  (when (> tagged 0)
				    (add-edge net :source arg (* tagged 10)))
				  (when (> untagged 0)
				    (add-edge net arg :sink (* untagged 10))))))
			(let ((tagged 0)
			      (untagged 0)
			      (result (node-lvar node)))
			  (declare (fixnum tagged untagged))
			  (add-lvar result)
			  (map-all-dests
			   (lambda (dest lvar nth-value)
			     (declare (ignorable lvar nth-value))
			     (multiple-value-bind (tag untag) (read-costs lvar dest)
			       (incf tagged tag)
			       (incf untagged untag))
			     nil)
			   node)
			  (when (> tagged 0)
			    (add-edge net :source result (* tagged 10)))
			  (when (> untagged 0)
			    (add-edge net result :sink (* untagged 10))))))))))
	    (when (> (length (net-to net)) 0)
	      (let ((tagged-p (min-cut net)))
		(loop for node being the hash-key of (net-table net)
		      do
		      (when (combination-p node)
			(let ((info (combination-info node)))
			  (aver (listp info))
			  (setf (combination-info node)
				(if (funcall tagged-p node)
				    (first info)
				    (second info))))))))))))))

;;;; ASSIGNMENT-GROUP (sbcl/sbcl at tag sbcl-2.6.10, src/compiler/locall.lisp)
;;;;
;;;; New in 2.6.10: the functions that tail call each other and could be
;;;; made one function's labels are found for each function, by going over
;;;; the list of those found so far until none is added, with MEMQ: cubic
;;;; in their number.  800 local functions calling each other (a state
;;;; machine, a parser, the Gabriel benchmark takr2) took 30 s of a
;;;; compilation of 31.  The same set, each function visited once.  Only on
;;;; 2.6.10 itself: BLOCK-DELETE-P is a macro SBCL's image doesn't keep, so
;;;; its bit is written here (src/compiler/node.lisp there).
;;;; tests/run-sbcl-tests.lisp times such a form, so a later SBCL that
;;;; needs this again fails there.

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *qs-deleted-kind*
    (loop for i below 32
	  when (equal (decode-functional-kind-attributes (ash 1 i)) '(deleted))
	    return (ash 1 i)))
  (when (and *qs-deleted-kind*
	     (let ((version (lisp-implementation-version)))
	       (or (string= version "2.6.10")
		   (and (> (length version) 7) (string= version "2.6.10." :end1 7))))
	     (fboundp 'assignment-group)
	     (equal (mapcar #'princ-to-string (sb-kernel:%fun-lambda-list #'assignment-group)) '("FUN"))
	     (eql local-tn-limit 64))
    (pushnew :quasischeme-sbcl-2.6.10 *features*)))

#+(and sbcl quasischeme-sbcl-2.6.10)
(sb-ext:without-package-locks
  (handler-bind ((warning #'muffle-warning))
    (defun assignment-group (fun)
      (declare (type clambda fun))
      (labels ((deleted-p (node)	; NODE-TO-BE-DELETED-P
		 (let ((block (ctran-block (node-prev node))))
		   (or (logtest 8 (block-flags block)) ; BLOCK-DELETE-P
		       (logtest (functional-kind (block-home-lambda block)) *qs-deleted-kind*))))
	       (tail-callers (called)
		 ;; the candidates that CALLED is tail called from, each once
		 (let ((homes '()))
		   (dolist (ref (leaf-refs called) homes)
		     (let ((dest (node-dest ref)))
		       (when (and dest (node-tail-p dest) (not (deleted-p ref)) (not (deleted-p dest)))
			 (let ((home (node-home-lambda ref)))
			   (when (assignment-candidate-p home)
			     (pushnew home homes :test #'eq)))))))))
	(let ((direct (tail-callers fun)))
	  (if (null (remove fun direct :test #'eq))
	      (list fun)
	      (let ((callees (make-hash-table :test 'eq)) ; what reaches FUN -> those of it that it tail calls
		    (work (list fun)))
		(setf (gethash fun callees) '())
		(loop while work
		      do (let ((called (pop work)))
			   (dolist (home (if (eq called fun) direct (tail-callers called)))
			     (unless (nth-value 1 (gethash home callees))
			       (setf (gethash home callees) '())
			       (push home work))
			     (push called (gethash home callees)))))
		;; those that FUN reaches in turn
		(let ((group (list fun)) (seen (make-hash-table :test 'eq)))
		  (setf (gethash fun seen) t
			work (list fun))
		  (loop while work
			do (dolist (called (gethash (pop work) callees))
			     (unless (gethash called seen)
			       (setf (gethash called seen) t)
			       (push called group)
			       (push called work))))
		  group))))))))

;;;; SELECT-TAGGING and MAP-ALL-DESTS as 2.6.10 has them (src/compiler/
;;;; select-tagging.lisp and ir1util.lisp at tag sbcl-2.6.10), with sets for
;;;; their lists as above: 50 procedures calling each other three times each
;;;; (takr2, with 100, took minutes in Racket mode) spent 91% of their
;;;; compilation in MEMQ here.  The analysis follows each choice's
;;;; variables through every call they are passed to, though, so its work
;;;; still grows with the square of a component whose variables are all
;;;; each other's: past *QS-TAGGING-BUDGET* steps it's given up, and every
;;;; choice made the tagged operation, right for Scheme's numbers.

#+(and sbcl quasischeme-sbcl-2.6.10)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *qs-external-kind*
    (loop for i below 32
	  when (equal (decode-functional-kind-attributes (ash 1 i)) '(external))
	    return (ash 1 i)))
  (defparameter *qs-toplevel-kind*
    (loop for i below 32
	  when (equal (decode-functional-kind-attributes (ash 1 i)) '(toplevel))
	    return (ash 1 i)))
  (defparameter *qs-optional-kind*
    (loop for i below 32
	  when (equal (decode-functional-kind-attributes (ash 1 i)) '(optional))
	    return (ash 1 i)))
  (defvar *qs-tagging-budget* nil
    "How many more nodes SELECT-TAGGING may go through in a component; NIL
outside it.")
  (declaim (type (or null fixnum) *qs-tagging-budget*))
  ;; a set of objects: a list, made a hash table past 32 members
  (defmacro qs-with-set ((member-p note) &body body)
    (let ((list (gensym "LIST")) (table (gensym "TABLE")) (n (gensym "N")))
      `(let ((,list '()) (,table nil) (,n 0))
	 (declare (fixnum ,n))
	 (flet ((,member-p (x) (if ,table (gethash x ,table) (memq x ,list)))
		(,note (x)
		  (cond (,table (setf (gethash x ,table) t))
			((< ,n 32) (push x ,list) (incf ,n))
			(t (setf ,table (make-hash-table :test 'eq))
			   (dolist (y ,list) (setf (gethash y ,table) t))
			   (setf (gethash x ,table) t)))))
	   (declare (ignorable #',member-p #',note))
	   ,@body)))))

#+(and sbcl quasischeme-sbcl-2.6.10)
(sb-ext:without-package-locks
  (handler-bind ((warning #'muffle-warning))
    (defun map-all-dests (function node &key (nth-value 0) cast)
      (declare (dynamic-extent function))
      (qs-with-set (seen-p note-seen)
	(labels ((call (node lvar nth-value)
		   (let ((continue (funcall function node lvar nth-value)))
		     (when continue
		       (when (valued-node-p node)
			 (recurse node (if (eq continue t) 0 continue))))))
		 (recurse-node (node lvar nth-value)
		   (let ((budget *qs-tagging-budget*))
		     (when budget
		       (when (zerop budget) (throw 'qs-tagging-budget nil))
		       (setq *qs-tagging-budget* (1- budget))))
		   (cond ((and (combination-p node)
			       ;; Only the first value is used
			       (and nth-value (> nth-value 0))))
			 ((and (basic-combination-p node)
			       (eq (basic-combination-kind node) :local)
			       (not (seen-p node)))
			  (note-seen node)
			  (let ((fun (combination-lambda node)))
			    (flet ((map-var (var)
				     (loop for ref in (leaf-refs var)
					   do (recurse ref 0))))
			      (if (logtest (functional-kind fun) *qs-mv-let-kind*)
				  (if nth-value
				      (map-var (or (nth nth-value (lambda-vars fun))
						   (return-from recurse-node)))
				      (mapc #'map-var (lambda-vars fun)))
				  (map-var
				   (nth (qs-position-or-lose lvar (basic-combination-args node))
					(lambda-vars fun)))))))
			 ((and (combination-p node)
			       (lvar-fun-is (combination-fun node) '(values)))
			  (let* ((next-lvar (node-lvar node))
				 (next-dest (and next-lvar (lvar-dest next-lvar))))
			    (when next-dest
			      (recurse-node next-dest next-lvar
					    (position lvar (combination-args node))))))
			 ((and cast (cast-p node))
			  (recurse node nth-value))
			 (t
			  (call node lvar nth-value))))
		 (recurse (node nth-value)
		   (let ((lvar (node-lvar node)))
		     (when lvar
		       (let ((dest (lvar-dest lvar)))
			 (recurse-node dest lvar nth-value))))))
	  (recurse node nth-value))))

    (defun select-tagging (component)
      (unless (catch 'qs-tagging-budget
		(let ((*qs-tagging-budget* 2000000))
		  (qs-select-tagging component)
		  t))
	(qs-do-blocks (block component)
	  (qs-do-nodes (node block)
	    (when (and (combination-p node) (consp (combination-info node)))
	      (setf (combination-info node) (first (combination-info node))))))))

    (defun qs-select-tagging (component)
      (let ((net (make-net)))
	(qs-do-blocks (block component)
	  (qs-do-nodes (node block)
	    (when (and (combination-p node)
		       (consp (combination-info node)))
	      (qs-with-set (seen-var-p note-var)
		(qs-with-set (seen-lvar-p note-lvar)
		  (let ((any-lvar nil)
			(result (node-lvar node))
			(tagged-template (car (combination-info node)))
			(tagged 0)
			(untagged 0))
		    (declare (fixnum tagged untagged))
		    (labels ((add-lvar (lvar)
			       (add-edge net lvar node 10)
			       (add-edge net node lvar 10))
			     (add-arg-lvar (i lvar both)
			       (add-edge net lvar node 10)
			       (when (and both
					  (> (tagged-template-arg-p lvar i tagged-template) 0))
				 (add-edge net node lvar (* 10 (boxing-cost lvar)))))
			     (read-costs (lvar node)
			       (cond ((combination-p node)
				      (let ((template (combination-info node)))
					(cond ((atom template)
					       (if (vop-info-p template)
						   (tagged-template-arg-p lvar
									  (combination-arg-template-position lvar node)
									  (combination-info node))
						   (values 1 0)))
					      ((/= (vop-info-related-args (car template)) -1)
					       (let ((pos (combination-arg-template-position lvar node)))
						 (if (logbitp pos (vop-info-related-args (car template)))
						     (values 0 0)
						     (tagged-template-arg-p lvar pos (car template)))))
					      (t
					       ;; Flexible VOP, no costs
					       (values 0 0)))))
				     ((jump-table-p node)
				      (tagged-template-arg-p lvar 0 (template-or-lose 'jump-table)))
				     (t
				      (values 1 0))))
			     (handle-var (var)
			       (if (global-var-p var)
				   (incf tagged)
				   (unless (seen-var-p var)
				     (note-var var)
				     (when (logtest (functional-kind (lambda-var-home var)) *qs-external-kind*)
				       (incf tagged))
				     (loop for ref in (leaf-refs var)
					   for lvar = (node-lvar ref)
					   do (when (and lvar (not (constant-lvar-p lvar)))
						(map-all-dests
						 (lambda (dest lvar nth-value)
						   (declare (ignorable nth-value))
						   (unless (or (constant-lvar-p lvar)
							       (seen-lvar-p lvar))
						     (note-lvar lvar)
						     (setq any-lvar t)
						     (multiple-value-bind (tag untag) (read-costs lvar dest)
						       (incf tagged tag)
						       (incf untagged untag))
						     nil))
						 ref))))))
			     (handle-lvar (lvar)
			       (unless (seen-lvar-p lvar)
				 (note-lvar lvar)
				 (setq any-lvar t)
				 (map-all-uses (lambda (use)
						 (cond ((combination-p use)
							(let ((template (combination-info use)))
							  (multiple-value-bind (tag untag) (tagged-template-results-p template)
							    (incf tagged tag)
							    (incf untagged untag))))
						       ((set-p use)
							(handle-var (set-var use)))
						       ((and (ref-p use)
							     (and (lambda-var-p (ref-leaf use))
								  (seen-var-p (ref-leaf use)))))
						       (t
							(incf tagged))))
					       lvar
					       :var-home #'handle-var
					       :sets t))))
		      (loop for related fixnum = (vop-info-related-args tagged-template)
			      then (ash related -1)
			    for arg in (combination-args node)
			    for i from 0
			    do (unless (or (constant-lvar-p arg)
					   (not (logbitp 0 related)))
				 (add-arg-lvar i arg (not (eq (vop-info-tag tagged-template) :commutative)))
				 (setf tagged 0 untagged 0)
				 (handle-lvar arg)
				 (when (> tagged 0)
				   (add-edge net :tag arg (* tagged 10)))
				 (when (> untagged 0)
				   (add-edge net arg :untag (* untagged 10)))))
		      ;; (TEMPLATE-CONDITIONAL-P, inline there)
		      (unless (let ((rtypes (template-result-types tagged-template)))
				(or (eq rtypes :conditional) (and (consp rtypes) (eq (car rtypes) :conditional))))
			(if (zerop (tagged-template-results-p tagged-template))
			    ;; The result is untagged for both vops, e.g. (ash fixnum positive-constant)
			    (add-edge net result :untag 10)
			    (progn
			      (add-lvar result)
			      (note-lvar result)
			      (setq any-lvar t)
			      (map-all-dests
			       (lambda (dest lvar nth-value)
				 (declare (ignorable nth-value))
				 (cond ((constant-lvar-p lvar))
				       ((set-p dest)
					(handle-var (set-var dest)))
				       (t
					(multiple-value-bind (tag untag) (read-costs lvar dest)
					  (incf tagged tag)
					  (incf untagged untag))))
				 nil)
			       node
			       :cast t)
			      (when (> tagged 0)
				(add-edge net :tag result (* tagged 10)))
			      (when (> untagged 0)
				(add-edge net result :untag (* untagged 10)))))))
		    ;; Somehow all lvars are constant
		    (unless any-lvar
		      (setf (combination-info node)
			    (car (combination-info node))))))))))
	(when (> (length (net-to net)) 0)
	  (let ((tagged-p (min-cut net)))
	    (loop for node being the hash-key of (net-table net)
		  do (when (combination-p node)
		       (let ((info (combination-info node)))
			 (aver (listp info))
			 (let ((new (setf (combination-info node)
					  (if (funcall tagged-p node) (first info) (second info)))))
			   (when (eq (vop-info-tag new) :commutative)
			     (destructuring-bind (a b) (combination-args node)
			       (when (and (nid-p net b)
					  (funcall tagged-p b)
					  (not (funcall tagged-p a)))
				 (setf (combination-args node) (list b a)))))))))))))))

;;;; FIND-DFO and SETUP-ENVIRONMENT-TN-CONFLICTS (sbcl/sbcl at tag
;;;; sbcl-2.6.10, src/compiler/dfo.lisp and life.lisp)
;;;;
;;;; Both take time in the square of a component's procedures.  FIND-DFO
;;;; walks the code from one entry point after another, and after each
;;;; starts again at the first, asking of every one passed over what
;;;; refers to it.  SETUP-ENVIRONMENT-TN-CONFLICTS goes over all the
;;;; component's blocks for each variable that lives as long as its
;;;; procedure, to find the procedure's.  A forty-line program whose macros
;;;; make 40 GUARDs inside two loops, twice, took 70 s, 60 of them here.
;;;; Here what can reach each entry point is found once, and so are each
;;;; procedure's blocks.  The order they're visited in is SBCL's.

#+(and sbcl quasischeme-sbcl-2.6.10)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *qs-environment-blocks* nil
    "During LIFETIME-ANALYZE, a component and a table, environment -> its
blocks, last first (the table made when first needed)."))

#+(and sbcl quasischeme-sbcl-2.6.10)
(sb-ext:without-package-locks
  (handler-bind ((warning #'muffle-warning))
    (defun qs-what-reaches (ep component)
      "T if entry point EP of COMPONENT is reached from outside it
(ENTRY-POINT-REACHED-P), or the blocks it's reached from once one is."
      (let ((start (block-start-node ep)))
	(flet ((node-block (node) (ctran-block (node-prev node))))
	  (flet ((references (fun)	; those not to be deleted (NODE-TO-BE-DELETED-P)
		   (loop for ref in (leaf-refs fun)
			 for block = (node-block ref)
			 unless (or (logtest 8 (block-flags block)) ; BLOCK-DELETE-P
				    (logtest (functional-kind (block-home-lambda block)) *qs-deleted-kind*))
			   collect block)))
	    (if (bind-p start)
		(let ((fun (bind-lambda start)))
		  (if (logtest (functional-kind fun) *qs-toplevel-kind*)
		      t
		      (let ((blocks (references fun)))
			(cond ((notevery (lambda (block) (eq (block-component block) component)) blocks) t)
			      ((logtest (functional-kind fun) *qs-optional-kind*)
			       (let ((dispatch (lambda-optional-dispatch fun)))
				 (append blocks (references dispatch)
					 (references (optional-dispatch-main-entry dispatch)))))
			      (t blocks)))))
		(list (node-block (cleanup-mess-up (block-start-cleanup ep)))))))))

    (defun find-dfo (component &optional clean-only)
      (clear-flags component)
      (setf (component-reanalyze component) nil)
      (let* ((head (component-head component))
	     (waiting (loop for ep in (block-succ head)
			    unless (or (logtest 8 (block-flags ep))
				       (logtest (functional-kind (block-home-lambda ep)) *qs-deleted-kind*))
			      collect (cons ep (qs-what-reaches ep component)))))
	;; the first in order that is reached, until none is
	(loop
	  (let ((found nil) (last nil))
	    (do ((rest waiting (cdr rest)))
		((null rest))
	      (destructuring-bind (ep . from) (car rest)
		(cond ((or (block-flag ep)
			   (and (or (eq from t) (some #'block-flag from))
				(setf found ep)))
		       (if last
			   (setf (cdr last) (cdr rest))
			   (setf waiting (cdr rest)))
		       (when found (return)))
		      (t (setf last rest)))))
	    (if found
		(find-dfo-aux found head component clean-only)
		(return)))))
      (let ((num 0))
	(declare (fixnum num))
	(do ((block (component-tail component) (block-prev block)))
	    (nil)
	  (if (block-flag block)
	      (setf (block-number block) (incf num))
	      (delete-block-lazily block))
	  (when (eq block (component-head component)) (return)))
	(clean-component component (component-head component)))
      (values))

    (defun setup-environment-tn-conflicts (component tn env debug-p)
      (declare (type component component) (type tn tn) (type environment env))
      (when (and debug-p (not (tn-global-conflicts tn)) (tn-local tn))
	(convert-to-global tn))
      (setf (tn-current-conflict tn) (tn-global-conflicts tn))
      (flet ((visit (block)
	       (let* ((2block (block-info block))
		      (last (do ((b (ir2-block-next 2block) (ir2-block-next b))
				 (prev 2block b))
				((not (eq (ir2-block-block b) block)) prev))))
		 (do ((b last (ir2-block-prev b)))
		     ((not (eq (ir2-block-block b) block)))
		   (setup-environment-tn-conflict tn b debug-p))))
	     (map-blocks-backwards (function)
	       (do ((block (block-prev (component-tail component)) (block-prev block)))
		   ((eq block (component-head component)))
		 (funcall function block))))
	(let ((known *qs-environment-blocks*))
	  (cond ((eq (car known) component)
		 (unless (cdr known)
		   (let ((table (make-hash-table :test 'eq)))
		     (map-blocks-backwards
		      (lambda (block) (push block (gethash (cached-block-environment block) table))))
		     (maphash (lambda (env blocks) (setf (gethash env table) (nreverse blocks))) table)
		     (setf (cdr known) table)))
		 (mapc #'visit (gethash env (cdr known))))
		(t (map-blocks-backwards
		    (lambda (block)
		      (when (eq (cached-block-environment block) env) (visit block))))))))
      (values))

    (sb-int:encapsulate 'lifetime-analyze 'quasischeme
			(lambda (function component)
			  (let ((*qs-environment-blocks* (list component)))
			    (funcall function component))))))

;;;; The register allocator's tables: GROW-SC, INIT-SB-VECTORS and
;;;; ADD-LOCATION-CONFLICTS (sbcl/sbcl at tag sbcl-2.6.10,
;;;; src/compiler/pack.lisp)
;;;;
;;;; For each place a value can be, a register or a stack slot, PACK has a
;;;; bit vector for each block of the component, 32 bytes and a pointer to
;;;; it: psyntax's image, a thousand slots by 20,000 blocks, took 900 MB,
;;;; and so a heap past 1 GB.  Nearly all of them stay empty, or are filled
;;;; by one variable live throughout the block.  Here those are the same
;;;; two vectors, and the places no value has gone to share one row, whose
;;;; last element, after the blocks', is NIL.

#+(and sbcl quasischeme-sbcl-2.6.10)
(progn
  (declaim (type (simple-bit-vector 64) *qs-no-conflicts* *qs-all-conflicts*))
  (sb-ext:defglobal *qs-no-conflicts*
      (make-array 64 :element-type 'bit :initial-element 0))
  (sb-ext:defglobal *qs-all-conflicts* ; (or'ing more bits into it changes nothing)
      (make-array 64 :element-type 'bit :initial-element 1)))

#+(and sbcl quasischeme-sbcl-2.6.10)
(sb-ext:without-package-locks
  (handler-bind ((warning #'muffle-warning))
    (macrolet ((finite (accessor sb) `(,accessor (svref *finite-sbs* (finite-sb-index ,sb)))))
      (defun qs-empty-row (nblocks)
	(let ((row (make-array (1+ nblocks) :initial-element *qs-no-conflicts*)))
	  (setf (svref row nblocks) nil)
	  row))

      (defun sb-regalloc::add-location-conflicts (tn sc offset)
	(declare (type tn tn) (type storage-class sc) (type index offset))
	(let ((confs (tn-global-conflicts tn))
	      (sb (sc-sb sc))
	      (kind (tn-kind tn)))
	  (dotimes (i (sc-element-size sc))
	    (declare (type index i))
	    (let* ((this-offset (+ offset i))
		   (rows (finite fsb-conflicts sb))
		   (row (let ((row (svref rows this-offset)))
			  (declare (type simple-vector row))
			  (if (svref row (1- (length row)))
			      row
			      (let ((own (copy-seq row)))
				(setf (svref own (1- (length own))) t
				      (svref rows this-offset) own)))))
		   (loc-live (svref (finite fsb-always-live sb) this-offset)))
	      (declare (type simple-vector rows row) (type simple-bit-vector loc-live))
	      (flet ((add (num conflicts)
		       (declare (type index num) (type (simple-bit-vector 64) conflicts))
		       (let ((old (svref row num)))
			 (declare (type (simple-bit-vector 64) old))
			 (cond ((eq old *qs-no-conflicts*)
				(setf (svref row num) (copy-seq conflicts)))
			       ((not (eq old *qs-all-conflicts*))
				(bit-ior old conflicts t))))))
		(cond
		  ((eq kind :component)
		   (dotimes (num (sb-regalloc::ir2-block-count *component-being-compiled*))
		     (declare (type index num))
		     (setf (sbit loc-live num) 1
			   (svref row num) *qs-all-conflicts*)))
		  (confs
		   (do ((conf confs (global-conflicts-next-tnwise conf)))
		       ((null conf))
		     (let ((num (ir2-block-number (global-conflicts-block conf))))
		       (setf (sbit loc-live num) 1)
		       (if (eq (global-conflicts-kind conf) :live)
			   (setf (svref row num) *qs-all-conflicts*)
			   (add num (global-conflicts-conflicts conf))))))
		  (t
		   (let ((num (ir2-block-number (tn-local tn))))
		     (setf (sbit loc-live num) 1)
		     (add num (tn-local-conflicts tn)))))))))
	(values))

      (defun sb-regalloc::init-sb-vectors (component)
	(let ((nblocks (sb-regalloc::ir2-block-count component)))
	  (loop for sb across *backend-sbs*
		do (unless (eq (sb-kind sb) :non-packed)
		     (let* ((rows (finite fsb-conflicts sb))
			    (always-live (finite fsb-always-live sb))
			    (max-locs (length rows))
			    (last-count (finite fsb-last-block-count sb)))
		       (unless (zerop max-locs)
			 (let ((size (1- (length (the simple-vector (svref rows 0))))))
			   ;; made anew when too small, or far too big
			   (if (or (> nblocks size) (> size (+ 1000 (* 8 nblocks))))
			       (let ((new-size (if (> nblocks size)
						   (max nblocks (min (* size 2) (+ nblocks 1000)))
						   nblocks)))
				 (fill rows (qs-empty-row new-size))
				 (dotimes (i max-locs)
				   (setf (svref always-live i)
					 (make-array new-size :element-type 'bit :initial-element 0))))
			       (dotimes (i (finite fsb-current-size sb))
				 (let ((row (svref rows i)))
				   (declare (type simple-vector row))
				   (when (svref row size)
				     (fill row *qs-no-conflicts* :end last-count)))
				 (fill (the simple-bit-vector (svref always-live i)) 0)))))
		       (setf (finite fsb-last-block-count sb) nblocks
			     (finite fsb-current-size sb) (sb-size sb)
			     (finite fsb-last-offset sb) 0
			     (finite fsb-wired-map sb) 0))))))

      (defun sb-regalloc::grow-sc (sc &optional (needed-size 0))
	(declare (type storage-class sc) (type index needed-size))
	(let* ((sb (sc-sb sc))
	       (size (finite fsb-current-size sb))
	       (align-mask (1- (sc-alignment sc)))
	       (inc (max (finite-sb-size-increment sb)
			 (+ (sc-element-size sc)
			    (- (logandc2 (+ size align-mask) align-mask) size))
			 (- needed-size size)))
	       (new-size (let ((align-mask (1- (finite-sb-size-alignment sb))))
			   (logandc2 (+ size inc align-mask) align-mask)))
	       (rows (finite fsb-conflicts sb))
	       (block-size (if (zerop (length rows))
			       (sb-regalloc::ir2-block-count *component-being-compiled*)
			       (1- (length (the simple-vector (svref rows 0))))))
	       (padded-size (ash 1 (integer-length (1- new-size)))))
	  (declare (type index inc new-size padded-size))
	  (aver (eq (sb-kind sb) :unbounded))
	  (when (> padded-size (length rows))
	    (flet ((grown (old make)
		     (let ((new (make-array padded-size :initial-element nil)))
		       (replace new old)
		       (loop for i from size below padded-size do (setf (svref new i) (funcall make)))
		       (fill old nil)
		       new)))
	      (setf (finite fsb-conflicts sb)
		    (let ((row (qs-empty-row block-size))) (grown rows (lambda () row)))
		    (finite fsb-always-live sb)
		    (grown (finite fsb-always-live sb)
			   (lambda () (make-array block-size :initial-element 0 :element-type 'bit)))
		    (finite fsb-live-tns sb)
		    (grown (finite fsb-live-tns sb) (lambda () nil)))))
	  (setf (finite fsb-current-size sb) new-size))
	(values)))))

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-ext:lock-package "SB-C"))

;;;; CLOSURE-INIT with a GC card mark.
;;;;
;;;; IR2-CONVERT-ENCLOSE (sbcl/sbcl at tag sbcl-2.6.9,
;;;; src/compiler/ir2tran.lisp) makes every closure of a LABELS group,
;;;; each MAKE-CLOSURE an allocation a collection can follow, and only
;;;; then stores the closures in each other (the delayed CLOSURE-INITs).
;;;; A collection between allocations may promote a closure before a
;;;; younger sibling is stored into it. The store needs a card mark.
;;;; The arm64 VOP omits it. The x86-64 soft-card VOP can omit it when
;;;; the value's only storage class is DESCRIPTOR-REG, as for a known
;;;; sibling closure. See QSM-0.1 for the crash on Linux SBCL 2.6.10.
;;;; On x86-64 the stores that come right after the allocation are in its
;;;; pseudo-atomic section (SB-C::ATTEMPT-PSEUDO-ATOMIC-STORE-BUNCHING), so
;;;; no collection comes between, and they need no mark, which was a third
;;;; of making a closure (QSM-0.23). The siblings' stores come after.

#+(and sbcl (or arm64 (and x86-64 gencgc)))
(eval-when (:compile-toplevel :load-toplevel :execute)
  #+arm64 (sb-ext:unlock-package "SB-VM")
  (when (and (find-symbol "EMIT-GENGC-BARRIER" "SB-VM")
	     (fboundp (find-symbol "EMIT-GENGC-BARRIER" "SB-VM"))
	     (find-symbol "CLOSURE-INIT" "SB-VM")
	     (ignore-errors (sb-c::template-or-lose (find-symbol "CLOSURE-INIT" "SB-VM"))))
    (pushnew :quasischeme-closure-init-barrier *features*)))

#+(and quasischeme-closure-init-barrier arm64)
(sb-ext:without-package-locks
  (handler-bind ((warning #'muffle-warning))
    (sb-vm::define-vop (sb-vm::closure-init)
      (:args (sb-vm::qs-closure :scs (sb-vm::descriptor-reg))
	     (sb-vm::qs-value :scs (sb-vm::descriptor-reg sb-vm::any-reg)))
      (:info sb-vm::qs-offset sb-vm::qs-dx)
      (:vop-var sb-vm::vop)
      (:generator 4
	(unless sb-vm::qs-dx
	  (sb-vm::emit-gengc-barrier sb-vm::qs-closure nil sb-vm::tmp-tn (sb-c::tn-ref-across (sb-c::vop-args sb-vm::vop))))
	(let ((disp (- (* (+ sb-vm:closure-info-offset sb-vm::qs-offset) sb-vm:n-word-bytes)
		       sb-vm:fun-pointer-lowtag)))
	  ;; STR's immediate offset is short, as STOREW knows: past it, in
	  ;; TMP-TN (which the barrier is done with)
	  (if (<= -256 disp 255)
	      (sb-assem:inst sb-vm::str sb-vm::qs-value (sb-vm::@ sb-vm::qs-closure disp))
	      (progn
		(sb-vm::load-immediate-word sb-vm::tmp-tn disp)
		(sb-assem:inst sb-vm::str sb-vm::qs-value (sb-vm::@ sb-vm::qs-closure sb-vm::tmp-tn)))))))))

#+(and quasischeme-closure-init-barrier x86-64 gencgc)
(sb-ext:without-package-locks
  (handler-bind ((warning #'muffle-warning))
    (sb-vm::define-vop (sb-vm::closure-init)
      (:args (sb-vm::object :scs (sb-vm::descriptor-reg))
             (sb-vm::value :scs (sb-vm::descriptor-reg sb-vm::any-reg)))
      (:info sb-vm::offset sb-vm::dx)
      (:vop-var sb-vm::vop)
      (:temporary (:sc sb-vm::unsigned-reg) sb-vm::temp)
      (:generator 4
        (when (and (not sb-vm::dx)
                   (sb-c::sc-is sb-vm::value sb-vm::descriptor-reg)
                   (not (member :pseudo-atomic (sb-c::vop-codegen-info sb-vm::vop))))
          ;; A known boxed value can be a younger sibling. Force the
          ;; card mark instead of applying SBCL's generic elision rules.
          (sb-vm::emit-gengc-barrier sb-vm::object nil sb-vm::temp t))
        (sb-vm::storew sb-vm::value sb-vm::object
                       (+ sb-vm:closure-info-offset sb-vm::offset)
                       sb-vm:fun-pointer-lowtag)))))

;;; An SBCL built with core compression compresses each component's debug
;;; information with zstd as it compiles, a tenth of the time a small form
;;; takes.  What's compiled into memory isn't written anywhere: it's left
;;; as it is, which DECOMPRESS tells by its element type, unsigned.
#+(and sbcl sb-core-compression)
(when (and (find-symbol "COMPRESS" "SB-C") (fboundp (find-symbol "COMPRESS" "SB-C"))
	   (find-symbol "DECOMPRESS" "SB-C") (fboundp (find-symbol "DECOMPRESS" "SB-C"))
	   (find-symbol "BYTE-BUFFER" "SB-C")
	   ;; what it makes and takes, whatever the release
	   (ignore-errors
	    (let ((bytes (coerce '(1 2 3) '(simple-array (unsigned-byte 8) (*)))))
	      (eq (funcall (find-symbol "DECOMPRESS" "SB-C") bytes) bytes))))
  (sb-ext:without-package-locks
    (sb-int:encapsulate (find-symbol "COMPRESS" "SB-C") 'quasischeme
			(lambda (function buffer)
			  (if *compile-file-truename*
			      (funcall function buffer)
			      (coerce buffer '(simple-array (unsigned-byte 8) (*))))))))
