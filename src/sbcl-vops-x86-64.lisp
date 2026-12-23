; -*- Mode: Lisp; Syntax: Common-Lisp; Package: SB-VM -*-

;;;; Faster code from SBCL for what the translator emits, on x86-64: what
;;;; src/sbcl-vops.lisp does on arm64, whose analyses (which calls and
;;;; which functions) this uses.  The same switches turn it off:
;;;; QUASISCHEME_FAST=0 all of it, QUASISCHEME_STACK_SITES,
;;;; QUASISCHEME_FIXNUM_VOPS, QUASISCHEME_SELF_CALLS and
;;;; QUASISCHEME_FRAME_POINTER each a part.
;;;;
;;;; Written against SBCL 2.6.10.  A small stack vector needs nothing
;;;; here: SBCL makes it in line on x86-64, its elements stored once.
;;;;
;;;; Every instruction is in the baseline x86-64 set: compiled code is
;;;; cached and saved in executables, which may run on another processor.

(in-package #+sbcl "SB-VM" #-sbcl "CL-USER")

#+(and quasischeme-sbcl-vops x86-64)
(progn
  (sb-ext:unlock-package "SB-VM")
  (sb-ext:unlock-package "SB-C")

  ;;; Capture sites (src/sbcl-vops.lisp, QS-SITE-MARK-n).  The mark's data
  ;;; is with the function's constants, and the call it's for is followed
  ;;; by an 8-byte NOP,
  ;;;
  ;;;       CALL callee
  ;;;       NOP DWORD PTR [RAX+RAX+data-back]
  ;;; back: ...
  ;;;
  ;;; whose displacement, which the processor ignores, is the distance from
  ;;; the return address to the data: what a capture finds there
  ;;; (src/continuations.lisp, SITE-DATA-1).  (The arm64 mark is a branch
  ;;; over the data, reached by stepping over the moves after the call;
  ;;; here an instruction can't be stepped over without decoding it.)
  ;;;
  ;;; The data can't be among the instructions, not even after the last:
  ;;; SAVE-LISP-AND-DIE moves the functions of a file and finds the calls it
  ;;; has to adjust by disassembling them from first byte to last
  ;;; (SB-VM::COLLECT-IMMOBILE-CODE-RELOCS), and would miss those after it.

  ;; mark VOP -> the label of its data
  (defvar *qs-site-labels* (make-hash-table :test 'eq :weakness :key :synchronized t))

  (defun qs-emit-site-mark (vop site nparams)
    (let* ((locs (loop for r = (sb-c::vop-args vop) then (sb-c::tn-ref-across r)
		       while r collect (multiple-value-list (qs-site-location (sb-c::tn-ref-tn r)))))
	   (words (list* +qs-site-magic+ site nparams (length locs)
			 (loop for (kind payload) in locs collect kind collect payload)))
	   (bytes (make-array (* 8 (length words)) :element-type '(unsigned-byte 8))))
      (loop for word in words
	    for i from 0 by 8
	    do (dotimes (j 8)
		 (setf (aref bytes (+ i j)) (ldb (byte 8 (* 8 j)) word))))
      (setf (gethash vop *qs-site-labels*)
	    (sb-x86-64-asm::ea-disp (sb-c:register-inline-constant :byte-array bytes)))))

  (defun qs-site-mark-after (vop)
    "The QS-SITE-MARK-n that VOP, a call, comes to next, with no other
call between; or NIL.  A call without one isn't a site, or is one whose
callee became part of this function (whose own calls in tail position
then come to the mark: they return to it)."
    (let ((seen '()) (budget 200))
      (labels ((from (v block)
		 ;; V in BLOCK, an IR2 block, and what follows
		 (loop
		   (when (minusp (decf budget)) (return nil))
		   (cond (v
			  (cond ((eql 0 (search "QS-SITE-MARK-" (symbol-name (sb-c::vop-name v))))
				 (return v))
				((sb-c::vop-info-save-p (sb-c::vop-info v))
				 (return nil)))
			  (setq v (sb-c::vop-next v)))
			 (t
			  (let* ((here (sb-c::ir2-block-block block))
				 (next (sb-c::ir2-block-next block)))
			    (if (and next (eq (sb-c::ir2-block-block next) here))
				(setq block next v (sb-c::ir2-block-start-vop next))
				;; the end of the IR1 block: on to its
				;; successors, a check of the call's value and
				;; its error, perhaps
				(return
				  (loop for succ in (sb-c::block-succ here)
					  thereis (and (not (eq succ (sb-c::component-tail (sb-c::block-component here))))
						       (not (member succ seen))
						       (let ((next (sb-c::block-info succ)))
							 (push succ seen)
							 (and next (from (sb-c::ir2-block-start-vop next) next)))))))))))))
	(from (sb-c::vop-next vop) (sb-c::vop-block vop)))))

  (defun qs-emit-site-nop (segment)
    "After a call: the NOP that leads to its mark's data, if it has one."
    (let ((vop (and (boundp 'sb-assem::*current-vop*) sb-assem::*current-vop*)))
      (when (and (sb-c::vop-p vop) (sb-c::vop-info-save-p (sb-c::vop-info vop)))
	(let* ((mark (qs-site-mark-after vop))
	       (data (and mark (gethash mark *qs-site-labels*))))
	  (when data
	    (sb-assem:emit-back-patch
	     segment 8
	     (lambda (segment posn)
	       (let ((distance (- (sb-assem:label-position data) posn)))
		 (dolist (byte '(#x0F #x1F #x84 #x00)) (sb-assem:emit-byte segment byte))
		 (dotimes (i 4)
		   (sb-assem:emit-byte segment (ldb (byte 8 (* 8 i)) distance)))))))))))

  ;; QS-STACK-COPY-n, as on arm64
  (macrolet ((def (n)
	       (let ((name (intern (format nil "QS-STACK-COPY-~D" n) "SB-VM"))
		     (args (loop for i below n collect (intern (format nil "A~D" i) "SB-VM")))
		     (results (loop for i below n collect (intern (format nil "R~D" i) "SB-VM"))))
		 `(progn
		    (eval-when (:compile-toplevel :load-toplevel :execute)
		      (sb-c:defknown ,name ,(make-list n :initial-element t) (values ,@(make-list n :initial-element t)) ()
			:overwrite-fndb-silently t))
		    (define-vop (,name)
		      (:translate ,name)
		      (:policy :fast-safe)
		      (:args ,@(loop for a in args
				     collect `(,a :scs (descriptor-reg any-reg control-stack)
						  :load-if (not (sc-is ,a control-stack)))))
		      (:results ,@(loop for r in results
					collect `(,r :scs (descriptor-reg any-reg control-stack) :load-if nil
						     :from :load)))
		      (:temporary (:sc descriptor-reg) temp)
		      (:generator 1
			,@(loop for a in args for r in results
				collect `(cond ((location= ,r ,a))
					       ((and (sc-is ,r control-stack) (sc-is ,a control-stack))
						(inst mov temp ,a)
						(inst mov ,r temp))
					       (t (inst mov ,r ,a)))))))))
	     (defs ()
	       `(progn ,@(loop for n from 2 to +qs-site-mark-arity+ collect `(def ,n)))))
    (defs))

  ;; Those copies are SBCL's to place, in registers saved over the call and
  ;; loaded again after it for the mark, unless they're told to be on the
  ;; stack from the start.
  (defun qs-copies-on-stack (component)
    "Give the copies that COMPONENT's QS-STACK-COPY-ns make, and only its
sites' marks read, the control stack as their storage class: SBCL would
make each in a register and save it for the call, and load it again
after for the mark, which only asks where it is."
    (do ((block (sb-c::block-info (sb-c::component-head component)) (sb-c::ir2-block-next block)))
	((null block))
      (do ((vop (sb-c::ir2-block-start-vop block) (sb-c::vop-next vop)))
	  ((null vop))
	(when (eql 0 (search "QS-STACK-COPY-" (symbol-name (sb-c::vop-name vop))))
	  (do ((r (sb-c::vop-results vop) (sb-c::tn-ref-across r)))
	      ((null r))
	    (let ((tn (sb-c::tn-ref-tn r)))
	      (flet ((all-p (refs prefix)
		       (loop for ref = refs then (sb-c::tn-ref-next ref)
			     while ref
			     always (and (sb-c::tn-ref-vop ref)
					 (eql 0 (search prefix (symbol-name (sb-c::vop-name (sb-c::tn-ref-vop ref)))))))))
		(when (and (eq (sb-c::tn-kind tn) :normal) (null (sb-c::tn-sc tn))
			   (all-p (sb-c::tn-writes tn) "QS-STACK-COPY-")
			   (all-p (sb-c::tn-reads tn) "QS-SITE-MARK-"))
		  (setf (sb-c::tn-sc tn) (sb-c::sc-or-lose 'control-stack))))))))))

  (sb-int:encapsulate 'sb-c::select-representations 'quasischeme
		      (lambda (f component)
			(when (quasischeme-fast-p) (qs-copies-on-stack component))
			(funcall f component)))

  ;;; A fixnum plus or minus a fixnum or a small constant, an integer: on
  ;;; the tagged words, ADD or SUB and a jump if it overflowed, where
  ;;; SBCL's +/signed=>integer untags, adds and tags again.  The sum's 65
  ;;; bits are then the carry and the register, and rotating the carry in
  ;;; untags it: the digit of a bignum.
  (defun qs-fixnum-overflow (vop r op)
    "Jump out of the way if an ADD or SUB (OP) of tagged fixnums into R
overflowed: there R becomes the bignum, and it's back."
    (let ((over (gen-label)) (done (gen-label)))
      (inst jmp :o over)
      (emit-label done)
      (assemble (:elsewhere)
	(emit-label over)
	(when (eq op '-) (inst cmc))	; a borrow is the sign's complement
	(inst rcr r 1)
	(signed=>bignum-in-reg vop r)
	(inst jmp done))))

  (macrolet ((def-c (name op)
	       `(define-vop (,name)
		  (:translate ,op)
		  (:policy :fast-safe)
		  (:guard (qs-fixnum-vops-p))
		  (:args (x :scs (any-reg) :target r))
		  (:info c)
		  (:vop-var vop)
		  (:arg-types tagged-num (:constant (integer -1023 1023)))
		  (:results (r :scs (descriptor-reg any-reg)))
		  (:generator 3
		    (move r x)
		    (inst ,(if (eq op '+) 'add 'sub) r (fixnumize c))
		    (qs-fixnum-overflow vop r ',op))))
	     (def-2 (name op)
	       `(define-vop (,name)
		  (:translate ,op)
		  (:policy :fast-safe)
		  (:guard (qs-fixnum-vops-p))
		  (:args (x :scs (any-reg) :target r)
			 (y :scs (any-reg) :to :save))
		  (:arg-types tagged-num tagged-num)
		  (:vop-var vop)
		  (:results (r :scs (descriptor-reg any-reg) :from (:argument 0)))
		  (:generator 4
		    (move r x)
		    (inst ,(if (eq op '+) 'add 'sub) r y)
		    (qs-fixnum-overflow vop r ',op)))))
    (def-c qs-fixnum+c=>integer +)
    (def-c qs-fixnum-c=>integer -)
    (def-2 qs-fixnum+fixnum=>integer +)
    (def-2 qs-fixnum-fixnum=>integer -))

  ;;; Recursion without the processor's stack of return addresses: see
  ;;; "Recursion without" in src/sbcl-vops.lisp for which functions, and
  ;;; why.  A function's one call of itself is
  ;;;
  ;;;       LEA r, [RIP+back]; PUSH r; JMP function
  ;;; back:
  ;;;
  ;;; in place of CALL, r being the register that held the new frame's
  ;;; address (dead once it's in RBP); and each return, past its LEAVE, is
  ;;;
  ;;;       LEA r, [RIP+back]; CMP r, [RSP]; JNE ret
  ;;;       LEA RSP, [RSP+8]; JMP back
  ;;; ret:  CLC; RET
  ;;;
  ;;; An equal comparison clears the carry as CLC did, which says that one
  ;;; value is returned.
  (defun qs-self-call-lambda ()
    "The function that the VOP being assembled calls or returns from, if
its call of itself is to be a jump."
    (let* ((node (qs-current-node))
	   (lambda (and node (sb-c::node-home-lambda node))))
      (and lambda (qs-self-calls-p) (qs-one-self-call-p lambda) lambda)))

  (defun qs-emit-bytes (segment bytes)
    (dolist (byte bytes) (sb-assem:emit-byte segment byte)))

  (defun qs-dword-bytes (n)
    (loop for i below 4 collect (ldb (byte 8 (* 8 i)) n)))

  (defun qs-lea-rip-bytes (register offset)
    "LEA REGISTER, [RIP+OFFSET]: seven bytes."
    (list* (if (< register 8) #x48 #x4C) #x8D (logior #x05 (ash (logand register 7) 3))
	   (qs-dword-bytes offset)))

  (defun qs-emit-self-call (segment target)
    "The call of TARGET as a jump, if it's a function's one call of itself;
false if not."
    (let* ((vop sb-assem::*current-vop*)
	   (node (qs-current-node)))
      (when (and (label-p target)
		 (sb-c::combination-p node)
		 (member (sb-c::vop-name vop) '(known-call-local call-local multiple-call-local))
		 (eq (sb-c::combination-lambda node) (sb-c::node-home-lambda node))
		 (qs-self-call-lambda))
	(let ((fp (sb-c::tn-ref-tn (sb-c::vop-args vop)))
	      (back (qs-self-call-return segment (sb-c::node-home-lambda node))))
	  (when (and (sc-is fp any-reg descriptor-reg unsigned-reg)
		     (not (member (sb-c:tn-offset fp) (list rsp-offset rbp-offset))))
	    (let ((register (sb-c:tn-offset fp)))
	      (sb-assem:emit-back-patch
	       segment 7
	       (lambda (segment posn)
		 (qs-emit-bytes segment
				(qs-lea-rip-bytes register (- (sb-assem:label-position (car back)) (+ posn 7))))))
	      ;; PUSH register
	      (qs-emit-bytes segment (if (< register 8)
					 (list (+ #x50 register))
					 (list #x41 (+ #x50 (- register 8)))))
	      (funcall (gethash 'sb-x86-64-asm::jmp sb-assem::*inst-encoder*) segment target)
	      (sb-assem::%emit-label segment vop (car back))
	      (setf (cdr back) t)))))))

  (defun qs-free-return-register (vop)
    "A register that VOP, a return, returns nothing in."
    (let ((used (loop for r = (sb-c::vop-args vop) then (sb-c::tn-ref-across r)
		      while r
		      for tn = (sb-c::tn-ref-tn r)
		      unless (sc-is tn control-stack signed-stack unsigned-stack character-stack
				    sap-stack single-stack double-stack single-reg double-reg)
			collect (sb-c:tn-offset tn))))
      (find-if-not (lambda (r) (member r used))
		   (list rcx-offset rbx-offset rax-offset r8-offset r9-offset r10-offset r11-offset))))

  (defun qs-emit-self-return (segment)
    (let* ((vop (and (boundp 'sb-assem::*current-vop*) sb-assem::*current-vop*))
	   (name (and (sb-c::vop-p vop) (sb-c::vop-name vop))))
      (when (member name '(known-return return-single))
	(let ((lambda (qs-self-call-lambda))
	      (register (qs-free-return-register vop)))
	  (when (and lambda register)
	    (let ((back (qs-self-call-return segment lambda)))
	      (sb-assem:emit-back-patch
	       segment 24
	       (lambda (segment posn)
		 (let ((to (and (cdr back) (sb-assem:label-position (car back)))))
		   (qs-emit-bytes
		    segment
		    (if to
			(append (qs-lea-rip-bytes register (- to (+ posn 7)))
				;; CMP register, [RSP]
				(list (if (< register 8) #x48 #x4C) #x3B
				      (logior #x04 (ash (logand register 7) 3)) #x24)
				'(#x75 #x0A) ; JNE
				'(#x48 #x8D #x64 #x24 #x08) ; LEA RSP, [RSP+8]
				(cons #xE9 (qs-dword-bytes (- to (+ posn 23)))) ; JMP
				;; CLC, or a NOP
				(list (if (eq name 'return-single) #xF8 #x90)))
			;; the call of itself wasn't made this way
			'(#x0F #x1F #x84 0 0 0 0 0
			  #x0F #x1F #x84 0 0 0 0 0
			  #x0F #x1F #x84 0 0 0 0 0))))))))))))

  ;;; The frame pointer, after a local call, from the stack pointer, not
  ;;; from memory: src/sbcl-vops.lisp again.  The callee's frame starts at
  ;;; the caller's stack pointer, and so, with nothing on the stack above
  ;;; the caller's frame, does the frame pointer end a frame's size from
  ;;; it:
  ;;;
  ;;;       LEA RBP, [RSP+size]
  ;;;
  ;;; after CALL, or after the CMOVB RSP, RBX that follows it if there may
  ;;; have been values on the stack.  Not after a call that wants several
  ;;; values.
  (defun qs-single-value-call-p ()
    "Whether the VOP being assembled is a local call with nothing left on
the stack after it (as DEFAULT-UNKNOWN-VALUES decides)."
    (let ((vop (and (boundp 'sb-assem::*current-vop*) sb-assem::*current-vop*)))
      (and (sb-c::vop-p vop)
	   (case (sb-c::vop-name vop)
	     (known-call-local t)
	     (call-local
	      (and (<= (the fixnum (fourth (sb-c::vop-codegen-info vop))) 1)
		   (<= (sb-kernel:values-type-max-value-count (sb-c::node-derived-type (sb-c::vop-node vop)))
		       (length *register-arg-offsets*))))))))

  (defun qs-emit-frame-pointer-restore (segment)
    (when (and (progn (when (eq cl-user::*quasischeme-frame-pointer* :unknown)
			(setq cl-user::*quasischeme-frame-pointer*
			      (not (equal (uiop:getenv "QUASISCHEME_FRAME_POINTER") "0"))))
		      cl-user::*quasischeme-frame-pointer*)
	       (quasischeme-fast-p))
      (let* ((block (sb-c::ir2-block-block (sb-c::vop-block sb-assem::*current-vop*)))
	     (component (sb-c::block-component block))
	     (bytes (* n-word-bytes (- (sb-c::sb-allocated-size (quote stack)) sp->fp-offset)))
	     (dirty (or (gethash component *qs-dirty-lambdas*)
			(setf (gethash component *qs-dirty-lambdas*) (qs-dirty-lambdas component)))))
	(unless (or (gethash nil dirty)
		    (gethash (sb-c::block-home-lambda block) dirty))
	  (qs-emit-bytes segment (if (< bytes 128)
				     (list #x48 #x8D #x6C #x24 bytes)
				     (list* #x48 #x8D #xAC #x24 (qs-dword-bytes bytes))))))))

  (defun qs-current-vop-name ()
    (let ((vop (and (boundp 'sb-assem::*current-vop*) sb-assem::*current-vop*)))
      (and (sb-c::vop-p vop) (sb-c::vop-name vop))))

  (flet ((original (name)
	   (or (get name 'qs-original)
	       (setf (get name 'qs-original) (gethash name sb-assem::*inst-encoder*)))))
    (let ((call (original 'sb-x86-64-asm::call))
	  (ret (original 'sb-x86-64-asm::ret))
	  (cmov (original 'sb-x86-64-asm::cmov)))
      (setf (gethash 'sb-x86-64-asm::call sb-assem::*inst-encoder*)
	    (lambda (segment where)
	      (unless (and (qs-current-vop-name) (qs-emit-self-call segment where))
		(funcall call segment where))
	      (qs-emit-site-nop segment)
	      (when (qs-single-value-call-p)
		(qs-emit-frame-pointer-restore segment))))
      (setf (gethash 'sb-x86-64-asm::ret sb-assem::*inst-encoder*)
	    (lambda (segment &rest operands)
	      (unless operands (qs-emit-self-return segment))
	      (apply ret segment operands)))
      (setf (gethash 'sb-x86-64-asm::cmov sb-assem::*inst-encoder*)
	    (cons (lambda (segment prefix condition dst src)
		    (funcall (the function (car cmov)) segment prefix condition dst src)
		    (when (and (eq dst (sb-x86-64-asm::tn-reg rsp-tn)) (eq (qs-current-vop-name) 'call-local))
		      (qs-emit-frame-pointer-restore segment)))
		  (cdr cmov)))))

  (sb-ext:lock-package "SB-C")
  (sb-ext:lock-package "SB-VM"))
