; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-GUILE -*-

;;;; Guile's VM: SBCL VOPs for translated code (the :vop backend)
;;;;
;;;; The :vop backend translates bytecode as the :jit backend does
;;;; (vm-jit.lisp), with these differences:
;;;; - its regions are compiled at (SAFETY 0), so that the VM stack's
;;;;   slots are read and written unchecked (the translation computes the
;;;;   indexes);
;;;; - the stack and the stack pointer are kept in variables of the
;;;;   region's function, %STACK and %SP, which the instructions that only
;;;;   read and write slots use; after any other instruction (or a call
;;;;   out of Lisp code that might run the VM again) they are loaded again;
;;;; - a comparison and the conditional jump after it become one branch,
;;;;   and jumps in the region GO to their targets;
;;;; - most instructions are translated inline: by VOPs written here,
;;;;   after the manner of Paul Khuong's "SBCL: the ultimate assembly code
;;;;   breadboard" (pvk.ca, 2014) -- arithmetic on the tagged words
;;;;   themselves, a tag test and an operation that branches on overflow,
;;;;   giving NIL when the general case must run instead, and predicates
;;;;   that branch -- or by typed Lisp, which SBCL's own VOPs compile.
;;;;   tests/guile-vm/vops.lisp tests the VOPs.
;;;;
;;;; The VOPs are for SBCL on arm64 and on x86-64 (the feature
;;;; :QUASISCHEME-VOPS), each its own; elsewhere :vop is :jit.

(in-package "QUASISCHEME-GUILE")

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+(and sbcl (or arm64 x86-64)) (pushnew :quasischeme-vops *features*))

(defvar *vm-vops* nil "True once the VOPs are defined (SBCL, on arm64 or x86-64).")

#+quasischeme-vops
(defmacro define-out-of-line (name args form)
  "NAME called, not open-coded, does FORM, its VOP's operation.  It is
compiled when loaded, once the VOP is defined (a file's VOPs aren't
there to compile the file's code, which would call itself)."
  `(setf (fdefinition ',name)
	 (compile nil '(lambda ,args (declare (optimize speed (safety 0))) ,form))))

#+(and sbcl quasischeme-vops arm64)
(progn
  (sb-ext:unlock-package "SB-VM")
  (sb-ext:unlock-package "SB-C")

  (defmacro define-tagged-vop (name args (&rest temps) &body body)
    "NAME, a function of ARGS (any objects) giving a fixnum or NIL.  BODY,
arm64 assembly, leaves the fixnum's tagged word in RES (or branches to
SLOW: NIL, the general case)."
    `(progn
       (sb-c:defknown ,name ,(mapcar (constantly t) args) t
	   (sb-c:flushable sb-c:movable)
	 :overwrite-fndb-silently t)
       (sb-c:define-vop (,name)
	 (:translate ,name)
	 (:policy :fast-safe)
	 ;; tagged words, fixnums or not: any-reg holds a fixnum as one
	 (:args ,@(loop for a in args collect `(,a :scs (sb-vm::descriptor-reg sb-vm::any-reg))))
	 (:results (r :scs (sb-vm::descriptor-reg)))
	 (:temporary (:sc sb-vm::non-descriptor-reg) res ,@temps)
	 (:generator 4
	   ,@body
	   (sb-vm::move r res)
	   (sb-assem:inst b done)
	   slow
	   (sb-vm::move r sb-vm::null-tn)
	   done))
       (define-out-of-line ,name ,args (,name ,@args))))

  (defmacro define-tagged-predicate (name args (&rest temps) condition &body body)
    "NAME, a predicate of ARGS (any objects): BODY, arm64 assembly, sets
the flags so that CONDITION holds when it is true."
    `(progn
       (sb-c:defknown ,name ,(mapcar (constantly t) args) boolean
	   (sb-c:flushable sb-c:movable)
	 :overwrite-fndb-silently t)
       (sb-c:define-vop (,name)
	 (:translate ,name)
	 (:policy :fast-safe)
	 (:args ,@(loop for a in args collect `(,a :scs (sb-vm::descriptor-reg sb-vm::any-reg))))
	 ,@(and temps `((:temporary (:sc sb-vm::non-descriptor-reg) ,@temps)))
	 (:conditional ,condition)
	 (:generator 2 ,@body))
       (define-out-of-line ,name ,args (if (,name ,@args) t nil))))

  ;; Fixnums are words whose low bit (the tag) is clear; an unboxed u64
  ;; that is a fixnum is never negative, so a word is one when its low
  ;; bit and its sign bit are clear.
  (defconstant +u64-tag-mask+ (logior (ash 1 63) sb-vm:fixnum-tag-mask))

  (macrolet ((both-fixnums (x y)
	       `(progn (sb-assem:inst orr res ,x ,y)
		       (sb-assem:inst tst res sb-vm:fixnum-tag-mask)
		       (sb-assem:inst b :ne slow)))
	     (both-u64 (x y)
	       `(progn (sb-assem:inst orr res ,x ,y)
		       (sb-assem:inst tst res +u64-tag-mask+)
		       (sb-assem:inst b :ne slow)))
	     (untag (dst src)
	       `(sb-assem:inst asr ,dst ,src sb-vm:n-fixnum-tag-bits))
	     (divisor (y)
	       ;; neither 0 nor -1 (whose quotient of the most negative
	       ;; fixnum isn't one)
	       `(progn (sb-assem:inst cbz ,y slow)
		       (sb-assem:inst cmn ,y (sb-vm:fixnumize 1))
		       (sb-assem:inst b :eq slow))))

    ;;; Scheme integers that are fixnums: the result, or NIL when it isn't
    ;;; one (or the operands aren't)

    (macrolet ((add-or-sub (name inst)
		 `(progn
		    (define-tagged-vop ,name (x y) ()
		      ;; tagged fixnums add (or subtract) as they are
		      (both-fixnums x y)
		      (sb-assem:inst ,inst res x y)
		      (sb-assem:inst b :vs slow))
		    ;; and with a small constant, whose tagged word is an
		    ;; immediate operand: one tag to test
		    (sb-c:define-vop (,(sb-int:symbolicate name "/C"))
		      (:translate ,name)
		      (:policy :fast-safe)
		      (:args (x :scs (sb-vm::descriptor-reg sb-vm::any-reg)))
		      (:info y)
		      (:arg-types * (:constant (integer 0 1023)))
		      (:results (r :scs (sb-vm::descriptor-reg)))
		      (:temporary (:sc sb-vm::non-descriptor-reg) res)
		      (:generator 2
			(sb-assem:inst tst x sb-vm:fixnum-tag-mask)
			(sb-assem:inst b :ne slow)
			(sb-assem:inst ,inst res x (sb-vm:fixnumize y))
			(sb-assem:inst b :vs slow)
			(sb-vm::move r res)
			(sb-assem:inst b done)
			slow
			(sb-vm::move r sb-vm::null-tn)
			done)))))
      (add-or-sub %vm-fixnum+ adds)
      (add-or-sub %vm-fixnum- subs))

    ;; one of them untagged times the other tagged is the product tagged,
    ;; and it overflows when the high word of the 128-bit product isn't
    ;; the low word's sign
    (define-tagged-vop %vm-fixnum* (x y) (tmp hi)
      (both-fixnums x y)
      (untag tmp x)
      (sb-assem:inst mul res tmp y)
      (sb-assem:inst smulh hi tmp y)
      (sb-assem:inst cmp hi (sb-vm::asr res 63))
      (sb-assem:inst b :ne slow))

    ;; tagged over tagged is the quotient untagged; tagged less the
    ;; quotient times tagged is the remainder tagged
    (define-tagged-vop %vm-fixnum-quotient (x y) ()
      (both-fixnums x y)
      (divisor y)
      (sb-assem:inst sdiv res x y)
      (sb-assem:inst lsl res res sb-vm:n-fixnum-tag-bits))
    (define-tagged-vop %vm-fixnum-remainder (x y) (q)
      (both-fixnums x y)
      (divisor y)
      (sb-assem:inst sdiv q x y)
      (sb-assem:inst msub res q y x))
    ;; the remainder, plus the divisor when their signs differ
    (define-tagged-vop %vm-fixnum-modulo (x y) (q)
      (both-fixnums x y)
      (divisor y)
      (sb-assem:inst sdiv q x y)
      (sb-assem:inst msub res q y x)
      (sb-assem:inst cbz res done-mod)
      (sb-assem:inst eor q res y)
      (sb-assem:inst tbz q 63 done-mod)
      (sb-assem:inst add res res y)
      done-mod)

    ;; the tag bits of both are clear, and stay so
    (define-tagged-vop %vm-fixnum-logand (x y) ()
      (both-fixnums x y)
      (sb-assem:inst and res x y))
    (define-tagged-vop %vm-fixnum-logior (x y) ()
      (both-fixnums x y))		; RES is X ORed with Y already
    (define-tagged-vop %vm-fixnum-logxor (x y) ()
      (both-fixnums x y)
      (sb-assem:inst eor res x y))
    (define-tagged-vop %vm-fixnum-logsub (x y) ()
      (both-fixnums x y)
      (sb-assem:inst bic res x y))

    ;; X shifted left by N, a fixnum from 0 to 63: overflow is shifting
    ;; back not giving X
    (define-tagged-vop %vm-fixnum-ash-left (x n) (count tmp)
      (both-fixnums x n)
      (untag count n)
      (sb-assem:inst cmp count 63)
      (sb-assem:inst b :hi slow)		; negative too
      (sb-assem:inst lsl res x count)
      (sb-assem:inst asr tmp res count)
      (sb-assem:inst cmp tmp x)
      (sb-assem:inst b :ne slow))
    ;; X shifted right by N, a nonnegative fixnum (63 or more as 63): the
    ;; tag bit cleared of what comes into it
    (define-tagged-vop %vm-fixnum-ash-right (x n) (count)
      (both-fixnums x n)
      (sb-assem:inst tbnz n 63 slow)
      (untag count n)
      (sb-assem:inst cmp count 63)
      (sb-assem:inst b :ls in-range)
      (sb-assem:inst mov count 63)
      in-range
      (sb-assem:inst asr res x count)
      (sb-assem:inst and res res (lognot sb-vm:fixnum-tag-mask)))

    ;;; Unboxed u64s that are fixnums (nonnegative): the result, or NIL when
    ;;; it isn't one (or the operands aren't)

    (define-tagged-vop %vm-u64+ (x y) ()
      (both-u64 x y)
      (sb-assem:inst adds res x y)
      (sb-assem:inst b :mi slow))
    (define-tagged-vop %vm-u64- (x y) ()
      (both-u64 x y)
      (sb-assem:inst subs res x y)
      (sb-assem:inst b :mi slow))	; it wraps around: a bignum
    (define-tagged-vop %vm-u64* (x y) (tmp hi)
      (both-u64 x y)
      (untag tmp x)
      (sb-assem:inst mul res tmp y)
      (sb-assem:inst umulh hi tmp y)
      (sb-assem:inst cbnz hi slow)
      (sb-assem:inst tbnz res 63 slow))
    (define-tagged-vop %vm-u64-logand (x y) ()
      (both-u64 x y)
      (sb-assem:inst and res x y))
    (define-tagged-vop %vm-u64-logior (x y) ()
      (both-u64 x y))
    (define-tagged-vop %vm-u64-logxor (x y) ()
      (both-u64 x y)
      (sb-assem:inst eor res x y))
    (define-tagged-vop %vm-u64-logsub (x y) ()
      (both-u64 x y)
      (sb-assem:inst bic res x y))
    ;; shifts by N modulo 64, as the instructions' are
    (define-tagged-vop %vm-u64-lsh (x n) (count tmp)
      (both-u64 x n)
      (sb-assem:inst ubfm count n sb-vm:n-fixnum-tag-bits (+ sb-vm:n-fixnum-tag-bits 5))
      (sb-assem:inst lsl res x count)
      (sb-assem:inst tbnz res 63 slow)
      (sb-assem:inst lsr tmp res count)
      (sb-assem:inst cmp tmp x)
      (sb-assem:inst b :ne slow))
    (define-tagged-vop %vm-u64-rsh (x n) (count)
      (both-u64 x n)
      (sb-assem:inst ubfm count n sb-vm:n-fixnum-tag-bits (+ sb-vm:n-fixnum-tag-bits 5))
      (sb-assem:inst lsr res x count)
      (sb-assem:inst and res res (lognot sb-vm:fixnum-tag-mask))))

  ;;; Predicates

  ;; both fixnums: their tag bits, ORed, clear
  (define-tagged-predicate %vm-fixnums-p (x y) (tmp) :eq
    (sb-assem:inst orr tmp x y)
    (sb-assem:inst tst tmp sb-vm:fixnum-tag-mask))
  ;; an unboxed u64 that is a fixnum; two of them
  (define-tagged-predicate %vm-u64-p (x) () :eq
    (sb-assem:inst tst x +u64-tag-mask+))
  (define-tagged-predicate %vm-u64s-p (x y) (tmp) :eq
    (sb-assem:inst orr tmp x y)
    (sb-assem:inst tst tmp +u64-tag-mask+))
  ;; a fixnum of Guile's, of 62 bits: a fixnum whose top two bits are the
  ;; same
  (define-tagged-predicate %vm-guile-fixnum-p (x) (tmp) :eq
    (sb-assem:inst eor tmp x (sb-vm::lsl x 1))
    (sb-assem:inst tst tmp +u64-tag-mask+))

  ;; X a simple vector and I a fixnum from 1 to its length: word I of X
  ;; is element I - 1
  (sb-c:defknown %vm-vector-word-p (t t) boolean (sb-c:flushable sb-c:movable)
    :overwrite-fndb-silently t)
  (sb-c:define-vop (%vm-vector-word-p)
    (:translate %vm-vector-word-p)
    (:policy :fast-safe)
    (:args (x :scs (sb-vm::descriptor-reg))
	   (i :scs (sb-vm::descriptor-reg sb-vm::any-reg)))
    (:temporary (:sc sb-vm::non-descriptor-reg) tmp index)
    (:conditional)
    (:info target not-p)
    (:generator 6
      (let ((no (if not-p target (sb-assem:gen-label))))
	(sb-assem:inst and tmp x sb-vm:lowtag-mask)
	(sb-assem:inst cmp tmp sb-vm:other-pointer-lowtag)
	(sb-assem:inst b :ne no)
	(sb-assem:inst ldrb tmp (sb-vm::@ x (- sb-vm:other-pointer-lowtag)))
	(sb-assem:inst cmp tmp sb-vm:simple-vector-widetag)
	(sb-assem:inst b :ne no)
	(sb-assem:inst tst i sb-vm:fixnum-tag-mask)
	(sb-assem:inst b :ne no)
	(sb-assem:inst ldr tmp (sb-vm::@ x (- (* sb-vm:vector-length-slot sb-vm:n-word-bytes)
						 sb-vm:other-pointer-lowtag)))
	;; I - 1 below the length, unsigned: I from 1 to the length
	(sb-assem:inst sub index i (sb-vm:fixnumize 1))
	(sb-assem:inst cmp index tmp)
	(cond (not-p (sb-assem:inst b :hs target))
	      (t (sb-assem:inst b :lo target)
		 (sb-assem:emit-label no))))))
  (define-out-of-line %vm-vector-word-p (x i) (if (%vm-vector-word-p x i) t nil))

  (sb-ext:lock-package "SB-C")
  (sb-ext:lock-package "SB-VM")
  (setq *vm-vops* t))

;;; The same VOPs on x86-64, whose instructions have two operands (the
;;; first also the result), a division of fixed registers (RAX, RDX) and
;;; shifts by CL.  All are in the baseline instruction set.
#+(and sbcl quasischeme-vops x86-64)
(progn
  (sb-ext:unlock-package "SB-VM")
  (sb-ext:unlock-package "SB-C")

  (defmacro define-tagged-vop (name args (&rest temps) &body body)
    "NAME, a function of ARGS (any objects) giving a fixnum or NIL.  BODY,
x86-64 assembly, leaves the fixnum's tagged word in RES (or branches to
SLOW: NIL, the general case).  A temporary is a name, or a name and the
offset of its register; RES is one unless TEMPS says where it is."
    (let ((temps (mapcar (lambda (temp) (if (consp temp) temp (list temp nil))) temps)))
      (unless (assoc 'res temps) (push '(res nil) temps))
      `(progn
	 (sb-c:defknown ,name ,(mapcar (constantly t) args) t
	     (sb-c:flushable sb-c:movable)
	   :overwrite-fndb-silently t)
	 (sb-c:define-vop (,name)
	   (:translate ,name)
	   (:policy :fast-safe)
	   (:args ,@(loop for a in args
			  collect `(,a :scs (sb-vm::descriptor-reg sb-vm::any-reg) :to (:eval 1))))
	   (:results (r :scs (sb-vm::descriptor-reg)))
	   ,@(loop for (temp offset) in temps
		   collect `(:temporary (:sc sb-vm::unsigned-reg ,@(and offset `(:offset ,offset))
					 :from (:argument 0) :to (:result 0)
					 ,@(and (eq temp 'res) '(:target r)))
				       ,temp))
	   ,@(and (assoc 'rdx temps) '((:ignore rdx))) ; the division's
	   (:generator 4
	     (let ((slow (sb-assem:gen-label)) (done (sb-assem:gen-label)))
	       (sb-assem:assemble () ,@body)
	       (sb-vm::move r res)
	       (sb-assem:emit-label done)
	       (sb-assem:assemble (:elsewhere)
		 (sb-assem:emit-label slow)
		 (sb-vm::move r sb-vm::null-tn)
		 (sb-assem:inst jmp done)))))
	 (define-out-of-line ,name ,args (,name ,@args)))))

  (defmacro define-tagged-predicate (name args (&rest temps) condition &body body)
    "NAME, a predicate of ARGS (any objects): BODY, x86-64 assembly, sets
the flags so that CONDITION holds when it is true."
    `(progn
       (sb-c:defknown ,name ,(mapcar (constantly t) args) boolean
	   (sb-c:flushable sb-c:movable)
	 :overwrite-fndb-silently t)
       (sb-c:define-vop (,name)
	 (:translate ,name)
	 (:policy :fast-safe)
	 (:args ,@(loop for a in args
			collect `(,a :scs (sb-vm::descriptor-reg sb-vm::any-reg) :to :save)))
	 ,@(loop for temp in temps
		 collect `(:temporary (:sc sb-vm::unsigned-reg :from (:argument 0)) ,temp))
	 (:conditional ,condition)
	 (:generator 2 ,@body))
       (define-out-of-line ,name ,args (if (,name ,@args) t nil))))

  (macrolet ((both-fixnums (x y)
	       `(progn (sb-assem:inst mov res ,x)
		       (sb-assem:inst or res ,y)
		       (sb-assem:inst test :byte res sb-vm:fixnum-tag-mask)
		       (sb-assem:inst jmp :ne slow)))
	     (both-u64 (x y)
	       ;; the sign flag is the OR's sign bit
	       `(progn (sb-assem:inst mov res ,x)
		       (sb-assem:inst or res ,y)
		       (sb-assem:inst jmp :s slow)
		       (sb-assem:inst test :byte res sb-vm:fixnum-tag-mask)
		       (sb-assem:inst jmp :ne slow)))
	     (divide (y)
	       ;; RAX, X, by Y, neither 0 nor -1 (whose quotient of the most
	       ;; negative fixnum isn't one)
	       `(progn (sb-assem:inst test ,y ,y)
		       (sb-assem:inst jmp :e slow)
		       (sb-assem:inst cmp ,y (sb-vm:fixnumize -1))
		       (sb-assem:inst jmp :e slow)
		       (sb-assem:inst cqo)
		       (sb-assem:inst idiv ,y))))

    ;;; Scheme integers that are fixnums

    (macrolet ((add-or-sub (name inst)
		 `(progn
		    (define-tagged-vop ,name (x y) ()
		      (both-fixnums x y)
		      (sb-assem:inst mov res x)
		      (sb-assem:inst ,inst res y)
		      (sb-assem:inst jmp :o slow))
		    (sb-c:define-vop (,(sb-int:symbolicate name "/C"))
		      (:translate ,name)
		      (:policy :fast-safe)
		      (:args (x :scs (sb-vm::descriptor-reg sb-vm::any-reg) :target r))
		      (:info y)
		      (:arg-types * (:constant (integer 0 1023)))
		      (:results (r :scs (sb-vm::descriptor-reg)))
		      (:generator 2
			(let ((slow (sb-assem:gen-label)) (done (sb-assem:gen-label)))
			  (sb-assem:inst test :byte x sb-vm:fixnum-tag-mask)
			  (sb-assem:inst jmp :ne slow)
			  (sb-vm::move r x)
			  (sb-assem:inst ,inst r (sb-vm:fixnumize y))
			  (sb-assem:inst jmp :o slow)
			  (sb-assem:emit-label done)
			  (sb-assem:assemble (:elsewhere)
			    (sb-assem:emit-label slow)
			    (sb-vm::move r sb-vm::null-tn)
			    (sb-assem:inst jmp done))))))))
      (add-or-sub %vm-fixnum+ add)
      (add-or-sub %vm-fixnum- sub))

    ;; one of them untagged times the other tagged is the product tagged
    (define-tagged-vop %vm-fixnum* (x y) ()
      (both-fixnums x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst sar res sb-vm:n-fixnum-tag-bits)
      (sb-assem:inst imul res y)
      (sb-assem:inst jmp :o slow))

    ;; tagged over tagged is the quotient untagged, and the remainder
    ;; tagged
    (define-tagged-vop %vm-fixnum-quotient (x y) ((res sb-vm::rax-offset) (rdx sb-vm::rdx-offset))
      (both-fixnums x y)
      (sb-assem:inst mov res x)
      (divide y)
      (sb-assem:inst shl res sb-vm:n-fixnum-tag-bits))
    (define-tagged-vop %vm-fixnum-remainder (x y) ((rax sb-vm::rax-offset) (res sb-vm::rdx-offset))
      (both-fixnums x y)
      (sb-assem:inst mov rax x)
      (divide y))
    ;; the remainder, plus the divisor when their signs differ
    (define-tagged-vop %vm-fixnum-modulo (x y) ((rax sb-vm::rax-offset) (res sb-vm::rdx-offset))
      (both-fixnums x y)
      (sb-assem:inst mov rax x)
      (divide y)
      (sb-assem:inst test res res)
      (sb-assem:inst jmp :e done-mod)
      (sb-assem:inst mov rax res)
      (sb-assem:inst xor rax y)
      (sb-assem:inst jmp :ns done-mod)
      (sb-assem:inst add res y)
      done-mod)

    ;; the tag bits of both are clear, and stay so
    (define-tagged-vop %vm-fixnum-logand (x y) ()
      (both-fixnums x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst and res y))
    (define-tagged-vop %vm-fixnum-logior (x y) ()
      (both-fixnums x y))		; RES is X ORed with Y already
    (define-tagged-vop %vm-fixnum-logxor (x y) ()
      (both-fixnums x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst xor res y))
    (define-tagged-vop %vm-fixnum-logsub (x y) ()
      (both-fixnums x y)
      (sb-assem:inst mov res y)
      (sb-assem:inst not res)
      (sb-assem:inst and res x))

    ;; X shifted left by N, a fixnum from 0 to 63: overflow is shifting
    ;; back not giving X
    (define-tagged-vop %vm-fixnum-ash-left (x n) ((count sb-vm::rcx-offset) tmp)
      (both-fixnums x n)
      (sb-assem:inst mov count n)
      (sb-assem:inst sar count sb-vm:n-fixnum-tag-bits)
      (sb-assem:inst cmp count 63)
      (sb-assem:inst jmp :a slow)	; negative too
      (sb-assem:inst mov res x)
      (sb-assem:inst shl res :cl)
      (sb-assem:inst mov tmp res)
      (sb-assem:inst sar tmp :cl)
      (sb-assem:inst cmp tmp x)
      (sb-assem:inst jmp :ne slow))
    ;; X shifted right by N, a nonnegative fixnum (63 or more as 63): the
    ;; tag bit cleared of what comes into it
    (define-tagged-vop %vm-fixnum-ash-right (x n) ((count sb-vm::rcx-offset))
      (both-fixnums x n)
      (sb-assem:inst mov count n)
      (sb-assem:inst sar count sb-vm:n-fixnum-tag-bits)
      (sb-assem:inst jmp :s slow)
      (sb-assem:inst cmp count 63)
      (sb-assem:inst jmp :be in-range)
      (sb-assem:inst mov count 63)
      in-range
      (sb-assem:inst mov res x)
      (sb-assem:inst sar res :cl)
      (sb-assem:inst and res (lognot sb-vm:fixnum-tag-mask)))

    ;;; Unboxed u64s that are fixnums (nonnegative)

    (define-tagged-vop %vm-u64+ (x y) ()
      (both-u64 x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst add res y)
      (sb-assem:inst jmp :s slow))
    (define-tagged-vop %vm-u64- (x y) ()
      (both-u64 x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst sub res y)
      (sb-assem:inst jmp :s slow))	; it wraps around: a bignum
    ;; neither is negative, so a product below 2^63 is one that doesn't
    ;; overflow as a signed one
    (define-tagged-vop %vm-u64* (x y) ()
      (both-u64 x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst shr res sb-vm:n-fixnum-tag-bits)
      (sb-assem:inst imul res y)
      (sb-assem:inst jmp :o slow))
    (define-tagged-vop %vm-u64-logand (x y) ()
      (both-u64 x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst and res y))
    (define-tagged-vop %vm-u64-logior (x y) ()
      (both-u64 x y))
    (define-tagged-vop %vm-u64-logxor (x y) ()
      (both-u64 x y)
      (sb-assem:inst mov res x)
      (sb-assem:inst xor res y))
    (define-tagged-vop %vm-u64-logsub (x y) ()
      (both-u64 x y)
      (sb-assem:inst mov res y)
      (sb-assem:inst not res)
      (sb-assem:inst and res x))
    ;; shifts by N modulo 64, as the instructions' are, and the
    ;; processor's by CL
    (define-tagged-vop %vm-u64-lsh (x n) ((count sb-vm::rcx-offset) tmp)
      (both-u64 x n)
      (sb-assem:inst mov count n)
      (sb-assem:inst shr count sb-vm:n-fixnum-tag-bits)
      (sb-assem:inst mov res x)
      (sb-assem:inst shl res :cl)
      (sb-assem:inst test res res)
      (sb-assem:inst jmp :s slow)
      (sb-assem:inst mov tmp res)
      (sb-assem:inst shr tmp :cl)
      (sb-assem:inst cmp tmp x)
      (sb-assem:inst jmp :ne slow))
    (define-tagged-vop %vm-u64-rsh (x n) ((count sb-vm::rcx-offset))
      (both-u64 x n)
      (sb-assem:inst mov count n)
      (sb-assem:inst shr count sb-vm:n-fixnum-tag-bits)
      (sb-assem:inst mov res x)
      (sb-assem:inst shr res :cl)
      (sb-assem:inst and res (lognot sb-vm:fixnum-tag-mask))))

  ;;; Predicates.  A word whose top and low bits must be clear is rotated
  ;;; left by one, which brings them together: one test, of its low two.

  (define-tagged-predicate %vm-fixnums-p (x y) (tmp) :e
    (sb-assem:inst mov tmp x)
    (sb-assem:inst or tmp y)
    (sb-assem:inst test :byte tmp sb-vm:fixnum-tag-mask))
  (define-tagged-predicate %vm-u64-p (x) (tmp) :e
    (sb-assem:inst mov tmp x)
    (sb-assem:inst rol tmp 1)
    (sb-assem:inst test :byte tmp 3))
  (define-tagged-predicate %vm-u64s-p (x y) (tmp) :e
    (sb-assem:inst mov tmp x)
    (sb-assem:inst or tmp y)
    (sb-assem:inst rol tmp 1)
    (sb-assem:inst test :byte tmp 3))
  ;; a fixnum of Guile's, of 62 bits: a fixnum whose top two bits are the
  ;; same
  (define-tagged-predicate %vm-guile-fixnum-p (x) (tmp) :e
    (sb-assem:inst lea tmp (sb-vm::ea x x))
    (sb-assem:inst xor tmp x)
    (sb-assem:inst rol tmp 1)
    (sb-assem:inst test :byte tmp 3))

  ;; X a simple vector and I a fixnum from 1 to its length: word I of X
  ;; is element I - 1
  (sb-c:defknown %vm-vector-word-p (t t) boolean (sb-c:flushable sb-c:movable)
    :overwrite-fndb-silently t)
  (sb-c:define-vop (%vm-vector-word-p)
    (:translate %vm-vector-word-p)
    (:policy :fast-safe)
    (:args (x :scs (sb-vm::descriptor-reg) :to :save)
	   (i :scs (sb-vm::descriptor-reg sb-vm::any-reg) :to :save))
    (:temporary (:sc sb-vm::unsigned-reg :from (:argument 0)) tmp)
    (:conditional)
    (:info target not-p)
    (:generator 6
      (let ((no (if not-p target (sb-assem:gen-label))))
	(sb-assem:inst lea tmp (sb-vm::ea (- sb-vm:other-pointer-lowtag) x))
	(sb-assem:inst test :byte tmp sb-vm:lowtag-mask)
	(sb-assem:inst jmp :ne no)
	(sb-assem:inst cmp :byte (sb-vm::ea tmp) sb-vm:simple-vector-widetag)
	(sb-assem:inst jmp :ne no)
	(sb-assem:inst test :byte i sb-vm:fixnum-tag-mask)
	(sb-assem:inst jmp :ne no)
	;; I - 1 below the length, unsigned: I from 1 to the length
	(sb-assem:inst lea tmp (sb-vm::ea (- (sb-vm:fixnumize 1)) i))
	(sb-assem:inst cmp tmp (sb-vm::ea (- (* sb-vm:vector-length-slot sb-vm:n-word-bytes)
					     sb-vm:other-pointer-lowtag)
					  x))
	(cond (not-p (sb-assem:inst jmp :ae target))
	      (t (sb-assem:inst jmp :b target)
		 (sb-assem:emit-label no))))))
  (define-out-of-line %vm-vector-word-p (x i) (if (%vm-vector-word-p x i) t nil))

  (sb-ext:lock-package "SB-C")
  (sb-ext:lock-package "SB-VM")
  (setq *vm-vops* t))

;;; ------------------------------------------------------------------
;;; The translation (used only when the VOPs are defined)

(defparameter +reload+ '(setq %stack (vm-stack vm) %sp (vm-sp vm))
  "Load the stack and the stack pointer again.")

(defun cached (form)
  "FORM, an instruction's, reading and writing slots through %STACK and %SP."
  `(macrolet ((vm-slot (vm j) (declare (ignore vm)) (list 'svref '%stack (list '- '%sp j))))
     ,form))

(defun out-call (form)
  "FORM, which may run the VM (growing its stack), then the reload."
  `(prog1 ,form ,+reload+))

(defparameter +cached-ops+
  '("mov" "long-mov" "make-immediate" "make-short-immediate" "make-long-immediate"
    "make-long-long-immediate" "instrument-entry" "instrument-loop" "handle-interrupts"
    "untag-fixnum" "tag-fixnum" "untag-char" "tag-char" "s64->f64"
    "uadd" "usub" "umul" "uadd/immediate" "usub/immediate" "umul/immediate"
    "ulogand" "ulogior" "ulogxor" "ulogand/immediate" "ulogsub"
    "ulsh" "ursh" "srsh" "ulsh/immediate" "ursh/immediate" "srsh/immediate"
    "fadd" "fsub" "fmul" "fdiv" "scm-ref" "scm-ref/immediate" "word-ref/immediate"
    "eq?" "eq-immediate?" "immediate-tag=?" "heap-tag=?" "u64=?" "u64<?" "s64<?"
    "s64-imm=?" "u64-imm<?" "imm-u64<?" "s64-imm<?" "imm-s64<?" "f64=?" "f64<?"
    "=?" "heap-numbers-equal?" "<?")
  "Instructions that change nothing but slots (and the comparison result),
calling nothing that might run the VM.")

(defvar *vop-translators* (make-hash-table :test 'equal)
  "Instruction name -> a function of its operands, IP and NEXT returning a
form (as a handler's: its value is where to go) better than the handler's,
in which VM-SLOT is the cached stack's, or NIL.")

(defmacro deftranslator (name lambda-list &body body)
  `(setf (gethash ,name *vop-translators*) (lambda ,lambda-list ,@body)))

(defvar *vop-peepholes* (make-hash-table :test 'equal)
  "Instruction name -> a function of the instructions from one of its (as
VOP-INSTRUCTION-FORM's) and GOTO returning a form doing it and some after
it, then going on; or NIL.  The instructions after keep their own tags.")

(defvar *vop-comparisons* (make-hash-table :test 'equal)
  "Comparison instruction name -> a function of its operands and DEST
returning a form that branches: DEST, of :less, :equal, :none or
:invalid (the comparison's result), gives the form going where the
following conditional jump does then; and the instruction.")

(defmacro defcomparison (name (operands dest &optional (op (gensym))) &body body)
  `(setf (gethash ,name *vop-comparisons*)
	 (lambda (,operands ,dest ,op) (declare (ignorable ,op)) ,@body)))

(defun jump-taken-p (jump result)
  "Whether conditional jump JUMP is taken when the comparison gave RESULT."
  (let ((name (vm-op-name jump)))
    (cond ((string= name "jl") (eq result :less))
	  ((string= name "jnl") (not (eq result :less)))
	  ((string= name "je") (eq result :equal))
	  ((string= name "jne") (not (eq result :equal)))
	  ((string= name "jge") (eq result :none))
	  ((string= name "jnge") (not (eq result :none))))))

(defparameter +conditional-jumps+ '("jl" "jnl" "je" "jne" "jge" "jnge"))

(defun vop-instruction-form (instructions tags)
  "The first of INSTRUCTIONS, translated for the :vop backend: a form
going where it does (a statement of the region's TAGBODY)."
  (destructuring-bind (ip op operands next) (first instructions)
    (let ((name (vm-op-name op))
	  (following (second instructions))
	  (fused nil))
      (flet ((goto (target)
	       (let ((tag (gethash target tags)))
		 (if tag `(go ,tag) `(return-from region ,target)))))
	(cond
	  ;; an instruction and those after it, together
	  ((let ((f (gethash name *vop-peepholes*)))
	     (and f (setq fused (funcall f instructions #'goto))))
	   (cached fused))
	  ;; a comparison and the conditional jump after it: one branch
	  ((and following (eql (first following) next) (gethash name *vop-comparisons*)
		(member (vm-op-name (second following)) +conditional-jumps+ :test #'string=))
	   (destructuring-bind (jip jop (offset) jnext) following
	     (cached
	      (funcall (gethash name *vop-comparisons*) operands
		       (lambda (result)
			 (goto (if (jump-taken-p jop result) (+ jip offset) jnext)))
		       op))))
	  ((gethash name *vop-control*)
	   (cached (funcall (gethash name *vop-control*) operands ip next #'goto)))
	  (t
	   (let ((special (let ((f (gethash name *vop-translators*)))
			    (and f (funcall f operands ip next)))))
	     (cond (special (transfer-form (cached special) next tags))
		   ((member name +cached-ops+ :test #'string=)
		    (transfer-form (cached (instruction-form op ip operands next)) next tags))
		   (t (transfer-form (instruction-form op ip operands next) next tags +reload+))))))))))

;;; Jumps, calls and returns

(defvar *vop-control* (make-hash-table :test 'equal)
  "Instruction name -> a function of its operands, IP, NEXT and GOTO (a
function of an IP giving a form going there) returning a form that goes
where the instruction does.")

(defmacro defcontrol (name lambda-list &body body)
  `(setf (gethash ,name *vop-control*) (lambda ,lambda-list ,@body)))

(defcontrol "j" (operands ip next goto)
  (declare (ignore next))
  (funcall goto (+ ip (first operands))))

(dolist (name +conditional-jumps+)
  (let ((name name))
    (defcontrol name (operands ip next goto)
      (let ((target (+ ip (first operands))) (op (gethash name *vm-ops-by-name*)))
	`(case (vm-compare vm)
	   ,@(loop for result in '(:less :equal :none)
		   collect `(,result ,(funcall goto (if (jump-taken-p op result) target next))))
	   (t ,(funcall goto (if (jump-taken-p op :invalid) target next))))))))

(defvar *region-image* nil
  "While a region of it is translated for the :vop backend, the image.")

(defun return-address (next)
  "A form whose value is the code pointer to NEXT, in the region's image."
  (if *region-image*
      `',(make-code-pointer *region-image* next)
      `(make-code-pointer image ,next)))

(defun frame-size-form (n &optional fill)
  "Set the frame's size to N locals, as SET-FRAME-SIZE, through %STACK and %SP."
  `(let ((new (+ (vm-fp vm) ,n)))
     (declare (fixnum new))
     (when (>= (+ new 1) (length %stack))
       (grow-stack vm (+ new 1))
       (setq %stack (vm-stack vm)))
     ,@(and fill `((when (> new %sp) (fill %stack ,fill :start (+ %sp 1) :end (+ new 1)))))
     (setf (vm-sp vm) new)
     (setq %sp new)))

(defcontrol "call-label" (operands ip next goto)
  (destructuring-bind (proc nlocals label) operands
    `(let ((new-fp (+ (vm-fp vm) ,proc)))
       (declare (fixnum new-fp))
       (when (>= (+ new-fp ,nlocals 1) (length %stack))
	 (grow-stack vm (+ new-fp ,nlocals 1))
	 (setq %stack (vm-stack vm)))
       (setf (svref %stack new-fp) nil
	     (svref %stack (- new-fp 1)) ,(return-address next)
	     (svref %stack (- new-fp 2)) ,proc)
       (setf (vm-fp vm) new-fp)
       (setf (vm-sp vm) (+ new-fp ,nlocals))
       (setq %sp (+ new-fp ,nlocals))
       ,(funcall goto (+ ip label)))))

(defcontrol "tail-call-label" (operands ip next goto)
  (declare (ignore next))
  (funcall goto (+ ip (first operands))))

;; a return to code in the image goes on from there
(defcontrol "return-values" (operands ip next goto)
  (declare (ignore operands ip next goto))
  `(let* ((fp (vm-fp vm)) (ra (svref %stack (- fp 1))))
     (declare (fixnum fp))
     (if (and (code-pointer-p ra) (eq (code-pointer-image ra) image))
	 (progn (setf (vm-fp vm) (- fp (the fixnum (svref %stack (- fp 2)))))
		(setq ip (code-pointer-word ra))
		(go dispatch))
	 (return-from region (return-from-frame vm)))))

(defcontrol "reset-frame" (operands ip next goto)
  (declare (ignore ip))
  `(progn ,(frame-size-form (first operands)) ,(funcall goto next)))

(defcontrol "alloc-frame" (operands ip next goto)
  (declare (ignore ip))
  `(progn ,(frame-size-form (first operands) '+unbound+) ,(funcall goto next)))

(defcontrol "assert-nargs-ee/locals" (operands ip next goto)
  (declare (ignore ip))
  (destructuring-bind (expected nlocals) operands
    `(progn (unless (= (- %sp (vm-fp vm)) ,expected)
	      (wrong-num-args vm))
	    ,(frame-size-form (+ expected nlocals) '+unbound+)
	    ,(funcall goto next))))

;;; Comparisons

(defun compare< (x y)
  "<? and f64<?'s result, in general."
  (cond ((< x y) :less)
	((or (nan-p x) (nan-p y)) :invalid)
	(t :none)))

(macrolet ((both (name test fast general)
	     ;; comparing two slots: FAST when both are fixnums
	     `(defcomparison ,name (operands dest)
		(destructuring-bind (a b) operands
		  `(let ((x (vm-slot vm ,a)) (y (vm-slot vm ,b)))
		     (if (%vm-fixnums-p x y)
			 (if (,',fast (sb-ext:truly-the fixnum x) (sb-ext:truly-the fixnum y))
			     ,(funcall dest ,test) ,(funcall dest :none))
			 (if ,',general ,(funcall dest ,test) ,(funcall dest :none)))))))
	   (immediate (name test fast general)
	     ;; a slot and an immediate
	     `(defcomparison ,name (operands dest)
		(destructuring-bind (a imm) operands
		  `(let ((x (vm-slot vm ,a)))
		     (if (typep x 'fixnum)
			 (if (let ((x (sb-ext:truly-the fixnum x))) ,,fast)
			     ,(funcall dest ,test) ,(funcall dest :none))
			 (if ,,general ,(funcall dest ,test) ,(funcall dest :none))))))))
  (both "=?" :equal eq (= x y))
  (both "u64=?" :equal eq (= x y))
  (both "u64<?" :less < (< x y))
  (both "s64<?" :less < (< (s64 x) (s64 y)))
  ;; an unboxed u64 is never negative; an s64 that is a fixnum is itself
  (immediate "s64-imm=?" :equal `(= x ,imm) `(= (s64 x) ,imm))
  (immediate "u64-imm<?" :less `(< x ,imm) `(< x ,imm))
  (immediate "imm-u64<?" :less `(< ,imm x) `(< ,imm x))
  (immediate "s64-imm<?" :less `(< x ,imm) `(< (s64 x) ,imm))
  (immediate "imm-s64<?" :less `(< ,imm x) `(< ,imm (s64 x))))

(defcomparison "<?" (operands dest)
  (destructuring-bind (a b) operands
    `(let ((x (vm-slot vm ,a)) (y (vm-slot vm ,b)))
       (if (%vm-fixnums-p x y)
	   (if (< (sb-ext:truly-the fixnum x) (sb-ext:truly-the fixnum y))
	       ,(funcall dest :less) ,(funcall dest :none))
	   (case (compare< x y)
	     (:less ,(funcall dest :less))
	     (:invalid ,(funcall dest :invalid))
	     (t ,(funcall dest :none)))))))

(defcomparison "f64<?" (operands dest)
  (destructuring-bind (a b) operands
    `(let ((x (vm-slot vm ,a)) (y (vm-slot vm ,b)))
       (if (and (typep x 'double-float) (typep y 'double-float))
	   (cond ((< x y) ,(funcall dest :less))
		 ((and (= x x) (= y y)) ,(funcall dest :none))
		 (t ,(funcall dest :invalid)))
	   (case (compare< x y)
	     (:less ,(funcall dest :less))
	     (:invalid ,(funcall dest :invalid))
	     (t ,(funcall dest :none)))))))

;;; Type tests: Guile's tags, as tests of the Lisp objects

(defparameter +immediate-constants+
  `((,+scm-false+ . qs:false) (,+scm-nil+ . *elisp-nil*) (,+scm-null+ . nil) (,+scm-true+ . qs:true)
    (,+scm-unspecified+ . *unspecified*) (,+scm-undefined+ . +unbound+) (,+scm-eof+ . qs:eof-object))
  "The SCM bits of Guile's immediate constants, and forms whose values are
their objects here.")

(defun immediate-tag-test (x mask tag)
  "A form true when X's SCM bits, masked by MASK, are TAG (as
immediate-tag=?), or NIL if there's none better than the handler's."
  (flet ((constants ()
	   (loop for (bits . form) in +immediate-constants+
		 when (= (logand bits mask) tag) collect `(eq ,x ,form))))
    (cond ((and (= mask 3) (= tag 2)) `(%vm-guile-fixnum-p ,x)) ; fixnum?
	  ((and (= mask 255) (= tag 12)) `(characterp ,x))	     ; char?
	  ((and (= mask 7) (= tag 0))				     ; heap-object?
	   `(not (or (%vm-guile-fixnum-p ,x) (characterp ,x)
		     ,@(loop for (nil . form) in +immediate-constants+ collect `(eq ,x ,form)))))
	  ;; the constants: their low byte is 4, which no fixnum's, char's
	  ;; or heap object's is
	  ((and (= (logand mask 15) 15) (= (logand tag 15) 4))
	   `(or ,@(constants))))))

(defun heap-tag-answer (type mask tag)
  "Whether heap-tag=? of MASK and TAG is true of every object of TYPE
(cons or simple-vector): :yes, :no or NIL (it depends)."
  (ecase type
    ;; a pair's first word is its car's bits, the low one clear
    (cons (cond ((logbitp 0 tag) :no)
		((= mask 1) :yes)))
    ;; a vector's is its length, shifted, and 13
    (simple-vector
     (cond ((zerop (logand mask (lognot 255))) (if (= (logand 13 mask) tag) :yes :no))
	   ((/= (logand tag 255) (logand 13 mask 255)) :no)))))

(defcomparison "immediate-tag=?" (operands dest op)
  (destructuring-bind (obj mask tag) operands
    (let ((test (immediate-tag-test 'x mask tag)))
      `(if ,(if test
		`(let ((x (vm-slot vm ,obj))) ,test)
		`(macrolet ((compare (test result) (declare (ignore result)) test))
		   ,(instruction-form op 0 operands 0)))
	   ,(funcall dest :equal) ,(funcall dest :none)))))

(defcomparison "heap-tag=?" (operands dest op)
  (destructuring-bind (obj mask tag) operands
    (flet ((answer (type)
	     (ecase (heap-tag-answer type mask tag)
	       (:yes (funcall dest :equal))
	       (:no (funcall dest :none))
	       ((nil) `(go general)))))
      `(let ((x (vm-slot vm ,obj)))
	 (tagbody
	    (cond ((consp x) ,(answer 'cons))
		  ((simple-vector-p x) ,(answer 'simple-vector)))
	  general
	    (if (= (logand (heap-header x) ,mask) ,tag) ,(funcall dest :equal) ,(funcall dest :none)))))))

(defcomparison "eq-immediate?" (operands dest op)
  (destructuring-bind (a bits) operands
    (let* ((bits (ldb (byte 64 0) bits))
	   (constant (assoc bits +immediate-constants+))
	   (literal (handler-case (list (scm-from-bits bits)) (error () nil))))
      `(if ,(cond (constant `(eq (vm-slot vm ,a) ,(cdr constant)))
		  ((and literal (literal-immediate-p (first literal)))
		   `(eq (vm-slot vm ,a) ',(first literal)))
		  (t `(macrolet ((compare (test result) (declare (ignore result)) test))
			,(instruction-form op 0 operands 0))))
	   ,(funcall dest :equal) ,(funcall dest :none)))))

;; the rest, by their handlers: true if equal
(macrolet ((by-handler (&rest names)
	     `(progn
		,@(loop for name in names
			collect `(defcomparison ,name (operands dest op)
				   `(if (macrolet ((compare (test result) (declare (ignore result)) test))
					  ,(instruction-form op 0 operands 0))
					,(funcall dest :equal) ,(funcall dest :none)))))))
  (by-handler "eq?" "f64=?" "heap-numbers-equal?"))

;;; Arithmetic: the VOPs, else the general case

(defparameter +scm-vops+
  '(("add" . %vm-fixnum+) ("sub" . %vm-fixnum-) ("mul" . %vm-fixnum*)
    ("quo" . %vm-fixnum-quotient) ("rem" . %vm-fixnum-remainder) ("mod" . %vm-fixnum-modulo)
    ("logand" . %vm-fixnum-logand) ("logior" . %vm-fixnum-logior)
    ("logxor" . %vm-fixnum-logxor) ("logsub" . %vm-fixnum-logsub)
    ("add/immediate" . %vm-fixnum+) ("sub/immediate" . %vm-fixnum-)
    ("lsh" . %vm-fixnum-ash-left) ("rsh" . %vm-fixnum-ash-right)
    ("lsh/immediate" . %vm-fixnum-ash-left) ("rsh/immediate" . %vm-fixnum-ash-right))
  "Intrinsics of two Scheme values (or a value and an unsigned count) and
the VOPs that are their fixnum cases.")

(defun intrinsic-translator (immediate)
  "A translator of intrinsic calls of a result and two operands, the
second IMMEDIATE (a constant) or not: the VOP, the intrinsic when it
gives NIL."
  (lambda (operands ip next)
    (declare (ignore ip))
    (destructuring-bind (dst a b idx) operands
      (let ((vop (cdr (assoc (intrinsic-name idx) +scm-vops+ :test #'equal))))
	(when (and vop immediate (eq vop '%vm-fixnum-ash-left) (> b 63)) (setq vop nil))
	(and vop
	     `(let* ((x (vm-slot vm ,a))
		     (y ,(cond ((not immediate) `(vm-slot vm ,b))
			       ((eq vop '%vm-fixnum-ash-right) (min b 63))
			       (t b)))
		     (r (or (,vop x y) ,(out-call `(funcall (the function (intrinsic ,idx)) x ,(if immediate b 'y))))))
		(setf (vm-slot vm ,dst) r)
		,next))))))

(setf (gethash "call-scm<-scm-scm" *vop-translators*) (intrinsic-translator nil)
      (gethash "call-scm<-scm-u64" *vop-translators*) (intrinsic-translator nil)
      (gethash "call-scm<-scm-uimm" *vop-translators*) (intrinsic-translator t))

;; unboxed u64s: those that are fixnums by the VOPs, else as the handlers
(defun unsigned-translator (name vop immediate general)
  "Translate instruction NAME, of operands DST, A and B (IMMEDIATE, or a
slot), by VOP, or, when it gives NIL, GENERAL: a form of X and Y."
  (setf (gethash name *vop-translators*)
	(lambda (operands ip next)
	  (declare (ignore ip))
	  (destructuring-bind (dst a b) operands
	    `(let ((x (vm-slot vm ,a)) (y ,(if immediate b `(vm-slot vm ,b))))
	       (setf (vm-slot vm ,dst) (or (,vop x y) ,general))
	       ,next)))))

(loop for (name vop general) in '(("uadd" %vm-u64+ (u64 (+ x y))) ("usub" %vm-u64- (u64 (- x y)))
				  ("umul" %vm-u64* (u64 (* x y))) ("ulogand" %vm-u64-logand (u64 (logand x y)))
				  ("ulogior" %vm-u64-logior (u64 (logior x y)))
				  ("ulogxor" %vm-u64-logxor (u64 (logxor x y)))
				  ("ulogsub" %vm-u64-logsub (u64 (logandc2 x y)))
				  ("ulsh" %vm-u64-lsh (u64 (ash x (logand y 63))))
				  ("ursh" %vm-u64-rsh (u64 (ash x (- (logand y 63)))))
				  ;; a u64 that is a fixnum is its s64
				  ("srsh" %vm-u64-rsh (u64 (ash (s64 x) (- (logand y 63))))))
      do (unsigned-translator name vop nil general)
	 (let ((immediate (format nil "~A/immediate" name)))
	   (when (gethash immediate *vm-op-sources*)
	     (unsigned-translator immediate vop t general))))

;;; Conversions

(defun conversion-translator (name type fast general &optional intrinsics)
  "Translate NAME, of operands DST and SRC (and an intrinsic's index), when
the intrinsic is one of INTRINSICS (if given): FAST when X, the source, is
of TYPE, else GENERAL, a function of the index giving a form of X."
  (setf (gethash name *vop-translators*)
	(lambda (operands ip next)
	  (declare (ignore ip))
	  (destructuring-bind (dst src &optional idx) operands
	    (and (or (null intrinsics) (member (intrinsic-name idx) intrinsics :test #'equal))
		 `(let ((x (vm-slot vm ,src)))
		    (setf (vm-slot vm ,dst)
			  (if ,(if (eq type :u64) '(%vm-u64-p x) `(typep x ',type))
			      (let ((x (sb-ext:truly-the ,(if (eq type :u64) 'fixnum type) x))) ,fast)
			      ,(funcall general idx)))
		    ,next))))))

(flet ((call-intrinsic (idx) `(u64 (funcall (the function (intrinsic ,idx)) x))))
  ;; a u64 or s64 holds its bits, nonnegative: one that is a fixnum is its
  ;; own integer, and a fixnum that isn't negative its own u64 or s64
  (conversion-translator "untag-fixnum" :u64 'x (constantly '(u64 x)))
  (conversion-translator "tag-fixnum" 'fixnum 'x (constantly '(s64 x)))
  (conversion-translator "call-u64<-scm" :u64 'x #'call-intrinsic '("scm->u64" "scm->u64/truncate"))
  (conversion-translator "call-s64<-scm" :u64 'x #'call-intrinsic '("scm->s64"))
  (conversion-translator "call-scm<-u64" :u64 'x (constantly 'x) '("u64->scm"))
  (conversion-translator "call-scm<-s64" 'fixnum 'x (constantly '(s64 x)) '("s64->scm"))
  (conversion-translator "untag-char" 'character '(char-code x) (constantly '(char-code x)))
  (conversion-translator "tag-char" '(mod #.char-code-limit) '(code-char x) (constantly '(code-char x)))
  (conversion-translator "s64->f64" 'fixnum '(coerce x 'double-float)
			 (constantly '(coerce (s64 x) 'double-float))))

;; flonums: unboxed, as SBCL's VOPs do them, and boxed again
(dolist (name '("fadd" "fsub" "fmul"))
  (let ((op (cdr (assoc name '(("fadd" . +) ("fsub" . -) ("fmul" . *)) :test #'equal))))
    (setf (gethash name *vop-translators*)
	  (lambda (operands ip next)
	    (declare (ignore ip))
	    (destructuring-bind (dst a b) operands
	      `(let ((x (vm-slot vm ,a)) (y (vm-slot vm ,b)))
		 (setf (vm-slot vm ,dst)
		       (if (and (typep x 'double-float) (typep y 'double-float))
			   (,op (sb-ext:truly-the double-float x) (sb-ext:truly-the double-float y))
			   (,op x y)))
		 ,next))))))

;;; Memory: a vector's elements, a pair's car and cdr

(defun program-slot (name)
  "The location of vm-program's slot NAME, for FUNCALLABLE-STANDARD-INSTANCE-ACCESS."
  (let ((class (find-class 'vm-program)))
    (sb-mop:finalize-inheritance class)
    (sb-mop:slot-definition-location
     (find name (sb-mop:class-slots class) :key #'sb-mop:slot-definition-name))))

(defun program-code-form (x) `(sb-mop:funcallable-standard-instance-access ,x ,(program-slot 'code)))
(defun program-free-form (x)
  `(sb-ext:truly-the simple-vector (sb-mop:funcallable-standard-instance-access ,x ,(program-slot 'free))))

(defun struct-field-clause (x i value)
  "COND clauses reading (or, with VALUE, setting) field I - 1 of X when
it's a plain struct (not a vtable, whose words are its own), I constant."
  (and (>= i 1)
       (let ((place `(svref (gstruct-slots ,x) ,(1- i)))
	     (field `(grecord-ref ,x ,(1- i))))
	 `(((and (grecord-p ,x) (< ,(1- i) (grecord-field-count ,x)))
	    ,(if value `(setf ,field ,value) field))
	   ((and (gstruct-p ,x) (not (vtable-p ,x)) (< ,(1- i) (length (gstruct-slots ,x))))
	    ,(if value `(setf ,place ,value) place))))))

(defun word-ref-form (x i)
  "Word I (a form) of X, as HEAP-REF: of a pair, a vector, a closure (its
code and free variables) or a variable."
  (if (eql i 0)
      `(if (consp ,x) (car (sb-ext:truly-the cons ,x)) (heap-ref ,x 0))
      `(cond ,@(and (eql i 1) `(((consp ,x) (cdr (sb-ext:truly-the cons ,x)))
				((gvariable-p ,x) (gvariable-value ,x))))
	     ((%vm-vector-word-p ,x ,i)
	      (svref (sb-ext:truly-the simple-vector ,x) (1- (sb-ext:truly-the fixnum ,i))))
	     ,@(cond ((eql i 1) `(((typep ,x 'vm-program) ,(program-code-form x))))
		     ((integerp i)
		      `(((and (typep ,x 'vm-program) (< ,(- i 2) (length ,(program-free-form x))))
			 (svref ,(program-free-form x) ,(- i 2))))))
	     ,@(and (integerp i) (struct-field-clause x i nil))
	     (t (heap-ref ,x ,i)))))

(defun word-set-form (x i value)
  "Set word I (a form) of X to VALUE, as SCM-STORE."
  (if (eql i 0)
      `(if (consp ,x) (setf (car (sb-ext:truly-the cons ,x)) ,value) (scm-store vm ,x 0 ,value))
      `(cond ,@(and (eql i 1) `(((consp ,x) (setf (cdr (sb-ext:truly-the cons ,x)) ,value))
				((gvariable-p ,x) (setf (gvariable-value ,x) ,value))))
	     ((%vm-vector-word-p ,x ,i)
	      (setf (svref (sb-ext:truly-the simple-vector ,x) (1- (sb-ext:truly-the fixnum ,i))) ,value))
	     ,@(and (integerp i) (>= i 2)
		    `(((and (typep ,x 'vm-program) (< ,(- i 2) (length ,(program-free-form x))))
		       (setf (svref ,(program-free-form x) ,(- i 2)) ,value))))
	     ,@(and (integerp i) (struct-field-clause x i value))
	     (t (scm-store vm ,x ,i ,value)))))

(deftranslator "scm-ref" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst obj i) operands
    `(let ((x (vm-slot vm ,obj)) (i (vm-slot vm ,i)))
       (setf (vm-slot vm ,dst) ,(word-ref-form 'x 'i))
       ,next)))

(deftranslator "scm-ref/immediate" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst obj i) operands
    `(let ((x (vm-slot vm ,obj)))
       (setf (vm-slot vm ,dst) ,(word-ref-form 'x i))
       ,next)))

(deftranslator "scm-set!" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (obj i val) operands
    `(let ((x (vm-slot vm ,obj)) (i (vm-slot vm ,i)) (v (vm-slot vm ,val)))
       ,(word-set-form 'x 'i 'v)
       ,next)))

(deftranslator "scm-set!/immediate" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (obj i val) operands
    `(let ((x (vm-slot vm ,obj)) (v (vm-slot vm ,val)))
       ,(word-set-form 'x i 'v)
       ,next)))

;; a vector's first word: its length, shifted, and its tag
(deftranslator "word-ref/immediate" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst obj i) operands
    (and (eql i 0)
	 `(let ((x (vm-slot vm ,obj)))
	    (setf (vm-slot vm ,dst)
		  (if (simple-vector-p x) (logior (ash (length x) 8) 13) (heap-header x)))
	    ,next))))

;;; Raw memory: a bytevector's bytes, by SBCL's SAP-REF VOPs (one load or
;;; store, little-endian as the machine is), within the vector

(defun raw-access-form (ptr idx size access general)
  "A form doing ACCESS, a function of a SAP form and an offset form giving
a form, at byte IDX (a slot's) after pointer PTR's (a slot's) when it is
into a simple octet vector and in it; else GENERAL."
  `(let* ((p (vm-slot vm ,ptr)) (i (vm-slot vm ,idx))
	  (base (and (vm-pointer-p p) (vm-pointer-base p))))
     (if (and (typep base '(simple-array (unsigned-byte 8) (*))) (typep i 'fixnum)
	      (typep (vm-pointer-offset p) 'fixnum))
	 (let ((at (+ (sb-ext:truly-the fixnum (vm-pointer-offset p)) (sb-ext:truly-the fixnum i))))
	   (declare (fixnum at))
	   (if (<= 0 at (- (length base) ,size))
	       (sb-sys:with-pinned-objects (base)
		 ,(funcall access '(sb-sys:vector-sap base) 'at))
	       ,general))
	 ,general)))

(loop for (name size ref) in '(("u8-ref" 1 sb-sys:sap-ref-8) ("u16-ref" 2 sb-sys:sap-ref-16)
			       ("u32-ref" 4 sb-sys:sap-ref-32) ("u64-ref" 8 sb-sys:sap-ref-64)
			       ("s8-ref" 1 sb-sys:signed-sap-ref-8) ("s16-ref" 2 sb-sys:signed-sap-ref-16)
			       ("s32-ref" 4 sb-sys:signed-sap-ref-32) ("s64-ref" 8 sb-sys:signed-sap-ref-64)
			       ("f32-ref" 4 sb-sys:sap-ref-single) ("f64-ref" 8 sb-sys:sap-ref-double))
      do (let ((size size) (ref ref) (name name))
	   (setf (gethash name *vop-translators*)
		 (lambda (operands ip next)
		   (destructuring-bind (dst ptr idx) operands
		     `(progn
			(setf (vm-slot vm ,dst)
			      ,(raw-access-form
				ptr idx size
				(lambda (sap at)
				  (let ((value `(,ref ,sap ,at)))
				    (cond ((eq ref 'sb-sys:sap-ref-single) `(coerce ,value 'double-float))
					  ((char= (char name 0) #\s) `(u64 ,value))
					  (t value))))
				;; the handler's
				`(progn ,(instruction-form (gethash name *vm-ops-by-name*) ip operands next)
					(vm-slot vm ,dst))))
			,next))))))

(loop for (name size ref) in '(("u8-set!" 1 sb-sys:sap-ref-8) ("u16-set!" 2 sb-sys:sap-ref-16)
			       ("u32-set!" 4 sb-sys:sap-ref-32) ("u64-set!" 8 sb-sys:sap-ref-64)
			       ("s8-set!" 1 sb-sys:sap-ref-8) ("s16-set!" 2 sb-sys:sap-ref-16)
			       ("s32-set!" 4 sb-sys:sap-ref-32) ("s64-set!" 8 sb-sys:sap-ref-64)
			       ("f32-set!" 4 sb-sys:sap-ref-single) ("f64-set!" 8 sb-sys:sap-ref-double))
      do (let ((size size) (ref ref) (name name))
	   (setf (gethash name *vop-translators*)
		 (lambda (operands ip next)
		   (destructuring-bind (ptr idx val) operands
		     (let ((general `(progn ,(instruction-form (gethash name *vm-ops-by-name*) ip operands next) nil))
			   (float (member ref '(sb-sys:sap-ref-single sb-sys:sap-ref-double))))
		       `(let ((v (vm-slot vm ,val)))
			  (if ,(if float '(typep v 'double-float) '(typep v 'fixnum))
			      ,(raw-access-form
				ptr idx size
				(lambda (sap at)
				  `(setf (,ref ,sap ,at)
					 ,(cond ((eq ref 'sb-sys:sap-ref-single)
						 '(coerce (sb-ext:truly-the double-float v) 'single-float))
						(float '(sb-ext:truly-the double-float v))
						;; the low bits of the u64 (or s64) the fixnum is
						(t `(ldb (byte ,(* 8 size) 0) (sb-ext:truly-the fixnum v))))))
				general)
			      ,general)
			  ,next)))))))

;;; Constants, decoded when translating

(macrolet ((constant (name lambda-list form)
	     `(deftranslator ,name (operands ip next)
		(declare (ignorable ip))
		(destructuring-bind ,lambda-list operands
		  (let ((value ,form))
		    (and value `(progn (setf (vm-slot vm ,dst) ,(first value)) ,next)))))))
  (constant "load-u64" (dst high low) (list (logior (ash high 32) low)))
  (constant "load-s64" (dst high low) (list (logior (ash high 32) low)))
  (constant "load-f64" (dst high low) (list (sb-kernel:make-double-float (sign-extend high 32) low)))
  (constant "load-label" (dst offset) (list (return-address (+ ip offset))))
  ;; an object of the image, if it has been decoded (running the image's
  ;; code may yet patch it before)
  (constant "make-non-immediate" (dst offset)
	    (and *region-image*
		 (multiple-value-bind (object found)
		     (gethash (* 4 (+ ip offset)) (vm-image-objects *region-image*))
		   (and found (list `',object))))))

;;; Jump tables and the frame

(defcontrol "jtable" (operands ip next goto)
  (declare (ignore next))
  (destructuring-bind (idx count offsets) operands
    `(let ((i (vm-slot vm ,idx)))
       (case (if (and (typep i 'fixnum) (< -1 i ,count)) i ,(1- count))
	 ,@(loop for offset in offsets for j from 0
		 collect `(,j ,(funcall goto (+ ip offset))))))))

(defun frame-translator (name function)
  "Translate NAME by FUNCTION, of its operands, giving a form."
  (setf (gethash name *vop-translators*)
	(lambda (operands ip next)
	  (declare (ignore ip))
	  `(progn ,(apply function operands) ,next))))

(defmacro defframe (name lambda-list &body body)
  `(frame-translator ,name (lambda ,lambda-list ,@body)))

(defframe "drop" (n) (frame-size-form `(- %sp (vm-fp vm) ,n)))
(defframe "push" (src)
  `(let ((v (vm-slot vm ,src)))
     ,(frame-size-form '(+ (- %sp (vm-fp vm)) 1))
     (setf (vm-slot vm 0) v)))
(defframe "pop" (dst)
  `(let ((v (vm-slot vm 0)))
     ,(frame-size-form '(- %sp (vm-fp vm) 1))
     (setf (vm-slot vm ,dst) v)))
(defframe "receive" (dst proc nlocals)
  `(progn
     (when (< (- %sp (+ (vm-fp vm) ,proc)) 1)
       (values-error "vm-error" "Zero values returned to single-valued continuation"))
     (setf (vm-local vm ,dst) (vm-local vm ,proc))
     ,(frame-size-form nlocals)))
(defframe "bind-optionals" (n)
  `(when (< (- %sp (vm-fp vm)) ,n) ,(frame-size-form n '+unbound+)))

;; instructions that read the frame, or change only the heap, the image
;; or the comparison result, calling nothing that runs the VM: their
;; handlers, reading slots through %STACK and %SP
(setq +cached-ops+
      (union +cached-ops+
	     '("receive-values" "assert-nargs-ee" "assert-nargs-ge" "assert-nargs-le" "arguments<=?"
	       "positional-arguments<=?" "allocate-words" "allocate-words/immediate"
	       "allocate-pointerless-words" "allocate-pointerless-words/immediate"
	       "word-ref" "word-set!" "word-set!/immediate" "scm-ref/tag"
	       "atomic-scm-ref/immediate" "atomic-scm-set!/immediate" "atomic-scm-swap!/immediate"
	       "atomic-scm-compare-and-swap!/immediate" "current-thread" "builtin-ref"
	       "static-ref" "static-set!" "static-patch!" "long-fmov"
	       "pointer-ref/immediate" "tail-pointer-ref/immediate")
	     :test #'string=))

(conversion-translator "call-f64<-scm" 'double-float 'x
		       (lambda (idx) `(funcall (the function (intrinsic ,idx)) x)) '("scm->f64"))

;;; Allocation: an object's words, then its first word (its type), give
;;; the Lisp object at once, without the raw words between

(defun fresh-object-form (header)
  "A form making the object whose first word is HEADER, as REALIZE, or NIL."
  (case (logand header #x7f)
    (69 `(make-vm-program nil ,(ash header -16)))	; a closure
    (13 `(make-array ,(ash header -8) :initial-element qs:false)) ; a vector
    (7 '(make-gvariable))				; a variable (a box)
    (55 '(make-atomic-box qs:false))))

(setf (gethash "allocate-words/immediate" *vop-peepholes*)
      (lambda (instructions goto)
	(destructuring-bind ((ip op (dst count) next) &optional second third &rest more) instructions
	  (declare (ignore ip op more))
	  (flet ((named (i name) (and i (string= (vm-op-name (second i)) name))))
	    (cond
	      ;; a pair: its car stored first
	      ((and (= count 2) (named second "scm-set!/immediate") (eql (first second) next)
		    (destructuring-bind (obj i val) (third second) (and (= obj dst) (= i 0) (/= val dst))))
	       `(progn (setf (vm-slot vm ,dst) (cons (vm-slot vm ,(third (third second))) qs:false))
		       ,(funcall goto (fourth second))))
	      ;; its header, a constant
	      ((and (named second "load-u64") (named third "word-set!/immediate")
		    (eql (first second) next) (eql (first third) (fourth second)))
	       (destructuring-bind (h high low) (third second)
		 (destructuring-bind (obj i val) (third third)
		   (let* ((header (logior (ash high 32) low))
			  (object (and (= obj dst) (= i 0) (= val h) (/= h dst) (fresh-object-form header))))
		     (and object
			  `(progn (setf (vm-slot vm ,h) ,header (vm-slot vm ,dst) ,object)
				  ,(funcall goto (fourth third)))))))))))))

;; a closure's code
(deftranslator "word-set!/immediate" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (obj i val) operands
    (and (= i 1)
	 `(let ((x (vm-slot vm ,obj)) (v (vm-slot vm ,val)))
	    (if (typep x 'vm-program)
		(setf ,(program-code-form 'x) v)
		(word-store vm x 1 v))
	    ,next))))

;;; Calls: the frame pushed through %STACK, and a compiled callee's code
;;; gone to (in the region if it's there); a Lisp procedure applied

(defun enter-form ()
  "Go to the callee in the frame just made: its code, or where it returns."
  `(let ((callee (svref %stack (+ (vm-fp vm) 1))))
     (if (typep callee 'vm-program)
	 ,(program-code-form 'callee)
	 (prog1 (call-lisp-procedure vm callee) ,+reload+))))

(deftranslator "call" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (proc nlocals) operands
    `(let ((new-fp (+ (vm-fp vm) ,proc)))
       (declare (fixnum new-fp))
       (when (>= (+ new-fp ,nlocals 1) (length %stack))
	 (grow-stack vm (+ new-fp ,nlocals 1))
	 (setq %stack (vm-stack vm)))
       (setf (svref %stack new-fp) nil
	     (svref %stack (- new-fp 1)) ,(return-address next)
	     (svref %stack (- new-fp 2)) ,proc)
       (setf (vm-fp vm) new-fp (vm-sp vm) (+ new-fp ,nlocals))
       (setq %sp (+ new-fp ,nlocals))
       ,(enter-form))))

(deftranslator "tail-call" (operands ip next)
  (declare (ignore operands ip next))
  (enter-form))

;;; The frame and the arguments

(macrolet ((nargs (name test)
	     `(deftranslator ,name (operands ip next)
		(declare (ignore ip))
		`(progn (unless (,',test (- %sp (vm-fp vm)) ,(first operands)) (wrong-num-args vm))
			,next))))
  (nargs "assert-nargs-ee" =) (nargs "assert-nargs-ge" >=) (nargs "assert-nargs-le" <=))

(defcomparison "arguments<=?" (operands dest)
  `(let ((n (- %sp (vm-fp vm))))
     (cond ((< n ,(first operands)) ,(funcall dest :less))
	   ((= n ,(first operands)) ,(funcall dest :equal))
	   (t ,(funcall dest :none)))))

(defcomparison "positional-arguments<=?" (operands dest)
  (destructuring-bind (nreq expected) operands
    `(let ((n (positional-count vm ,nreq)))
       (cond ((< n ,expected) ,(funcall dest :less))
	     ((= n ,expected) ,(funcall dest :equal))
	     (t ,(funcall dest :none))))))

(defframe "receive-values" (proc allow-extra nvalues)
  `(let ((n (- %sp (+ (vm-fp vm) ,proc))))
     (when ,(if (= allow-extra 1) `(< n ,nvalues) `(/= n ,nvalues))
       (values-error "vm-error" "Wrong number of values returned to continuation"))))

(defframe "bind-rest" (dst)
  `(let* ((fp (vm-fp vm)) (rest '()))
     (loop for i from (- %sp fp 1) downto ,dst do (push (svref %stack (+ fp 1 i)) rest))
     ,(frame-size-form (+ dst 1) '+unbound+)
     (setf (svref %stack (+ (vm-fp vm) 1 ,dst)) rest)))

(defframe "shuffle-down" (from to)
  `(let* ((fp (vm-fp vm)) (n (- %sp fp)))
     (loop for i from ,from below n for j from ,to
	   do (setf (svref %stack (+ fp 1 j)) (svref %stack (+ fp 1 i))))
     ,(frame-size-form `(- n ,(- from to)))))

;;; Moves, immediates and instrumentation

(defframe "mov" (dst src) `(setf (vm-slot vm ,dst) (vm-slot vm ,src)))
(defframe "long-mov" (dst src) `(setf (vm-slot vm ,dst) (vm-slot vm ,src)))
(defframe "long-fmov" (dst src)
  `(let ((fp (vm-fp vm))) (setf (svref %stack (+ fp 1 ,dst)) (svref %stack (+ fp 1 ,src)))))
(dolist (name '("handle-interrupts" "instrument-entry" "instrument-loop"))
  (frame-translator name (lambda (&rest operands) (declare (ignore operands)) nil)))

(loop for (name bits) in '(("make-immediate" (ldb (byte 64 0) b)) ("make-short-immediate" b)
			   ("make-long-immediate" b) ("make-long-long-immediate" (logior (ash b 32) low)))
      do (let ((bits bits))
	   (setf (gethash name *vop-translators*)
		 (lambda (operands ip next)
		   (declare (ignore ip))
		   (destructuring-bind (dst b &optional low) operands
		     (let* ((bits (funcall (compile nil `(lambda (b low) (declare (ignorable low)) ,bits)) b low))
			    (constant (assoc bits +immediate-constants+))
			    (literal (handler-case (list (scm-from-bits bits)) (error () nil))))
		       (cond (constant `(progn (setf (vm-slot vm ,dst) ,(cdr constant)) ,next))
			     ((and literal (literal-immediate-p (first literal)))
			      `(progn (setf (vm-slot vm ,dst) ',(first literal)) ,next)))))))))

(defun known-intrinsic (idx)
  "Intrinsic IDX's function, or NIL if there's none (in code decoded from
the middle of an instruction, say)."
  (ignore-errors (intrinsic idx)))

;;; Intrinsics in general: the function, found when translating, called;
;;; it might run the VM, so the stack is loaded again after

(macrolet ((call-shape (name lambda-list result &rest args)
	     `(deftranslator ,name (operands ip next)
		(declare (ignore ip))
		(destructuring-bind ,lambda-list operands
		  (declare (ignorable ,@(remove 'idx lambda-list)))
		  (let* ((f (known-intrinsic idx))
			 (call (out-call `(funcall (the function ',f) ,,@args))))
		    (and f `(progn ,,(if result '`(setf (vm-slot vm ,dst) ,call) 'call) ,next)))))))
  (call-shape "call-scm<-scm" (dst a idx) t `(vm-slot vm ,a))
  (call-shape "call-scm<-thread" (dst idx) t)
  (call-shape "call-scm<-thread-scm" (dst a idx) t `(vm-slot vm ,a))
  (call-shape "call-scm-scm" (a b idx) nil `(vm-slot vm ,a) `(vm-slot vm ,b))
  (call-shape "call-scm-scm-scm" (a b c idx) nil `(vm-slot vm ,a) `(vm-slot vm ,b) `(vm-slot vm ,c))
  (call-shape "call-scm-uimm-scm" (a b c idx) nil `(vm-slot vm ,a) b `(vm-slot vm ,c)))

;; flonum functions: SBCL's, of doubles, when they give doubles
(defparameter +f64-functions+
  '(("fabs" (abs x)) ("fsqrt" (if (>= x 0d0) (sqrt x) (general))) ("fsin" (sin x)) ("fcos" (cos x))
    ("ftan" (tan x)) ("fatan" (atan x)) ("fatan2" (atan x y))))

(dolist (shape '("call-f64<-f64" "call-f64<-f64-f64"))
  (let ((two (string= shape "call-f64<-f64-f64")))
    (setf (gethash shape *vop-translators*)
	  (lambda (operands ip next)
	    (declare (ignore ip))
	    (destructuring-bind (dst a &rest more) operands
	      (let* ((b (and two (first more))) (idx (car (last more)))
		     (f (known-intrinsic idx))
		     (fast (second (assoc (intrinsic-name idx) +f64-functions+ :test #'equal)))
		     (general `(funcall (the function ',f) x ,@(and two '(y)))))
		(and f
		`(let ((x (vm-slot vm ,a)) ,@(and two `((y (vm-slot vm ,b)))))
		   (setf (vm-slot vm ,dst)
			 ,(if fast
			      `(flet ((general () ,general))
				 (declare (ignorable #'general))
				 (if (and (typep x 'double-float) ,@(and two '((typep y 'double-float))))
				     (let ((x (sb-ext:truly-the double-float x))
					   ,@(and two '((y (sb-ext:truly-the double-float y)))))
				       ,fast)
				     (general)))
			      general))
		   ,next))))))))

;; division: SBCL's, the traps off (VM-APPLY's WITH-IEEE-FLOATS) so that
;; it gives an infinity or a NaN, as Guile's
(deftranslator "fdiv" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst a b) operands
    `(let ((x (vm-slot vm ,a)) (y (vm-slot vm ,b)))
       (setf (vm-slot vm ,dst)
	     (if (and (typep x 'double-float) (typep y 'double-float))
		 (/ (sb-ext:truly-the double-float x) (sb-ext:truly-the double-float y))
		 (sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow) (/ x y))))
       ,next)))

;;; Structs: allocated, then their vtable stored, make the struct at once

(setf (gethash "allocate-words/immediate" *vop-peepholes*)
      (let ((others (gethash "allocate-words/immediate" *vop-peepholes*)))
	(lambda (instructions goto)
	  (or (destructuring-bind ((ip op (dst count) next) &optional second &rest more) instructions
		(declare (ignore ip op more))
		(and second (string= (vm-op-name (second second)) "scm-set!/tag") (eql (first second) next)
		     (destructuring-bind (obj tag val) (third second)
		       (and (= obj dst) (= tag 1) (/= val dst)
			    `(let* ((vtable (vm-slot vm ,val))
				    ;; making a vtable might run Scheme code
				    (struct ,(out-call `(make-struct-of-vtable
							 vtable (make-array ,(1- count) :initial-element qs:false)))))
			       (setf (vm-slot vm ,dst) struct)
			       ,(funcall goto (fourth second)))))))
	      (funcall others instructions goto)))))

;; not fused: the raw words made a struct
(deftranslator "scm-set!/tag" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (obj tag val) operands
    (and (= tag 1)
	 `(let ((x (vm-slot vm ,obj)))
	    (if (raw-object-p x)
		,(out-call `(struct-from-raw vm x (vm-slot vm ,val)))
		(vm-error "scm-set!/tag ~D of ~S isn't supported yet" ,tag x))
	    ,next))))

(deftranslator "scm-ref/tag" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst obj tag) operands
    (and (= tag 1)
	 `(let ((x (vm-slot vm ,obj)))
	    (setf (vm-slot vm ,dst)
		  (cond ((gstruct-p x) (gstruct-vtable x))
			((grecord-p x) (grecord-vtable x))
			((struct-p x) (struct-vtable-of x))
			(t (vm-error "scm-ref/tag ~D of ~S isn't supported yet" ,tag x))))
	    ,next))))

;;; The image's cells: one vector access (the address decoded when
;;; translating)

(defun cell-index (ip offset)
  "The index in the image's cells of the cell OFFSET words from IP, or NIL."
  (multiple-value-bind (index rest) (floor (* 4 (+ ip offset)) 8)
    (and (zerop rest) index)))

(deftranslator "static-ref" (operands ip next)
  (destructuring-bind (dst offset) operands
    (let ((index (cell-index ip offset)))
      (and index
	   `(let ((cell (svref (vm-image-cells image) ,index)))
	      (setf (vm-slot vm ,dst)
		    (cond ((integerp cell) (scm-from-bits cell image))
			  ((stored-integer-p cell) (stored-integer-value cell))
			  (t cell)))
	      ,next)))))

(deftranslator "static-set!" (operands ip next)
  (destructuring-bind (src offset) operands
    (let ((index (cell-index ip offset)))
      (and index
	   `(let ((v (vm-slot vm ,src)))
	      (setf (svref (vm-image-cells image) ,index) (if (integerp v) (store-integer v) v))
	      ,next)))))

(deftranslator "static-patch!" (operands ip next)
  (destructuring-bind (dst-offset src-offset) operands
    (let ((index (cell-index ip dst-offset)))
      (and index
	   `(progn (setf (svref (vm-image-cells image) ,index) ,(* 4 (+ ip src-offset))) ,next)))))

;; the root's procedure, its variable looked up once (ROOT-PROCEDURE's
;; compiler macro)
(deftranslator "builtin-ref" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst idx) operands
    (let ((name (and (< idx 5) (svref #("apply" "values" "abort-to-prompt" "call-with-values"
					 "call-with-current-continuation")
				      idx))))
      (and name `(progn (setf (vm-slot vm ,dst) (root-procedure ,name)) ,next)))))

(defframe "current-thread" (dst) `(setf (vm-slot vm ,dst) sb-thread:*current-thread*))

;;; Atomic boxes: SBCL's barriers and compare-and-swap (its VOPs)

(deftranslator "atomic-scm-ref/immediate" (operands ip next)
  (destructuring-bind (dst obj i) operands
    (and (= i 1)
	 `(let ((box (vm-slot vm ,obj)))
	    (if (atomic-box-p box)
		(progn (sb-thread:barrier (:read))
		       (setf (vm-slot vm ,dst) (atomic-box-value box))
		       ,next)
		,(instruction-form (gethash "atomic-scm-ref/immediate" *vm-ops-by-name*) ip operands next))))))

(deftranslator "atomic-scm-set!/immediate" (operands ip next)
  (destructuring-bind (obj i val) operands
    (and (= i 1)
	 `(let ((box (vm-slot vm ,obj)))
	    (if (atomic-box-p box)
		(progn (setf (atomic-box-value box) (vm-slot vm ,val))
		       (sb-thread:barrier (:write))
		       ,next)
		,(instruction-form (gethash "atomic-scm-set!/immediate" *vm-ops-by-name*) ip operands next))))))

(deftranslator "atomic-scm-swap!/immediate" (operands ip next)
  (destructuring-bind (dst obj i val) operands
    (and (= i 1)
	 `(let ((box (vm-slot vm ,obj)) (new (vm-slot vm ,val)))
	    (if (atomic-box-p box)
		(progn (setf (vm-slot vm ,dst)
			     (loop (let ((old (atomic-box-value box)))
				     (when (eq (sb-ext:compare-and-swap (atomic-box-value box) old new) old)
				       (return old)))))
		       ,next)
		,(instruction-form (gethash "atomic-scm-swap!/immediate" *vm-ops-by-name*) ip operands next))))))

(deftranslator "atomic-scm-compare-and-swap!/immediate" (operands ip next)
  (destructuring-bind (dst obj i expected desired) operands
    (and (= i 1)
	 `(let ((box (vm-slot vm ,obj)) (expected (vm-slot vm ,expected)) (desired (vm-slot vm ,desired)))
	    (if (atomic-box-p box)
		(progn (setf (vm-slot vm ,dst)
			     (loop (let ((old (atomic-box-value box)))
				     (unless (eq old expected) (return old))
				     (when (eq (sb-ext:compare-and-swap (atomic-box-value box) old desired) old)
				       (return old)))))
		       ,next)
		,(instruction-form (gethash "atomic-scm-compare-and-swap!/immediate" *vm-ops-by-name*)
				   ip operands next))))))

;;; Allocation not fused, and words by index: as the handlers, but a
;;; vector's header and its words directly

(deftranslator "allocate-words/immediate" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst count) operands
    `(progn (setf (vm-slot vm ,dst) (make-raw-object (make-array ,count :initial-element 0))) ,next)))

(deftranslator "allocate-pointerless-words/immediate" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst count) operands
    `(progn (setf (vm-slot vm ,dst) (make-raw-object (make-array ,count :initial-element 0))) ,next)))

(deftranslator "word-ref" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (dst obj i) operands
    `(let ((x (vm-slot vm ,obj)) (i (vm-slot vm ,i)))
       (setf (vm-slot vm ,dst)
	     (cond ((eql i 0) (if (simple-vector-p x) (logior (ash (length x) 8) 13) (heap-header x)))
		   ((%vm-vector-word-p x i)
		    (svref (sb-ext:truly-the simple-vector x) (1- (sb-ext:truly-the fixnum i))))
		   (t (heap-ref x i))))
       ,next)))

(deftranslator "pointer-ref/immediate" (operands ip next)
  (destructuring-bind (dst obj i) operands
    (and (= i 2)
	 `(let ((x (vm-slot vm ,obj)))
	    (if (typep x 'qs-r6rs::octets)
		(progn (setf (vm-slot vm ,dst) (make-vm-pointer x 0)) ,next)
		,(instruction-form (gethash "pointer-ref/immediate" *vm-ops-by-name*) ip operands next))))))

;;; The rest of the intrinsics: called directly, the stack loaded again

(deftranslator "call-scm-sz-u32" (operands ip next)
  (declare (ignore ip))
  (destructuring-bind (a b c idx) operands
    (let ((f (known-intrinsic idx)))
      (and f `(progn ,(out-call `(funcall (the function ',f) (vm-slot vm ,a) (vm-slot vm ,b) (vm-slot vm ,c)))
		     ,next)))))

;; two of the image's objects: decoded when translating, if they have been
(deftranslator "call-scm<-scmn-scmn" (operands ip next)
  (destructuring-bind (dst a b idx) operands
    (let ((f (known-intrinsic idx)))
      (flet ((object (offset)
	       (let ((address (* 4 (+ ip offset))))
		 (multiple-value-bind (object found)
		     (and *region-image* (gethash address (vm-image-objects *region-image*)))
		   (if found `',object `(image-object image ,address))))))
	(and f `(progn (setf (vm-slot vm ,dst)
			     ,(out-call `(funcall (the function ',f) ,(object a) ,(object b))))
		       ,next))))))

;; those that may begin or end a dynamic extent: where EXTENT-STEP says
(loop for (name . args) in '(("call-thread") ("call-thread-scm" a) ("call-thread-scm-scm" a b))
      do (let ((args args))
	   (setf (gethash name *vop-translators*)
		 (lambda (operands ip next)
		   (declare (ignore ip))
		   (let* ((idx (car (last operands))) (f (known-intrinsic idx)))
		     (and f (out-call
			     `(extent-step vm image ,next
					   (funcall (the function ',f)
						    ,@(loop for nil in args for slot in operands
							    collect `(vm-slot vm ,slot)))))))))))

;; the last argument, a list, spread on the frame
(defframe "expand-apply-argument" ()
  `(let* ((n (- %sp (vm-fp vm))) (list (svref %stack (+ (vm-fp vm) n))))
     ,(frame-size-form '(+ (1- n) (length list)))
     (loop for x in list for i from (1- n) do (setf (svref %stack (+ (vm-fp vm) 1 i)) x))))
