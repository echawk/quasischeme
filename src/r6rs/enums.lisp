; -*- Mode: Lisp; Syntax: Common-Lisp; Package: QUASISCHEME-R6RS -*-

;;;; (rnrs enums (6)), library report chapter 14, and the Unicode
;;;; procedures of (rnrs unicode (6)) missing from the R7RS layer
;;;; (chapter 1).
;;;;
;;;; An enum set is a universe -- a vector of distinct symbols, shared by
;;;; every set made from it -- and a bitmask of members.

(in-package "QUASISCHEME-R6RS")

(defstruct (universe (:constructor make-universe (symbols)))
  symbols)			; simple-vector

(defstruct (enum-set (:constructor make-enum-set (universe mask)))
  universe mask)

(defmethod print-object ((s enum-set) stream)
  (print-unreadable-object (s stream)
    (format stream "Enum-set~{ ~A~}" (mapcar #'qs:scheme-symbol-name (enum-members s)))))

(defun enum-members (set)
  (let ((symbols (universe-symbols (enum-set-universe set))))
    (loop for i from 0 below (length symbols)
	  when (logbitp i (enum-set-mask set)) collect (svref symbols i))))

(defun check-enum (who x)
  (unless (enum-set-p x) (r6rs-assertion-violation who "not an enum set" x)))

(defun enum-index (universe symbol)
  (position symbol (universe-symbols universe)))

;; Universes are shared by symbol list, so that two evaluations of
;; (file-options ...) or of one define-enumeration make compatible sets.
(defvar *universes* (qs::make-shared-hash-table :test 'equal :weakness :value))

(defprim "make-enumeration" (symbols)
  (let* ((distinct (remove-duplicates symbols :from-end t))
	 (universe (or (gethash distinct *universes*)
		       (setf (gethash distinct *universes*)
			     (make-universe (coerce distinct 'simple-vector))))))
    (make-enum-set universe (1- (ash 1 (length distinct))))))

(defprim "enum-set-universe" (set)
  (check-enum "enum-set-universe" set)
  (let ((u (enum-set-universe set)))
    (make-enum-set u (1- (ash 1 (length (universe-symbols u)))))))

(defprim "enum-set-indexer" (set)
  (check-enum "enum-set-indexer" set)
  (let ((u (enum-set-universe set)))
    (lambda (symbol) (or (enum-index u symbol) qs:false))))

(defprim "enum-set-constructor" (set)
  (check-enum "enum-set-constructor" set)
  (let ((u (enum-set-universe set)))
    (lambda (symbols)
      (make-enum-set u (loop with mask = 0
			     for s in symbols
			     for i = (or (enum-index u s)
					 (r6rs-assertion-violation "enum-set-constructor" "not in the universe" s))
			     do (setf mask (logior mask (ash 1 i)))
			     finally (return mask))))))

(defprim "enum-set->list" (set) (check-enum "enum-set->list" set) (enum-members set))

(defprim "enum-set-member?" (symbol set)
  (check-enum "enum-set-member?" set)
  (let ((i (enum-index (enum-set-universe set) symbol)))
    (bool (and i (logbitp i (enum-set-mask set))))))

(defun enum-subset-p (a b)
  (let ((ua (universe-symbols (enum-set-universe a)))
	(ub (enum-set-universe b)))
    (and (every (lambda (s) (enum-index ub s)) ua)
	 (every (lambda (s) (let ((i (enum-index ub s))) (and i (logbitp i (enum-set-mask b)))))
		(enum-members a)))))

(defprim "enum-set-subset?" (a b)
  (check-enum "enum-set-subset?" a) (check-enum "enum-set-subset?" b)
  (bool (enum-subset-p a b)))

(defprim "enum-set=?" (a b)
  (check-enum "enum-set=?" a) (check-enum "enum-set=?" b)
  (bool (and (enum-subset-p a b) (enum-subset-p b a))))

(defmacro def-enum-op (name op)
  `(defprim ,name (a b)
     (check-enum ,name a) (check-enum ,name b)
     (unless (eq (enum-set-universe a) (enum-set-universe b))
       (r6rs-assertion-violation ,name "enum sets have different universes" a b))
     (make-enum-set (enum-set-universe a) (,op (enum-set-mask a) (enum-set-mask b)))))

(def-enum-op "enum-set-union" logior)
(def-enum-op "enum-set-intersection" logand)
(def-enum-op "enum-set-difference" logandc2)

(defprim "enum-set-complement" (set)
  (check-enum "enum-set-complement" set)
  (let ((u (enum-set-universe set)))
    (make-enum-set u (logandc2 (1- (ash 1 (length (universe-symbols u)))) (enum-set-mask set)))))

(defprim "enum-set-projection" (a b)
  (check-enum "enum-set-projection" a) (check-enum "enum-set-projection" b)
  (let ((ub (enum-set-universe b)))
    (make-enum-set ub (loop with mask = 0
			    for s in (enum-members a)
			    for i = (enum-index ub s)
			    when i do (setf mask (logior mask (ash 1 i)))
			    finally (return mask)))))

;;; ------------------------------------------------------------------
;;; Unicode (1.1, 1.2)

;;; With cl-unicode; CL chars are taken to be code points.

(defun code-points->string (code-points)
  (map 'simple-string #'code-char code-points))

(defun unicode-category-name (c)
  "C's general category as a string: \"Lu\", \"Ll\", ..."
  (values (cl-unicode:general-category c)))

(setq qs:*char-category-function* #'unicode-category-name)

(defun cased-p (c)
  (member (unicode-category-name c) '("Lu" "Ll" "Lt") :test #'string=))

(defun case-ignorable-p (c)
  "Unicode's Case_Ignorable: marks, format characters, modifiers, and
the word-internal punctuation (MidLetter, MidNumLet, Single_Quote)."
  (or (member (unicode-category-name c) '("Mn" "Me" "Cf" "Lm" "Sk") :test #'string=)
      (find c "'.:·’‘﹒．：")))

(defun final-sigma-p (s i)
  "Is the capital sigma at I in S word-final (Unicode 3.13 Final_Sigma):
after a cased letter and not before one, skipping case-ignorables?
cl-unicode leaves conditional mappings to its caller."
  (flet ((cased-from (start step)
	   (loop for j = start then (+ j step)
		 while (< -1 j (length s))
		 unless (case-ignorable-p (char s j))
		   return (cased-p (char s j)))))
    (and (cased-from (1- i) -1) (not (cased-from (1+ i) 1)))))

(defun lowercase-at (s i)
  (if (and (char= (char s i) (code-char #x3A3)) (final-sigma-p s i))
      (list #x3C2)
      (cl-unicode:lowercase-mapping (char s i) :want-special-p t)))

(defun full-case-map (s position)
  "Map string S through the full (SpecialCasing) lowercase (POSITION 0)
or uppercase (1) mappings."
  (or (qs::map-ascii-case s 0 (length (the string s)) (= position 1))
      (full-case-map-1 s position)))

(defun full-case-map-1 (s position)
  (code-points->string
   (loop for c across s
	 for i from 0
	 append (if (= position 0)
		    (lowercase-at s i)
		    (cl-unicode:uppercase-mapping c :want-special-p t)))))

(defun word-constituent-p (s i)
  "Does the char at I continue a word: a letter, a digit, or an
apostrophe or the like between letters (Unicode word breaks, roughly)."
  (let ((c (char s i)))
    (or (alphanumericp c)
	(and (find c "'.:’·") (> i 0) (< (1+ i) (length s))
	     (alpha-char-p (char s (1- i))) (alpha-char-p (char s (1+ i)))))))

(defun full-titlecase (s)
  (code-points->string
   (loop with in-word = nil
	 for c across s
	 for i from 0
	 append (cond ((not (word-constituent-p s i))
		       (setf in-word nil)
		       (list (char-code c)))
		      (in-word (lowercase-at s i))
		      ((alpha-char-p c)
		       (setf in-word t)
		       (cl-unicode:titlecase-mapping c :want-special-p t))
		      (t (list (char-code c)))))))

(defun full-casefold (s)
  ;; ASCII's folding is its lower case
  (or (qs::map-ascii-case s 0 (length (the string s)) nil)
      (code-points->string
       (cl-unicode:case-fold-mapping (map 'list #'char-code s) :want-code-point-p t))))

(defprim "char-titlecase" (c)
  (cl-unicode:titlecase-mapping c))

(defprim "char-title-case?" (c)
  (bool (string= (unicode-category-name c) "Lt")))

(defprim "char-general-category" (c)
  (qs:intern-scheme-symbol (unicode-category-name c)))

(defprim "string-titlecase" (s) (full-titlecase s))

(macrolet ((def-normalize (name fn)
	     `(defprim ,name (s) (code-points->string (,fn s)))))
  (def-normalize "string-normalize-nfd" cl-unicode:normalization-form-d)
  (def-normalize "string-normalize-nfkd" cl-unicode:normalization-form-k-d)
  (def-normalize "string-normalize-nfc" cl-unicode:normalization-form-c)
  (def-normalize "string-normalize-nfkc" cl-unicode:normalization-form-k-c))

;;; Full Unicode case mapping (1.2): string-upcase etc. map whole
;;; strings, so (string-upcase "ßa") => "SSA"; the R7RS layer's are
;;; character by character.

(defprim "string-upcase" (s) (full-case-map s 1))
(defprim "string-downcase" (s) (full-case-map s 0))
(defprim "string-foldcase" (s) (full-casefold s))
(defprim "char-foldcase" (c)
  (if (< (char-code c) 128)
      (char-downcase c)
      (let ((s (full-casefold (string c))))
	(if (= (length s) 1) (char s 0) c))))

;;; Characters by Unicode's simple case mappings and properties (1.1):
;;; (char-upcase #\x3C2) => #\x3A3, though CL's CHAR-UPCASE leaves a
;;; character alone unless it round-trips; and comparisons ignoring case
;;; compare case-folded characters and strings, so (string-ci=? "Straße"
;;; "STRASSE") => #t.

;;; An ASCII character first, by its code: looking a property up by its
;;; name took cl-unicode some 13,000 instructions a character.

(defmacro with-ascii-code ((code c) ascii &body other)
  `(let ((,code (char-code ,c)))
     (if (< ,code 128) ,ascii (progn ,@other))))

(defprim "char-upcase" (c)
  (with-ascii-code (code c) (if (<= 97 code 122) (code-char (- code 32)) c)
    (cl-unicode:uppercase-mapping c)))
(defprim "char-downcase" (c)
  (with-ascii-code (code c) (if (<= 65 code 90) (code-char (+ code 32)) c)
    (cl-unicode:lowercase-mapping c)))
(defprim "char-upper-case?" (c)
  (bool (with-ascii-code (code c) (<= 65 code 90) (cl-unicode:has-property c "Uppercase"))))
(defprim "char-lower-case?" (c)
  (bool (with-ascii-code (code c) (<= 97 code 122) (cl-unicode:has-property c "Lowercase"))))
(defprim "char-alphabetic?" (c)
  (bool (with-ascii-code (code c) (or (<= 65 code 90) (<= 97 code 122))
	  (cl-unicode:has-property c "Alphabetic"))))

(defun char-fold-code (c)
  (with-ascii-code (code c) (if (<= 65 code 90) (+ code 32) code)
    (char-code (funcall (prim "char-foldcase") c))))

(declaim (inline ascii-fold-code))
(defun ascii-fold-code (c)
  (let ((code (char-code c))) (if (<= 65 code 90) (+ code 32) code)))

(defun ascii-ci-compare (a b)
  "-1, 0 or 1 as ASCII strings A and B, case-folded (to lower case, as
full-casefold does), compare."
  (macrolet ((compare ()
	       '(let ((la (length a)) (lb (length b)))
		 (dotimes (i (min la lb) (cond ((< la lb) -1) ((> la lb) 1) (t 0)))
		   (let ((x (ascii-fold-code (char a i))) (y (ascii-fold-code (char b i))))
		     (cond ((< x y) (return -1)) ((> x y) (return 1))))))))
    (let ((a (qs::string-storage a)) (b (qs::string-storage b)))
      ;; CHAR of the usual kinds of string open-coded
      (cond ((and (typep a 'qs::wide-string) (typep b 'qs::wide-string)) (compare))
	    #+sbcl ((and (typep a 'simple-base-string) (typep b 'simple-base-string)) (compare))
	    (t (compare))))))

(defmacro string-ci-test (test a b)
  "TEST, a string comparison, of A and B case-folded: by their codes if
both are ASCII, else by full-casefold."
  `(if (and (qs::ascii-string-p ,a) (qs::ascii-string-p ,b))
       (,(ecase test (string= '=) (string< '<) (string> '>) (string<= '<=) (string>= '>=))
	(ascii-ci-compare ,a ,b) 0)
       (and (,test (full-casefold ,a) (full-casefold ,b)) t)))

(macrolet ((def-ci (name test fold)
	     `(defprim ,name (a b &rest more)
		(if (null more)
		    ,(if (eq fold 'full-casefold)
			 `(bool (string-ci-test ,test a b))
			 `(bool (,test (,fold a) (,fold b))))
		    (let ((all (mapcar #',fold (list* a b more))))
		      (bool (loop for (x y) on all while y always (,test x y))))))))
  (def-ci "char-ci=?" = char-fold-code)
  (def-ci "char-ci<?" < char-fold-code)
  (def-ci "char-ci>?" > char-fold-code)
  (def-ci "char-ci<=?" <= char-fold-code)
  (def-ci "char-ci>=?" >= char-fold-code)
  (def-ci "string-ci=?" string= full-casefold)
  (def-ci "string-ci<?" string< full-casefold)
  (def-ci "string-ci>?" string> full-casefold)
  (def-ci "string-ci<=?" string<= full-casefold)
  (def-ci "string-ci>=?" string>= full-casefold))
