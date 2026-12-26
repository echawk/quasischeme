; Package definitions for Quasischeme.

; If your Common Lisp doesn't have DEFPACKAGE, you'll have to translate
; this file manually into appropriate IN-PACKAGE and EXPORT forms.

(in-package "CL-USER")  ;stifle warnings from compiler/loader

; The SCHEME package is where Scheme symbols live.

(defpackage "SCHEME"
  (:use )
  (:export ))

; Define the Quasischeme package.

(defpackage "QS"
  (:nicknames "QS-LISP" "QUASISCHEME")
  (:use "COMMON-LISP")
  (:export "SET!-AUX"
	   "SET-FUNCTION-FROM-VALUE"
	   "SET-VALUE-FROM-FUNCTION"
	   "SET-FORWARDING-FUNCTION"
	   "UNSPECIFIC"
	   "UNASSIGNED" "LETREC-VALUE"
	   "TRUE"			; #t
	   "FALSE"			; #f
	   "TRUE?"			; CL boolean -> Scheme boolean
	   "TRUEP"			; Scheme boolean -> CL boolean
	   "BEGIN-TRANSLATED-FILE"	;prelude
	   "AT-TOP-LEVEL"  		;kludge for symbolics lossage
	   "MAYBE-FIX-&REST-PARAMETER"	;ditto
	   "%DEFINE-SYNTAX!"
	   ;; Additional auxiliaries for Revised^4 builtins
	   "SCHEME-PACKAGE"		;for STRING->SYMBOL
	   "INVERT-CASE"		;symbol case: see core.lisp
	   "INTERN-LISP-KEYWORD"	;#:keyword
	   "FILE-PATHNAME" "FILE-PRESENT-P"
	   "SCHEME-SYMBOL-NAME" "KEPT-SYMBOL-NAME" ;for SYMBOL->STRING
	   "INTERN-SCHEME-SYMBOL"	;for STRING->SYMBOL
	   "*FOLD-CASE*"		;reader case folding
	   "SCHEME-READING-ERROR" "CALL-WITH-READER-STATE" "SET-PORT-FOLD-CASE"
	   "SET-PORT-KEYWORDS" "KEYWORDS-P" "NEOTERIC-P" "CALL-NEOTERICALLY"
	   "KEYWORD-OBJECT-P" "KEYWORD-OBJECT-NAME" "INTERN-KEYWORD-OBJECT"
	   "READER-CTOR" "DEFINE-READER-CTOR"
	   "READER-DIRECTIVE" "CALL-ALTERNATIVE-READER" "*READER-DIRECTIVES*"
	   "MAKE-ARRAY-LITERAL" "*ARRAY-LITERAL-LOADER*"
	   "READ-QUASI-LITERAL" "READ-XML-LITERAL"
	   "READ-LABELLED-DATUM" "DATUM-LABEL-REFERENCE" "*CHEZ-READER*" "CHEZ-READER-P" "READ-PLAIN-TOKEN" "SKIP-WHITESPACE"
	   "ANNOTATING-P" "READER-POSITION" "READER-ANNOTATE" "ANNOTATION-P" "ANNOTATED-P" "*ANNOTATING-SFD*" "CALL-WITHOUT-ANNOTATING"
	   "READ-RECORD-LITERAL" "WRITE-EXTENSION"
	   "MAKE-GENSYM-FROM-NAME" "MAKE-GENSYM-WITH-UNIQUE-NAME" "GENSYM-UNIQUE-NAME" "FOLD-SYMBOL-NAME"
	   "SET-PORT-R6RS" "PORT-R6RS-P" "R6RS-IDENTIFIER-P" "*CHAR-CATEGORY-FUNCTION*"
	   "*SCHEME-WRITE-SHARED*" "*SCHEME-WRITE-SIMPLE*" "CALL-WITH-WRITE-LABELS"
	   "WRITE-LABELLED-P" "WRITE-LABEL-REFERENCE" "WRITE-LABEL-DEFINITION"
	   "SYMBOL-NEEDS-BARS-P"
	   "LIST->BYTEVECTOR"		;reader #u8(...)
	   ;; Chez's boxes and fxvectors: reader #&x and #vfx(...)
	   "BOX" "MAKE-BOX" "BOX-P" "BOX-CONTENTS" "LIST->FXVECTOR" "FXVECTOR-P"
	   "PROCEDURE-DISPLAY-NAME"	;write's #{Procedure name}
	   ;; and stencil vectors, #5vs(...)
	   "STENCIL-VECTOR" "MAKE-STENCIL-VECTOR" "STENCIL-VECTOR-P" "STENCIL-VECTOR-MASK"
	   "STENCIL-VECTOR-ELEMENTS" "STENCIL-VECTOR-MASK-WIDTH"
	   ;; SRFI 4/160 vectors: reader #s16(...), writer
	   "NUMERIC-VECTOR-TYPES" "LIST->NUMERIC-VECTOR" "NUMERIC-VECTOR-TAG"
	   "NUMERIC-VECTOR-ELEMENTS" "NUMERIC-VECTOR-ELEMENT"
	   ;; Numbers (numbers.lisp)
	   "PARSE-SCHEME-NUMBER" "FORMAT-SCHEME-NUMBER"
	   "INEXACT" "EXACT" "EXACT-P" "INEXACT-P" "INTEGER-NUMBER-P"
	   "RATIONAL-NUMBER-P" "NAN-P" "INFINITE-P"
	   "SCHEME-FLOOR" "SCHEME-CEILING" "SCHEME-TRUNCATE" "SCHEME-ROUND"
	   "SCHEME-MAX" "SCHEME-MIN" "SCHEME-SQRT" "SCHEME-EXP" "SCHEME-LOG"
	   "SCHEME-MAGNITUDE" "SCHEME-ANGLE" "SCHEME-MAKE-POLAR"
	   "SCHEME-NEWLINE" "SCHEME-WRITE-CHAR" "SHARP-BANG-DATUM" "*SHARP-BANG-DATA*"
	   "WRITE-A-STRING" "WRITE-SIMPLE-DATUM"
	   "SCHEME-SUBSTRING" "SCHEME-STRING-COPY" "SCHEME-STRING->LIST" "SCHEME-LIST->STRING"
	   "SCHEME-SIN" "SCHEME-COS" "SCHEME-TAN" "SCHEME-ASIN" "SCHEME-ACOS"
	   "SCHEME-ATAN" "SCHEME-EXPT" "SCHEME-ODDP" "SCHEME-EVENP" "SCHEME-IMAG-PART"
	   "SCHEME=" "SCHEME<" "SCHEME>" "SCHEME<=" "SCHEME>="
	   "SCHEME+" "SCHEME-" "SCHEME*"
	   "SCHEME/" "SCHEME-ABS" "SCHEME-PLUSP" "SCHEME-MINUSP"
	   "SCHEME-QUOTIENT" "SCHEME-REMAINDER" "SCHEME-MODULO" "SCHEME-ZEROP"
	   "CALL-WITH-IEEE-ARITHMETIC" "DISABLE-FLOAT-TRAPS" "LIMIT-THREAD-STACK-SIZE"
	   ;; checks that name their procedure (builtin.scm, CONDITION-WHO)
	   "SET-STRING-CHAR" "STRINGS-EQUAL" "FILL-STRING" "THE-WHO" "CHECKED-SVREF" "CHECKED-SVSET" "CHECKED-SCHAR" "CONDITION-WHO"
	   "WHO-TYPE-ERROR"
	   "PROCEDUREP"			;for PROCEDURE?
	   "CALL-WITH-ESCAPE"		;for CALL-WITH-CURRENT-CONTINUATION
	   "SCHEME-SYMBOL-P"		;for SYMBOL?
	   "SCHEME-EQUAL-P"		;for MEMBER, ASSOC, EQUAL?
	   "SCHEME-EQV-P" "SCHEME-MEMV" "SCHEME-ASSV" "NAN-KEY" ;for EQV?, MEMV, ASSV
	   "BOOLEANP"
	   "CHAR-WHITESPACE-P"
	   "CHAR-NUMERIC-P"
	   "INPUT-PORT-P"
	   "OUTPUT-PORT-P"
	   "REALP"
	   ;; Additional auxiliaries for Revised^4 non-builtins
	   "SCHEME-LOAD"		;forward reference from RTS to EVAL
	   "SCHEME-READTABLE"		;for READ
	   "EOF-OBJECT"			;for READ, READ-CHAR
	   ;; ... and for Revised^5
	   "SCHEME-EVAL"
	   "SCHEME-REPORT-ENVIRONMENT"
	   "*CURRENT-REP-ENVIRONMENT*"
	   ;; Random
	   "SCHEME-ERROR"
	   "SCHEME-WARN"
	   "SCHEME-USER-ENVIRONMENT"
	   "SCHEME-READ-USING-COMMONLISP-READER"
	   "*DEFINE-SYNTAX!*"

	   ;; Invoking the translator
	   "SCHEME-COMPILE"
	   "SCHEME-COMPILE-FILE"
	   "TRANSLATE-FILE"

	   ;; REP loop
	   "SET-REP-ENVIRONMENT!"
	   "SCHEME"
	   "QUIT"

	   ;; Handy
	   "PP"
	   "BENCHMARK-MODE"

	   ;; Symbols in the LISP (or COMMON-LISP) package used by
	   ;; translated programs and by the translator itself.
	   "FRESH-LINE"      ;Added by JAR 10/8/1999
	   "&BODY" ;rts.lisp
	   "&OPTIONAL"
	   "&REST"
	   "*"
	   "*DEFAULT-PATHNAME-DEFAULTS*"
	   "*FEATURES*"
	   "*PACKAGE*"
	   "*PRINT-BASE*"
	   "*PRINT-CASE*"
	   "*QUERY-IO*"
	   "*READTABLE*"
	   "*READ-BASE*" ;rts.lisp
	   "*SHARP-SHARP*" ;rts.lisp
	   "*SCHEME-READ*"
	   "SKIP-SCRIPT-HEADER" ;readwrite.lisp
	   "*SCHEME-WRITE*"
	   "*SCHEME-DISPLAY*"
	   "*STANDARD-INPUT*"
	   "*STANDARD-OUTPUT*"
	   "+"
	   "-"
	   "/"
	   "<"
	   "<="
	   "="
	   ">"
	   ">="
	   "ABS"
	   "ACOS"
	   "ALPHA-CHAR-P"
	   "AND"
	   "APPEND"
	   "APPLY"
	   "ASIN"
	   "ASSOC"
	   "ATAN"
	   "BLOCK"
	   "BOUNDP"
	   "CAAAAR"
	   "CAAADR"
	   "CAAAR"
	   "CAADAR"
	   "CAADDR"
	   "CAADR"
	   "CAAR"
	   "CADAAR"
	   "CADADR"
	   "CADAR"
	   "CADDAR"
	   "CADDDR"
	   "CADDR"
	   "CADR"
	   "CAR"
	   "CASE"
	   "CDAAAR"
	   "CDAADR"
	   "CDAAR"
	   "CDADAR"
	   "CDADDR"
	   "CDADR"
	   "CDAR"
	   "CDDAAR"
	   "CDDADR"
	   "CDDAR"
	   "CDDDAR"
	   "CDDDDR"
	   "CDDDR"
	   "CDDR"
	   "CDR"
	   "CEILING"
	   "CHAR"
	   "CHAR-CODE"
	   "CHAR-DOWNCASE"
	   "CHAR-EQUAL"
	   "CHAR-GREATERP"
	   "CHAR-LESSP"
	   "CHAR-NOT-GREATERP"
	   "CHAR-NOT-LESSP"
	   "CHAR-UPCASE"
	   "CHAR<"
	   "CHAR<="
	   "CHAR="
	   "CHAR>"
	   "CHAR>="
	   "CHARACTERP"
	   "CIS"
	   "CLOSE"
	   "CODE-CHAR"
	   "COERCE"
	   "COMPILE"
	   "COMPILE-FILE" ;helps with debugging
	   "COMPILED-FUNCTION-P"
	   "COMPLEX"
	   "COND"  ;?
	   "CONS"
	   "CONSP"
	   "COPY-LIST"
	   "COPY-READTABLE"
	   "COPY-SEQ"
	   "COS"
	   "DECLARE"
	   "DEFMACRO" ;for rts.lisp
	   "DEFPACKAGE"
	   "DEFSTRUCT"
	   "DEFTYPE"
	   "DEFUN"
	   "DEFVAR"  ;read, write
	   "DENOMINATOR"
	   "DIGIT-CHAR-P"
	   "DO"  ;?
	   "DRIBBLE"
	   "EQ"
	   "EQL"
	   "EQUAL"
	   "ERROR"
	   "EVAL"
	   "EVENP"
	   "EXP"
	   "EXPORT"
	   "EXPT"
	   "FBOUNDP"
	   "FILL"
	   "FIND-PACKAGE"
	   "FLET"
	   "FLOAT"
	   "FLOATP"
	   "FLOOR"
	   "FORMAT"
	   "FUNCALL"
	   "FUNCTION"
	   "GCD"
	   "GENSYM"
	   "GET"
	   "GETHASH"
	   "GO"
	   "IF"
	   "IGNORE" ;rts.lisp
	   "IMAGPART"
	   "IMPORT"
	   "IN-PACKAGE"
	   "INTEGERP"
	   ;; "INTERN"                 ;++ ABCL lossage
	   "LABELS"
	   "LAMBDA"
	   "LAST"
	   "LCM"
	   "LENGTH"
	   "LET"
	   "LET*"  ;?
	   "LISP-IMPLEMENTATION-TYPE"
	   "LISP-IMPLEMENTATION-VERSION"
	   "LIST"
	   "LISTEN"
	   "LOAD"
	   "LOCALLY"
	   "LOG"
	   "LOWER-CASE-P"
	   "MACRO-FUNCTION"
	   "MAKE-HASH-TABLE"
	   "MAKE-PACKAGE"
	   "MAKE-PATHNAME"
	   "MAKE-STRING" ;?
	   "MAP" ;?
	   "MAPC"
	   "MAPCAR"
	   "MAX"
	   "MEMBER"
	   "MERGE-PATHNAMES"
	   "MIN"
	   "MINUSP"
	   "MOD"
	   "MULTIPLE-VALUE-BIND"
	   "MULTIPLE-VALUE-CALL"
	   "NAMESTRING"
	   "NIL"
	   "NOT"
	   "NTH"
	   "NTHCDR"
	   "NULL"
	   "NUMBERP"
	   "NUMERATOR"
	   "ODDP"
	   "OPEN"
	   "OR"
	   "OTHERWISE"
	   "PACKAGE-NAME"
	   "PACKAGE-USE-LIST"
	   "PATHNAME"
	   "PEEK-CHAR"
	   "PHASE"
	   "PLUSP"
	   "POSITION"
	   "PRIN1"
	   "PRINC"
	   "PROG"
	   "PROGN"
	   "PROGV"
	   "PSETQ"
	   "QUOTE"
	   "RATIONALIZE"
	   "RATIONALP"
	   "READ"
	   "READ-CHAR"
	   "REALPART"
	   "REM"
	   "REMOVE"
	   "RENAME-PACKAGE"
	   "RETURN"
	   "RETURN-FROM"
	   "REVERSE"
	   "ROUND"
	   "SET"
	   "SET-MACRO-CHARACTER"
	   "SETF"
	   "SETQ"
	   "SIMPLE-STRING"
	   "SIMPLE-STRING-P"
	   "STRINGP"
	   "SIMPLE-VECTOR"
	   "SIN"
	   "SPECIAL"
	   "SQRT"
	   "STRING" ;?
	   "STRING-CAPITALIZE"
	   "STRING-DOWNCASE"
	   "STRING-EQUAL"
	   "STRING-GREATERP"
	   "STRING-LESSP"
	   "STRING-NOT-GREATERP"
	   "STRING-NOT-LESSP"
	   "STRING-UPCASE"
	   "STRING<"
	   "STRING<="
	   "STRING="
	   "STRING>"
	   "STRING>="
	   "SUBLIS"
	   "SUBSEQ"
	   "SVREF"
	   "SYMBOL-FUNCTION"
	   "SYMBOL-NAME"
	   "SYMBOL-PACKAGE"
	   "SYMBOL-VALUE"
	   "SYMBOLP" ;rts.lisp
	   "T"
	   "TAN"
	   "TERPRI"
	   "THE"
	   "TRUENAME"
	   "TRUNCATE"
	   "TYPE-OF"
	   "UNLESS"
	   "UNUSE-PACKAGE"
	   "UNWIND-PROTECT" ;rts.lisp
	   "UPPER-CASE-P"
	   "USE-PACKAGE"
	   "VALUES"
	   "VALUES-LIST"
	   "VECTOR"
	   "WARN"
	   "WHEN" ;rts.lisp
	   "WITH-OPEN-FILE"
	   "WRITE"
	   "WRITE-CHAR"
	   "WRITE-TO-STRING"
	   "Y-OR-N-P"
	   "ZEROP"
	   ;; rts.lisp:
	   "MAKE-SEQUENCE"
	   "READ-PRESERVING-WHITESPACE"
	   "FIND-IF"
	   "INLINE"
	   "WITH-INPUT-FROM-STRING"
	   "FIND-SYMBOL"
	   "CONCATENATE"
	   "KEYWORDP"
	   "PROCLAIM"
	   "SIMPLE-VECTOR-P"
	   ))

;++ ABCL lossage

(let ((*package* (find-package "QS")))
  (export (intern "INTERN")))
