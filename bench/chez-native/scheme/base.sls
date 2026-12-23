;;; (scheme base) for Chez Scheme, of Chez's own procedures: the names
;;; r7rs-benchmarks' programs use (not all of R7RS), so that they time
;;; Chez itself and not a portable R7RS layer over it.  A name whose R7RS
;;; procedure takes more arguments than Chez's calls Chez's when it isn't
;;; given them.
#!chezscheme
(library (scheme base)
  (export
   * + - / < <= = > >= => _ ... abs and append apply assoc assq assv begin binary-port?
   boolean=? boolean? bytevector bytevector-append bytevector-copy bytevector-copy!
   bytevector-length bytevector-u8-ref bytevector-u8-set! bytevector? caar cadr
   call-with-current-continuation call-with-port call-with-values call/cc car case cdar
   cddr cdr ceiling char->integer char-ready? char<=? char<? char=? char>=? char>? char?
   close-input-port close-output-port close-port complex? cond cons current-error-port
   current-input-port current-output-port define define-record-type define-syntax define-values denominator
   do dynamic-wind else eof-object eof-object? eq? equal? eqv? error error-object-irritants
   error-object-message error-object? even? exact exact-integer-sqrt exact-integer? exact?
   expt floor floor-quotient floor-remainder flush-output-port for-each gcd
   get-output-string guard if inexact inexact? input-port? integer->char integer? lambda
   lcm length let let* let*-values let-syntax let-values letrec letrec* letrec-syntax list
   list->string list->vector list-copy list-ref list-set! list-tail list? make-bytevector
   make-list make-parameter make-string make-vector map max member memq memv min modulo
   negative? newline not null? number->string number? numerator odd? open-input-string
   open-output-string or output-port? pair? parameterize peek-char port? positive?
   procedure? quasiquote quote quotient raise raise-continuable rational? rationalize
   read-char read-line read-string real? remainder reverse round set! set-car! set-cdr! square
   string string->list string->number string->symbol string->utf8 string->vector
   string-append string-copy string-copy! string-fill! string-for-each string-length string-map
   string-ref string-set! string<=? string<? string=? string>=? string>? string? substring
   symbol->string symbol=? symbol? syntax-error syntax-rules textual-port? truncate
   truncate-quotient truncate-remainder unless unquote unquote-splicing utf8->string values
   vector vector->list vector->string vector-append vector-copy vector-copy! vector-fill!
   vector-for-each vector-length vector-map vector-ref vector-set! vector? when
   with-exception-handler write-char write-string zero?)
  (import (only (chezscheme)
        * + - / < <= = > >= => _ ... abs and append apply assq assv begin
        binary-port? boolean=? boolean? bytevector bytevector-length
        bytevector-u8-ref bytevector-u8-set! bytevector? caar cadr
        call-with-current-continuation call-with-port call-with-values call/cc
        car case cdar cddr cdr ceiling char->integer char-ready? char<=? char<?
        char=? char>=? char>? char? close-input-port close-output-port
        close-port complex? cond cons current-error-port current-input-port
        current-output-port define define-syntax define-values denominator do
        dynamic-wind else eof-object eof-object? eq? equal? eqv? even? exact
        exact? expt floor flush-output-port for-each gcd get-output-string guard
        if inexact inexact? input-port? integer->char integer? lambda lcm length
        let let* let*-values let-syntax let-values letrec letrec* letrec-syntax
        list list->string list->vector list-ref list-tail list? make-bytevector
        make-list make-parameter make-string make-vector map max memq memv min
        modulo negative? newline not null? number->string number? numerator odd?
        open-input-string open-output-string or output-port? pair? parameterize
        peek-char port? positive? procedure? quasiquote quote quotient raise
        raise-continuable rational? rationalize read-char real? remainder
        reverse round set! set-car! set-cdr! string string->number
        string->symbol string-append string-for-each string-length string-ref
        string-set! string<=? string<? string=? string>=? string>? string?
        substring symbol->string symbol=? symbol? syntax-error syntax-rules
        textual-port? truncate unless unquote unquote-splicing values vector
        vector-for-each vector-length vector-map vector-ref vector-set! vector?
        when with-exception-handler write-char zero? case-lambda
        condition-irritants irritants-condition? message-condition?
        condition-message get-line get-string-n put-string syntax-case syntax
        with-syntax memp bound-identifier=? u8-list->bytevector
        bytevector->u8-list immutable mutable fields protocol)
	  (prefix (only (chezscheme) member assoc string-copy string->list vector->list vector-fill!
			string-fill! bytevector-copy bytevector-copy! utf8->string string->utf8
			vector-copy error exact-integer-sqrt list-copy define-record-type)
		  c:))

  (define-syntax define-ranged
    ;; (define-ranged (name x) whole part): all of X, or from START to END
    (syntax-rules ()
      ((_ (name x length) whole (s e) part)
       (define name
	 (case-lambda
	   ((x) whole)
	   ((x s) (let ((e (length x))) part))
	   ((x s e) part))))))

  (define-ranged (string-copy s string-length) (c:string-copy s) (i e) (substring s i e))
  (define-ranged (string->list s string-length) (c:string->list s) (i e) (c:string->list (substring s i e)))
  (define-ranged (vector-copy v vector-length) (c:vector-copy v) (i e)
    (let ((r (make-vector (- e i)))) (do ((j i (+ j 1))) ((= j e) r) (vector-set! r (- j i) (vector-ref v j)))))
  (define-ranged (vector->list v vector-length) (c:vector->list v) (i e)
    (do ((j (- e 1) (- j 1)) (l '() (cons (vector-ref v j) l))) ((< j i) l)))
  (define-ranged (bytevector-copy b bytevector-length) (c:bytevector-copy b) (i e)
    (let ((r (make-bytevector (- e i)))) (c:bytevector-copy! b i r 0 (- e i)) r))
  (define-ranged (utf8->string b bytevector-length) (c:utf8->string b) (i e) (c:utf8->string (bytevector-copy b i e)))
  (define-ranged (string->utf8 s string-length) (c:string->utf8 s) (i e) (c:string->utf8 (substring s i e)))
  (define-ranged (string->vector s string-length) (list->vector (c:string->list s)) (i e)
    (list->vector (c:string->list (substring s i e))))
  (define-ranged (vector->string v vector-length) (list->string (c:vector->list v)) (i e)
    (list->string (vector->list v i e)))
  (define vector-fill!
    (case-lambda
      ((v x) (c:vector-fill! v x))
      ((v x i) (vector-fill! v x i (vector-length v)))
      ((v x i e) (do ((j i (+ j 1))) ((= j e)) (vector-set! v j x)))))
  (define string-fill!
    (case-lambda
      ((v x) (c:string-fill! v x))
      ((v x i) (string-fill! v x i (string-length v)))
      ((v x i e) (do ((j i (+ j 1))) ((= j e)) (string-set! v j x)))))
  (define-syntax define-copy!
    (syntax-rules ()
      ((_ name length ref set)
       (define name
	 (case-lambda
	   ((to at from) (name to at from 0 (length from)))
	   ((to at from i) (name to at from i (length from)))
	   ((to at from i e)
	    (if (< at i)
		(do ((j i (+ j 1)) (k at (+ k 1))) ((= j e)) (set to k (ref from j)))
		(do ((j (- e 1) (- j 1)) (k (+ at (- e i 1)) (- k 1))) ((< j i)) (set to k (ref from j))))))))))
  (define-copy! vector-copy! vector-length vector-ref vector-set!)
  (define-copy! string-copy! string-length string-ref string-set!)
  (define bytevector-copy!
    (case-lambda
      ((to at from) (c:bytevector-copy! from 0 to at (bytevector-length from)))
      ((to at from i) (c:bytevector-copy! from i to at (- (bytevector-length from) i)))
      ((to at from i e) (c:bytevector-copy! from i to at (- e i)))))
  (define (vector-append . vs) (list->vector (apply append (map c:vector->list vs))))
  (define (bytevector-append . bs) (u8-list->bytevector (apply append (map bytevector->u8-list bs))))

  (define member
    (case-lambda
      ((x l) (c:member x l))
      ((x l same?) (let loop ((l l)) (cond ((null? l) #f) ((same? x (car l)) l) (else (loop (cdr l))))))))
  (define assoc
    (case-lambda
      ((x l) (c:assoc x l))
      ((x l same?) (let loop ((l l)) (cond ((null? l) #f) ((same? x (caar l)) (car l)) (else (loop (cdr l))))))))
  (define (list-copy x) (if (pair? x) (cons (car x) (list-copy (cdr x))) x))
  (define (list-set! l i x) (set-car! (list-tail l i) x))
  (define string-map
    (case-lambda
      ((f s) (list->string (map f (c:string->list s))))
      ((f . ss) (list->string (apply map f (map c:string->list ss))))))
  (define (square x) (* x x))
  (define (exact-integer? x) (and (integer? x) (exact? x)))
  (define (exact-integer-sqrt x) (c:exact-integer-sqrt x))
  (define (floor-quotient a b) (floor (/ a b)))
  (define floor-remainder modulo)
  (define truncate-quotient quotient)
  (define truncate-remainder remainder)

  (define (error message . irritants) (apply c:error #f message irritants))
  (define (error-object? x) (message-condition? x))
  (define (error-object-message x) (condition-message x))
  (define (error-object-irritants x) (if (irritants-condition? x) (condition-irritants x) '()))

  (define read-line (case-lambda (() (get-line (current-input-port))) ((p) (get-line p))))
  (define read-string (case-lambda ((n) (get-string-n (current-input-port) n)) ((n p) (get-string-n p n))))
  (define write-string
    (case-lambda
      ((s) (put-string (current-output-port) s))
      ((s p) (put-string p s))
      ((s p i) (put-string p s i))
      ((s p i e) (put-string p s i (- e i)))))

  ;; SRFI 9's syntax, of Chez's records
  (define-syntax define-record-type
    (lambda (x)
      (syntax-case x ()
	((_ name (make arg ...) pred field ...)
	 (let ((field-spec
		(lambda (f)
		  (syntax-case f ()
		    ((n get) #'(immutable n get))
		    ((n get set) #'(mutable n get set)))))
	       (field-name (lambda (f) (syntax-case f () ((n . more) #'n)))))
	   (with-syntax (((spec ...) (map field-spec #'(field ...)))
			 ((init ...)
			  (map (lambda (f)
				 (if (memp (lambda (a) (bound-identifier=? a (field-name f))) #'(arg ...))
				     (field-name f)
				     #'#f))
			       #'(field ...)))
			 (tname (syntax-case #'name () ((n . more) #'n) (n #'n))))
	     #'(c:define-record-type (tname make pred)
		 (fields spec ...)
		 (protocol (lambda (new) (lambda (arg ...) (new init ...))))))))))))
