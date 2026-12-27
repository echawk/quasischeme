(use-modules (ice-9 rdelim) (ice-9 binary-ports))
(set-port-encoding! (current-output-port) "UTF-8")
;;; What READ gives for plain data, which src/guile/read.lisp reads, and for
;;; what it leaves to Guile's reader; each datum with the line, column and
;;; file of every part of it, and the port's position after it.  read.out is
;;; what Guile 3.0.9 prints.
(define (props x)
  (define seen '())
  (let lp ((x x))
    (cons (let ((p (source-properties x))) (if (null? p) '() (list (assq-ref p 'line) (assq-ref p 'column) (assq-ref p 'filename))))
          (cond ((pair? x) (cons (lp (car x)) (lp (cdr x))))
                ((vector? x) (map lp (vector->list x)))
                (else '())))))
(define (all s)
  (let ((p (open-input-string s)))
    (let lp ()
      (let ((x (catch #t (lambda () (read p)) (lambda (k . a) (cons 'err k)))))
        (write x) (display " ") (write (props x))
        (display " at ") (write (port-line p)) (display ":") (write (port-column p)) (newline)
        (unless (or (eof-object? x) (and (pair? x) (eq? (car x) 'err))) (lp))))))
(for-each
 (lambda (s) (write s) (newline) (all s))
 (list "" "a" "abc def" "  (a b . c) x" "(a . (b c))" "( . x)" "(a . b c)" "(a" ")" "[a b]" "[a b)" "(a]"
       "'a '(b) `(a ,b ,@c) ,x" "' a" "'" "\"abc\" \"a\\nb\\\"\\\\\" \"\\x41;\"" "\"line1\nline2\tx\" y" "\"unfinished"
       "1 -1 +1 1.5 -2.5e3 1/2 +i 1+2i + - ... -> -a 1+ .5 . 5. 123456789012345678 1234567890123456789 -99999999999999999999 1e400 1/0 0/0 -1/2 1.e2 a1e5 1-e2 .5e1 1.# 1#.# 1e2+3i #xff 12@3"
       "#t #f #true #false #tr #() #(1 (2 3) #(4)) #\\a #\\space #\\( #\\) #\\nul #\\x41 #\\newline #\\tab #\\foo"
       "#t#f" "(#t(a))" "#:key :key key: #u8(1 2) #vu8(1 2) #'a #;a b" "; comment\n a ; x\n\n  b" "#| block |# a" "#!r6rs a"
       "\t(a\tb\n\t c)\r\n d\fe" "(λ x) caf\u00e9 (a \"é\" b)" "|a b| {a} a|b a'b a`b a,b" "ABC Def" "(quote . a)" "((((a))))" "(a;c\n b)" "(a ;é\n b) c" ". a" "'. b" "(a . 'b)" "(1 . (2 . (3 . ())))"
       "@a a@b ,@a , a ,\n@b" "\"\" ()" "(() [] #())" "-" "+5" "-0" "00012" "1.0 2." "nan.0 +nan.0 -inf.0 inf" "a\x0bb" "a\x7fb" "é" ))
(define data-file (string-append (or (getenv "TMPDIR") "/tmp") "/quasischeme-read-" (number->string (getpid))))
(define (long n) (string-join (map (lambda (i) (string-append "(item " (number->string i) " \"s" (number->string i) "\" #\\a " (number->string (/ i 8.)) ")")) (iota n)) "\n"))
(define (sum x) (cond ((pair? x) (+ (sum (car x)) (sum (cdr x)))) ((number? x) x) ((string? x) (string-length x)) (else 0)))
(define (check s)
  (let ((p (open-input-string s)))
    (let lp ((n 0) (t 0)) (let ((x (read p))) (if (eof-object? x) (begin (write (list n t (port-line p) (port-column p))) (newline)) (lp (+ n 1) (+ t (sum x) (assq-ref (source-properties x) 'line) (assq-ref (source-properties x) 'column))))))))
(check (long 5000))
(check (string-append "(" (long 5000) ")"))
(call-with-output-file data-file (lambda (p) (display (long 20000) p) (display "\n(" p) (display (long 20000) p) (display ")\nabc" p)))
(call-with-input-file data-file (lambda (p) (let lp ((n 0) (t 0)) (let ((x (read p))) (if (eof-object? x) (begin (write (list n t (port-line p) (port-column p) (ftell p))) (newline)) (lp (+ n 1) (+ t (sum x) (if (pair? x) (assq-ref (source-properties x) 'line) 1))))))))
(delete-file data-file)
;; read, then characters
(let ((p (open-input-string "abc def (1 2)rest of line\nx")))
  (write (read p)) (write (read-char p)) (write (read p)) (write (read p)) (write (read-line p)) (write (read p)) (write (read-char p)) (write (read p)) (newline))
;; options and extensions
(let ((p (open-input-string "(ABC def) :a"))) (read-enable 'case-insensitive) (write (read p)) (read-disable 'case-insensitive) (newline))
(read-set! keywords 'prefix) (write (read (open-input-string "(:a b)"))) (read-set! keywords #f) (newline)
(read-hash-extend #\t (lambda (c p) 'mine)) (write (read (open-input-string "(#t b)"))) (read-hash-extend #\t #f) (newline)
(write (read (open-input-string "(#t b)"))) (newline)
(let ((x (read (open-input-string "(a (b) \"s\")")))) (set-source-properties! (cadr x) '((line . 77))) (write (list (source-properties x) (source-properties (cadr x)) (source-properties (caddr x)))) (newline))
(let ((x (read (open-input-string (string-append (make-string 1500 #\() (make-string 1500 #\))))))) (let lp ((x x) (n 0)) (if (pair? x) (lp (car x) (+ n 1)) (begin (write n) (newline)))))
(let ((p (open-input-string "\ufeffabc"))) (write (read p)) (newline))
(let ((p (open-input-string "(a b)"))) (set-port-line! p 10) (set-port-column! p 5) (write (source-properties (read p))) (write (port-column p)) (newline))
(let ((p (open-input-string "abc"))) (close-port p) (write (catch #t (lambda () (read p)) (lambda (k . a) k))) (newline))
(write (read (open-bytevector-input-port #vu8(40 97 32 98 41)))) (newline)
(write (with-input-from-string "(x y) z" (lambda () (list (read) (read) (read))))) (newline)
