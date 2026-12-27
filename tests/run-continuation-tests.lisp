;; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-

;;;; Full continuations (src/continuations.lisp): re-entry, multi-shot
;;;; continuations, dynamic-wind, and the frame-aware map, for-each and
;;;; call-with-values.  Each case is evaluated at the R7RS REPL with
;;;; full continuations on, and its written value compared.
;;;;
;;;; Usage:  sbcl --dynamic-space-size 1GB --control-stack-size 64MB \
;;;;              --script tests/run-continuation-tests.lisp [-v]

(require :asdf)

(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(defun load-system (system)
  (if (find-package "QL")
      (uiop:symbol-call "QL" "QUICKLOAD" system :silent t)
      (asdf:load-system system)))

(let* ((here (make-pathname :name nil :type nil
			    :defaults (or *load-truename* *load-pathname*)))
       (root (merge-pathnames (make-pathname :directory '(:relative :up)) here)))
  (pushnew (truename root) asdf:*central-registry* :test #'equal))

(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (load-system :quasischeme/api)))

(defparameter *verbose* (member "-v" (uiop:command-line-arguments) :test #'string=))

(r7rs:eval "(+ 1 2)")			; boot
(setq qsx::*full-continuations* t)

;;; (expression . expected written value)
(defparameter *tests* '(
;; delimited continuations (src/control.sls): aborts, composable
;; continuations called more than once, shift/reset, dynamic-wind
;; through an abort and back, escapes, nested tags, constant stack;
;; each a program, so that its import is in effect
("(import (scheme base) (quasischeme control)) (call-with-prompt 'foo (lambda () (+ 1 (abort-to-prompt 'foo 41))) (lambda (k v) (+ v 1)))" . "42")
("(import (scheme base) (quasischeme control)) (let ((k (call-with-prompt 'foo (lambda () (+ 34 (abort-to-prompt 'foo))) (lambda (k) k)))) (list (k 10) (k 20)))" . "(44 54)")
("(import (scheme base) (quasischeme control)) (list (reset (+ 1 (shift k (k (k 10))))) (+ 1 (reset (* 2 (shift k (k (k 3)))))) (reset (+ 1 (shift k 42))))" . "(12 13 42)")
("(import (scheme base) (quasischeme control)) (let () (define (walk tree) (reset (let w ((t tree)) (cond ((null? t) 'done) ((pair? t) (w (car t)) (w (cdr t))) (else (shift k (cons t k))))) 'done)) (let loop ((r (walk '((1 2) (3 (4 5)) 6))) (acc '())) (if (pair? r) (loop ((cdr r) #f) (cons (car r) acc)) (reverse acc))))" . "(1 2 3 4 5 6)")
("(import (scheme base) (quasischeme control)) (let* ((log '()) (note (lambda (x) (set! log (cons x log)))) (k (call-with-prompt 'p (lambda () (dynamic-wind (lambda () (note 'in)) (lambda () (abort-to-prompt 'p) (note 'body) 7) (lambda () (note 'out)))) (lambda (k) k)))) (list (k) (reverse log)))" . "(7 (in out in body out))")
("(import (scheme base) (quasischeme control)) (list (let/ec out (+ 1 (out 99))) (call-with-prompt 'a (lambda () (call-with-prompt 'b (lambda () (abort-to-prompt 'a 1)) (lambda (k v) 'b))) (lambda (k v) (list 'a v))))" . "(99 (a 1))")
("(import (scheme base) (quasischeme control)) (let ((k (reset (let loop ((i 0)) (if (= i 100000) i (begin (shift k k) (loop (+ i 1)))))))) (let run ((k k)) (if (procedure? k) (run (k #f)) k)))" . "100000")
("(import (scheme base) (quasischeme control)) (guard (e (#t 'no-prompt)) (abort-to-prompt (make-prompt-tag) 1))" . "no-prompt")
("(let ((path '()) (c #f)) (let ((add (lambda (s) (set! path (cons s path))))) (dynamic-wind (lambda () (add 'connect)) (lambda () (add (call-with-current-continuation (lambda (c0) (set! c c0) 'talk1)))) (lambda () (add 'disconnect))) (if (< (length path) 4) (c 'talk2) (reverse path))))" . "(connect talk1 disconnect connect talk2 disconnect)")
("(let ((k #f) (n 0)) (let ((r (+ 1 (call/cc (lambda (c) (set! k c) 1))))) (set! n (+ n 1)) (if (< n 3) (k r) (list r n))))" . "(4 3)")
("(let ((r '())) (define (gen) (call/cc (lambda (ret) (for-each (lambda (x) (call/cc (lambda (resume) (set! gen (lambda () (resume #f))) (ret x)))) '(1 2 3)) (ret 'done)))) (let loop ((v (gen))) (if (eq? v 'done) (reverse r) (begin (set! r (cons v r)) (loop (gen))))))" . "(1 2 3)")
("(call/cc (lambda (k) (+ 1 (k 42))))" . "42")
("(map (lambda (x) (* x x)) '(1 2 3))" . "(1 4 9)")
("(call-with-values (lambda () (values 1 2)) +)" . "3")
("(guard (e (#t (list 'caught e))) (raise 'oops))" . "(caught oops)")
("(let ((k #f) (xs '())) (let ((x (call/cc (lambda (c) (set! k c) 0)))) (set! xs (cons (lambda () x) xs)) (if (< x 3) (k (+ x 1)) (map (lambda (f) (f)) xs))))" . "(3 2 1 0)")
("(let loop ((i 0) (acc '())) (if (= i 5) (reverse acc) (loop (+ i 1) (cons (call/cc (lambda (k) (k (* i i)))) acc))))" . "(0 1 4 9 16)")
("(let ((n 0)) (for-each (lambda (x) (set! n (+ n x))) '(1 2 3)) n)" . "6")
("(call/cc (lambda (ret) (for-each (lambda (x) (ret x)) '(1 2 3)) 'done))" . "1")
("(let ((k2 #f) (n 0)) (for-each (lambda (x) (call/cc (lambda (k) (if (= x 2) (set! k2 k))))) '(1 2 3)) (set! n (+ n 1)) (if (< n 3) (k2 #f) n))" . "3")
("(let ((k #f) (n 0)) (let ((l (map (lambda (x) (call/cc (lambda (c) (if (= x 2) (set! k c)) x))) '(1 2 3)))) (set! n (+ n 1)) (if (= n 1) (k 20) (list n l))))" . "(2 (1 20 3))")
("(let ((x 1) (k #f)) (let ((v (call/cc (lambda (c) (set! k c) 0)))) (set! x (+ x 1)) (if (< v 2) (k (+ v 1)) x)))" . "4")
("(let ((acc '()) (k #f)) (dynamic-wind (lambda () (set! acc (cons 'in acc))) (lambda () (call/cc (lambda (c) (set! k c))) (set! acc (cons 'body acc))) (lambda () (set! acc (cons 'out acc)))) (if (< (length acc) 6) (k #f) (reverse acc)))" . "(in body out in body out)")
;; re-entry through vector-map, string-for-each and map over two lists
("(let ((k #f) (n 0)) (let ((v (vector-map (lambda (x) (call/cc (lambda (c) (if (= x 2) (set! k c)) x))) #(1 2 3)))) (set! n (+ n 1)) (if (= n 1) (k 20) (list n v))))" . "(2 #(1 20 3))")
("(let ((k #f) (acc '())) (string-for-each (lambda (c) (call/cc (lambda (r) (if (char=? c #\\b) (set! k r)))) (set! acc (cons c acc))) \"abc\") (if (< (length acc) 5) (k #f) (list->string (reverse acc))))" . "\"abcbc\"")
("(let ((k #f) (n 0)) (let ((l (map (lambda (x y) (call/cc (lambda (c) (if (= x 2) (set! k c)) (+ x y)))) '(1 2 3) '(10 20 30)))) (set! n (+ n 1)) (if (= n 1) (k 0) (list n l))))" . "(2 (11 0 33))")
;; map makes its list in order, so what a continuation shares with it must not
;; change when another goes on: each return's list is its own
("(let ((ks '()) (n 0) (r '())) (let ((l (apply map (lambda (x . y) (call/cc (lambda (k) (if (memv x '(2 3)) (set! ks (append ks (list k)))) x))) '((1 2 3 4))))) (set! r (cons l r)) (set! n (+ n 1)) (if (< n 5) ((list-ref ks (if (odd? n) 0 1)) (* n 10)) (reverse r))))" . "((1 2 3 4) (1 10 3 4) (1 2 20 4) (1 30 3 4) (1 2 40 4))")
("(let ((ks '()) (n 0) (r '())) (let ((l (apply map (lambda (x . y) (call/cc (lambda (k) (if (memv x '(2 3)) (set! ks (append ks (list k)))) x))) '((1 2 3 4) (a b c d))))) (set! r (cons l r)) (set! n (+ n 1)) (if (< n 5) ((list-ref ks (if (odd? n) 0 1)) (* n 10)) (reverse r))))" . "((1 2 3 4) (1 10 3 4) (1 2 20 4) (1 30 3 4) (1 2 40 4))")
("(let ((ks '()) (n 0) (r '())) (let ((l (apply map (lambda (x . y) (call/cc (lambda (k) (if (memv x '(2 3)) (set! ks (append ks (list k)))) x))) '((1 2 3 4) (a b c d) (5 6 7 8))))) (set! r (cons l r)) (set! n (+ n 1)) (if (< n 5) ((list-ref ks (if (odd? n) 0 1)) (* n 10)) (reverse r))))" . "((1 2 3 4) (1 10 3 4) (1 2 20 4) (1 30 3 4) (1 2 40 4))")
;; re-entering through a Lisp procedure without a frame-aware version is an error
("(let ((k #f) (n 0)) (guard (e (#t 'barrier)) (let ((r (list-sort (lambda (a b) (call/cc (lambda (c) (if (not k) (set! k c)))) (< a b)) '(3 1 2)))) (set! n (+ n 1)) (if (< n 2) (k #t) r))))" . "barrier")
;; a continuation captured inside eval includes the frames outside it
("(let ((n 0)) (let ((r (eval '(call/cc (lambda (c) (cons 1 c))) (environment '(scheme base))))) (set! n (+ n 1)) (if (= n 1) ((cdr r) (cons 10 #f)) (list n (car r)))))" . "(2 10)")
;; continuations only called during their extent (escape-only catches),
;; also after re-entering a continuation captured inside one
("(call/cc (lambda (return) (for-each (lambda (x) (if (> x 2) (return x))) '(1 2 3 4)) 'none))" . "3")
("(let loop ((i 0)) (if (= i 3) (call/cc (lambda (k) (let inner ((j 0)) (if (= j 5) (k j) (inner (+ j 1)))))) (loop (+ i 1))))" . "5")
("(let ((k #f) (n 0)) (let ((r (call/cc (lambda (return) (for-each (lambda (x) (call/cc (lambda (c) (if (= x 2) (set! k c)))) (if (= x 3) (return (list 'early x)))) '(1 2 3 4)) 'done)))) (set! n (+ n 1)) (if (< n 3) (k #f) (list n r))))" . "(3 (early 3))")
("(let () (define (addc x y k) (if (zero? y) (k x) (addc (+ x 1) (- y 1) k))) (define (fibc x c) (if (zero? x) (c 0) (if (zero? (- x 1)) (c 1) (addc (call/cc (lambda (c) (fibc (- x 1) c))) (call/cc (lambda (c) (fibc (- x 2) c))) c)))) (fibc 15 (lambda (n) n)))" . "610")
;; an assigned letrec-bound variable in a procedure with sites is boxed
("(let () (define (g h) (letrec ((x 1) (bump (lambda () (set! x (+ x 1)) x))) (h) (bump) (bump))) (g (lambda () 0)))" . "3")
;; a loop calling an unknown procedure, re-entered mid-loop (its tail
;; calls to itself are jumps)
("(let () (define k #f) (define n 0) (define (count-up i stop f acc) (if (= i stop) (reverse acc) (count-up (+ i 1) stop f (cons (f i) acc)))) (define r (count-up 0 5 (lambda (i) (if (= i 2) (call/cc (lambda (c) (set! k c) i)) i)) '())) (set! n (+ n 1)) (if (< n 3) (k (* n 100)) (list n r)))" . "(3 (0 1 200 3 4))")
;; a generator walking a tree: resumed from different depths, so captures
;; share frames promoted by earlier ones
;; re-entering within a dynamic-wind runs neither its after nor its before
("(let ((acc '()) (k #f) (n 0)) (dynamic-wind (lambda () (set! acc (cons 'in acc))) (lambda () (call/cc (lambda (c) (set! k c))) (set! n (+ n 1)) (if (< n 3) (k #f))) (lambda () (set! acc (cons 'out acc)))) (list n (reverse acc)))" . "(3 (in out))")
;; ... and runs only the before of the one it enters
("(let ((acc '()) (k #f) (n 0)) (dynamic-wind (lambda () (set! acc (cons 'a acc))) (lambda () (dynamic-wind (lambda () (set! acc (cons 'b acc))) (lambda () (call/cc (lambda (c) (set! k c)))) (lambda () (set! acc (cons 'c acc)))) (set! n (+ n 1)) (if (< n 2) (k #f))) (lambda () (set! acc (cons 'd acc)))) (reverse acc))" . "(a b c b c d)")
;; parameterize is re-established on re-entry
("(let ((p (make-parameter 1)) (k #f) (log '())) (parameterize ((p 2)) (call/cc (lambda (c) (set! k c))) (set! log (cons (p) log))) (set! log (cons (p) log)) (if (< (length log) 4) (k #f) (reverse log)))" . "(2 1 2 1)")
;; guard re-raises in the dynamic environment of the raise
("(let ((v '())) (guard (e ((eq? e 5) (list 'five (reverse v)))) (guard (e ((eq? e 6) 'six)) (dynamic-wind (lambda () (set! v (cons 'in v))) (lambda () (raise 5)) (lambda () (set! v (cons 'out v)))))))" . "(five (in out in out))")
;; a known procedure calling an unknown one: its calls are sites
("(let () (define (twice f) (+ (f) (f))) (define k #f) (define n 0) (define r (twice (lambda () (call/cc (lambda (c) (if (not k) (set! k c)) 1))))) (set! n (+ n 1)) (if (< n 3) (k 10) (list n r)))" . "(3 11)")
;; mutually recursive known procedures, one of which captures
("(let () (define k #f) (define (a n) (if (= n 0) (call/cc (lambda (c) (set! k c) 0)) (+ 1 (b (- n 1))))) (define (b n) (+ 1 (a n))) (define count 0) (define r (a 2)) (set! count (+ count 1)) (if (< count 2) (k 100) (list count r)))" . "(2 104)")
;; a procedure assigned after its definition isn't known
("(let () (define (f) 1) (define k (begin (set! f (lambda () (call/cc (lambda (c) (set! k c) 1)))) #f)) (define n 0) (define r (+ 1 (f))) (set! n (+ n 1)) (if (< n 2) (k 5) (list n r)))" . "(2 6)")
("(let () (define (walk tree yield) (cond ((null? tree) #f) ((pair? tree) (walk (car tree) yield) (walk (cdr tree) yield)) (else (yield tree)))) (define (make-gen tree) (define return #f) (define resume #f) (define (yield v) (call/cc (lambda (r) (set! resume r) (return v)))) (lambda () (call/cc (lambda (ret) (set! return ret) (if resume (resume #f) (begin (walk tree yield) (return 'done))))))) (let ((g (make-gen '((1 2) (3 (4 5)) 6)))) (let loop ((acc '())) (let ((v (g))) (if (eq? v 'done) (reverse acc) (loop (cons v acc)))))))" . "(1 2 3 4 5 6)")
;; a continuation captured in a handler, re-entered after an escape from
;; it, raises again there (the handler frame kept its handlers)
("(let ((c1 #f) (n 0)) (let ((r (call/cc (lambda (out) (with-exception-handler (lambda (obj) (call/cc (lambda (c) (set! c1 c) (out (list 'aborted obj))))) (lambda () (let* ((a (raise-continuable 'one)) (b (raise-continuable 'two))) (list a b)))))))) (set! n (+ n 1)) (if (< n 4) (c1 n) (list n r))))" . "(4 (1 3))")
;; call-with-values calls its consumer in tail position (R7RS 3.5), also
;; where the producer may capture: a loop that goes around through the
;; consumer runs in constant stack (Racket's FOR is one)
("(let* ((v (vector 0 (lambda (x) (+ x 1)))) (f (lambda () (vector-set! v 0 ((vector-ref v 1) (vector-ref v 0)))))) (let loop ((i 0)) (if (< i 5000000) (call-with-values (lambda () (f) (values)) (lambda () (loop (+ i 1)))) (vector-ref v 0))))" . "5000000")
("(let ((k #f) (n 0)) (let ((r (call-with-values (lambda () (values (call/cc (lambda (c) (set! k c) 1)) 2)) (lambda (a b) (call-with-values (lambda () (values (* 10 a) (call/cc (lambda (c) (c b))))) list))))) (set! n (+ n 1)) (if (< n 3) (k (+ n 5)) (list n r))))" . "(3 (70 2))")
;; closures over a machine's variables, made before and after a site, the site re-entered
("(let ((k #f) (n 0) (fs '())) (define (f a b) (let* ((before (lambda () (list 'before a b))) (c (call/cc (lambda (q) (set! k q) 1))) (after (lambda () (list 'after a b c)))) (set! fs (cons (list (before) (after)) fs)) (+ a b c))) (let ((r (f 10 20))) (set! n (+ n 1)) (if (< n 3) (k (* n 100)) (list r (reverse fs)))))" . "(230 (((before 10 20) (after 10 20 1)) ((before 10 20) (after 10 20 100)) ((before 10 20) (after 10 20 200))))")
;; a captured variable only used before a site, in a loop that jumps back to its start
("(let ((g (let ((n 0)) (lambda () (set! n (+ n 1)) n)))) (let loop ((acc '())) (let ((v (g))) (if (> v 5) (reverse acc) (loop (cons v acc))))))" . "(1 2 3 4 5)")
;; closures of closures, each level with sites, resumed
("(let ((ks '()) (n 0)) (define (id x) (call/cc (lambda (k) (if (< (length ks) 3) (set! ks (cons (cons x k) ks))) x))) (define (mk a) (let ((b (id (+ a 1)))) (lambda (c) (let ((d (id (+ b c)))) (lambda (e) (list a b c d (id e))))))) (let ((r (((mk 1) 10) 100))) (set! n (+ n 1)) (if (null? ks) (list n r) (let ((k (cdar ks)) (x (caar ks))) (set! ks (cdr ks)) (if (< n 8) (k (* x 2)) (list n r))))))" . "(8 (1 4 10 28 200))")
;; more variables than a machine takes as parameters, and than a stack site holds
("(let ((f (lambda (a b c d e g h i j k) (lambda (p) (let* ((x (p a)) (y (p b))) (list x y (p c) (p d) (p e) (p g) (p h) (p i) (p j) (p k))))))) ((f 1 2 3 4 5 6 7 8 9 10) (lambda (x) (* x x))))" . "(1 4 9 16 25 36 49 64 81 100)")
("(let ((f (lambda (a b c d e g h) (lambda (p q r s t u v w) (let* ((x (p a)) (y (p b))) (list x y (p c) (p d) (p e) (p g) (p h) q r s t u v w)))))) ((f 1 2 3 4 5 6 7) (lambda (x) (* x x)) 'q 'r 's 't 'u 'v 'w))" . "(1 4 9 16 25 36 49 q r s t u v w)")
;; an assigned variable shared by closures and a re-entered frame
("(let ((k #f) (n 0)) (define (counter p) (let* ((c 0) (inc (lambda () (set! c (+ c 1)) c))) (inc) (p) (inc) (list c (inc)))) (let ((r (counter (lambda () (call/cc (lambda (q) (set! k q) 0)))))) (set! n (+ n 1)) (if (< n 3) (k 0) r)))" . "(6 7)")
;; a letrec's procedures in a machine, over its variables
("(let ((k #f) (n 0)) (define (f p a) (let ((b (p a))) (define (even? i) (if (= i 0) (list 'even a b) (odd? (- i 1)))) (define (odd? i) (if (= i 0) (list 'odd a b) (even? (- i 1)))) (let ((c (p b))) (list (even? c) (lambda () (odd? c)))))) (let* ((r (f (lambda (x) (call/cc (lambda (q) (if (not k) (set! k q)) (+ x 1)))) 3)) (v ((cadr r)))) (set! n (+ n 1)) (if (< n 3) (k (+ n 6)) (list (car r) v))))" . "((odd 3 8) (even 3 8))")
;; lazy streams, resumed in the middle
("(let () (define (from n) (cons n (lambda () (from (+ n 1))))) (define (without p s) (if (= (remainder (car s) p) 0) (without p ((cdr s))) (cons (car s) (lambda () (without p ((cdr s))))))) (let sieve ((left 20) (s (from 2)) (sum 0)) (let ((p (car s))) (if (= left 1) (list p (+ sum p)) (sieve (- left 1) (without p ((cdr s))) (+ sum p))))))" . "(71 639)")
;; arithmetic procedures passed as values: none to five arguments
("(map (lambda (f) (list (f 7) (f 7 2) (f 7 2.5) (f 7 2 3) (f 1/2 2 3 4 5) (f 4611686018427387904 4611686018427387904))) (list + - * max min))" . "((7 9 9.5 12 29/2 9223372036854775808) (-7 5 4.5 2 -27/2 0) (7 14 17.5 42 60 21267647932558653966460912964485513216) (7 7 7.0 7 5 4611686018427387904) (7 2 2.5 2 1/2 4611686018427387904))")
("(list (apply + '()) (apply * '()) (apply max '(1 2 3.0)) (apply min '(3 2.0 1)) (apply + 1 2 '(3 4)) (let ((f (car (list -)))) (f -5)))" . "(0 1 3.0 1.0 10 5)")
;; frames that wait while what's inside them goes on, captured again there:
;; plain ones, call-with-values' consumers, afters and escapes among them
("(let ((k #f) (k2 #f) (n 0) (log '())) (define (note x) (set! log (cons x log)) x) (define (inner) (call/cc (lambda (q) (if (not k) (set! k q)) 1))) (define (mid) (+ 10 (let ((x (inner))) (+ x (call/cc (lambda (q) (set! k2 q) 100)))))) (define (outer) (* 2 (+ 1 (mid)))) (let ((r (outer))) (note r) (set! n (+ n 1)) (cond ((= n 1) (k 2)) ((= n 2) (k2 200)) ((= n 3) (k 3)) ((= n 4) (k2 300)) (else (reverse log)))))" . "(224 226 426 228 628)")
("(let ((k #f) (n 0) (log '())) (define (two) (call/cc (lambda (q) (set! k q) (values 1 2)))) (define (f) (call-with-values two (lambda (a b) (call-with-values (lambda () (dynamic-wind (lambda () (set! log (cons 'in log))) (lambda () (call/cc (lambda (q) (if (= n 1) (set! k q)) (values b a)))) (lambda () (set! log (cons 'out log))))) (lambda (c d) (list a b c d)))))) (let ((r (f))) (set! log (cons r log)) (set! n (+ n 1)) (if (< n 4) (k n 'x) (reverse log))))" . "(in out (1 2 2 1) in out (1 x x 1) in out (1 x 2 x) in out (1 x 3 x))")
("(let ((q '()) (count 0)) (define (enq! k) (set! q (append q (list k)))) (define (next) (let ((k (car q))) (set! q (cdr q)) (k #f))) (define (yield) (call/cc (lambda (k) (enq! k) (next)))) (define (worker i n) (if (> n 0) (begin (yield) (set! count (+ count i)) (+ 1 (worker i (- n 1)))) 0)) (define log '()) (call/cc (lambda (exit) (for-each (lambda (i) (enq! (lambda (x) (set! log (cons (list i (worker i (* 3 i))) log)) (if (null? q) (exit #f) (next))))) '(1 2 3 4)) (next))) (list count (reverse log)))" . "(90 ((1 3) (2 6) (3 9) (4 12)))")
;; continuations only returned to: from a loop, a procedure's parameter,
;; two at once, one also stored or called elsewhere, or with no value
("(let ((find (lambda (p l) (call/cc (lambda (return) (let loop ((l l)) (cond ((null? l) 'none) ((p (car l)) (return (list (car l)))) (else (loop (cdr l)))))))))) (list (find even? '(1 3 4 5)) (find even? '(1 3))))" . "((4) none)")
("(let () (define (f k n) (if (= n 0) (k 'done) (+ 1 (call/cc (lambda (k2) (f k2 (- n 1))))))) (define (g k n) (if (< n 0) (k n) (g k (- n 1)))) (list (guard (e (#t 'error)) (call/cc (lambda (k) (f k 0)))) (+ 1 (call/cc (lambda (k) (g k 5)))) (call/cc (lambda (a) (+ 1 (call/cc (lambda (b) (if (car (list #t)) (a 10) (b 20)))))))))" . "(done 0 10)")
("(let () (define (f k other n) (if (= n 0) (if (car (list #t)) (k 'k) (other 'other)) (f k other (- n 1)))) (list (call/cc (lambda (a) (list (call/cc (lambda (b) (f b a 3)))))) (call/cc (lambda (a) (list (call/cc (lambda (b) (f a b 3))))))))" . "((k) k)")
("(let ((saved #f) (n 0)) (let ((x (call/cc (lambda (k) (set! saved k) (k 0))))) (set! n (+ n 1)) (if (< x 3) (saved (+ x 1)) (list x n))))" . "(3 4)")
("(let ((r '())) (call-with-values (lambda () (call/cc (lambda (k) (if (null? r) (k 1 2) (k 3))))) list))" . "(1 2)")
("(call-with-values (lambda () (call/cc (lambda (k) (for-each (lambda (x) (if (= x 2) (k x x))) '(1 2 3)) 0))) list)" . "(2 2)")
("(call-with-values (lambda () (call/cc (lambda (k) (for-each (lambda (x) (if (= x 2) (k))) '(1 2 3)) 0))) list)" . "()")
;; from a procedure inside, whose calls aren't all in tail position; from
;; one that calls the procedure outside again; past an after and a handler
("(let () (define (f l) (call/cc (lambda (k) (define (g l) (cond ((null? l) (k 'end)) ((pair? (car l)) (+ 1 (g (car l)))) (else (g (cdr l))))) (g l)))) (list (f '(1 2)) (f '(1 (2)))))" . "(end end)")
("(let () (define (f n) (call/cc (lambda (k) (let loop ((i n)) (cond ((= i 0) (k 0)) ((odd? i) (+ 100 (f (- i 1)))) ((= i 6) (k (+ 1 (f 5)))) (else (loop (- i 1)))))))) (list (f 4) (f 7) (f 8)))" . "(200 401 401)")
("(let ((log '())) (define (f) (call/cc (lambda (k) (dynamic-wind (lambda () (set! log (cons 'in log))) (lambda () (let loop ((i 3)) (if (= i 0) (k 'x) (loop (- i 1)))) 'no) (lambda () (set! log (cons 'out log))))))) (let ((r (f))) (list r log)))" . "(x (out in))")
("(let () (define (f p) (call/cc (lambda (k) (define (a n) (if (= n 0) (k 'a) (b (- n 1)))) (define (b n) (if (= n 0) (k 'b) (a (- n 1)))) (if (p) (a 3) (list (b 4)))))) (list (f (lambda () #t)) (f (lambda () #f))))" . "(b b)")
;; an escape's catch is there again when what's inside it is re-entered
("(let ((resume #f) (log '())) (let ((v (call/cc (lambda (k) (for-each (lambda (x) (call/cc (lambda (r) (if (= x 2) (set! resume r)))) (if (= x 3) (k (length log)))) '(1 2 3)) 'end)))) (set! log (cons v log)) (if (< (length log) 3) (resume #f) log)))" . "(2 1 0)")
("(let ((k2 #f)) (guard (e (#t 'gone)) (call/cc (lambda (k) (set! k2 (lambda () (k 1))) 0)) (call/cc (lambda (k) (for-each (lambda (x) (k x)) '(7)) 0))))" . "7")
;; thirty sites in one body compile in linear time
("(let ((g (car (list (lambda (m) m)))) (s 0)) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) (set! s (+ s (g 1))) s)" . "30")
))

;; a program big enough to be evaluated as many top-level forms: a
;; continuation re-entered in one goes on to the rest
(setq *tests*
      (append *tests*
	      (list (cons (format nil "(import (scheme base)) (define (f) (call/cc (lambda (return) (lambda () (return (lambda () 'escaped)))))) (define (g) (let ((thunk (f))) (thunk))) (define count 0) (define r (g)) ~{~A ~}(list r count)"
				  (loop repeat 1000 collect "(set! count (+ count 1))"))
			  "(escaped 1000)"))))

;; a body of so many sites that it's compiled in chunks, which take a
;; procedure it defines as a parameter of the same name
(setq *tests*
      (append *tests*
	      (list (cons (format nil "(let ((g (car (list (lambda (p x y) (p x y))))) (h (car (list (lambda (t) (t)))))) (define (go s) (define (f a b) (+ a b)) (define (k) (+ (g f s 0) (h (lambda () (f s 1))))) ~{~A ~}(list s (k) (h (lambda () (g f s s))))) (go 0))"
				  (loop repeat 100 collect "(set! s (+ s (g f 1 2)))"))
			  "(300 601 600)"))))

;; a body of definitions that call unknown procedures, whose variables are
;; all saved at each call, isn't left one form
(setq *tests*
      (append *tests*
	      (list (cons (format nil "(define-library (grown) (export total) (import (scheme base)) (begin (define g (car (list (lambda (p) (p))))) (define k #f) (define n 0) ~{~A ~}(define total (list n v0 v1 (length (list ~{~A ~}))))))  (import (grown)) total"
				  (cons "(define v0 (call/cc (lambda (q) (set! k q) 0)))"
					(loop for i from 1 to 120
					      collect (format nil "(define v~D (g (lambda () (list v~D v0 ~D))))" i (1- i) i)
					      when (= i 60) collect "(set! n (+ n 1)) (if (< n 3) (k n))"))
				  (loop for i to 120 collect (format nil "v~D" i)))
			  "(3 2 (2 2 1) 121)"))))

;;; Loops of tail calls: of procedures not known where they're called,
;;; which a Lisp without proper tail calls would keep a frame for each of
;;; (src/continuations.lisp), and recursion as deep through such calls.
(setq *tests*
      (append *tests*
	      '(("(begin (define tail-v (vector #f #f)) (vector-set! tail-v 0 (lambda (n) (if (= n 0) 'even ((vector-ref tail-v 1) (- n 1))))) (vector-set! tail-v 1 (lambda (n) (if (= n 0) 'odd ((vector-ref tail-v 0) (- n 1))))) ((vector-ref tail-v 0) 100001))" . "odd")
		("(begin (define (tail-even? n) (if (= n 0) #t (tail-odd? (- n 1)))) (define (tail-odd? n) (if (= n 0) #f (tail-even? (- n 1)))) (tail-even? 100000))" . "#t")
		("(let () (define (e n) (if (= n 0) 'e (o (- n 1)))) (define (o n) (if (= n 0) 'o (e (- n 1)))) (list (e 100000) (o 100001) (map e '(1 2))))" . "(e e (o e))")
		("(let () (define (len l k) (if (null? l) (k 0) (len (cdr l) (lambda (n) (k (+ n 1)))))) (len (vector->list (make-vector 100000 'x)) (lambda (n) n)))" . "100000")
		("(let () (define (f n) (if (= n 0) 'done (call-with-values (lambda () (values n 1)) (lambda (a b) (f (- a b)))))) (f 100000))" . "done")
		("(let () (define (f n . more) (if (= n 0) more (apply f (- n 1) more))) (f 100000 1 2))" . "(1 2)")
		("(let* ((log '()) (note (lambda (x) (set! log (cons x log)))) (r (dynamic-wind (lambda () (note 'in)) (lambda () ((vector-ref tail-v 0) 100000)) (lambda () (note 'out))))) (list r (reverse log)))" . "(even (in out))")
		("(let ((p (make-parameter 1))) (parameterize ((p 2)) (let ((r ((vector-ref tail-v 0) 100000))) (list r (p)))))" . "(even 2)")
		("(guard (e (#t (list 'caught e))) (let ((f (vector #f))) (vector-set! f 0 (lambda (n) (if (= n 0) (raise 'boom) ((vector-ref f 0) (- n 1))))) ((vector-ref f 0) 100000)))" . "(caught boom)")
		("(map (lambda (x) ((vector-ref tail-v 0) (+ 50000 x))) '(1 2 3))" . "(odd even odd)")
		("(call-with-values (lambda () (let ((f (vector #f))) (vector-set! f 0 (lambda (n) (if (= n 0) (values 1 2 3) ((vector-ref f 0) (- n 1))))) ((vector-ref f 0) 50000))) list)" . "(1 2 3)")
		("(let ((f (vector #f))) (vector-set! f 0 (lambda (n) (if (= n 0) 0 (+ 1 ((vector-ref f 0) (- n 1)))))) ((vector-ref f 0) 5000))" . "5000")
		("(member 2 '(1 2 3) (lambda (a b) (eq? 'even ((vector-ref tail-v 0) (if (= a b) 2000 2001)))))" . "(2 3)"))))

(let ((pass 0) (stretched '()))
  (flet ((run (tests)
	   (dolist (tc tests)
	     (let ((got (handler-case (r7rs:write-to-string (r7rs:eval (car tc)))
			  (error (e) (format nil "ERROR: ~A" (remove #\Newline (princ-to-string e)))))))
	       (cond ((string= got (cdr tc))
		      (incf pass)
		      (when *verbose* (format t "ok   ~A~%" (car tc))))
		     (t (format t "FAIL ~A~%  expected ~A~%  got      ~A~%" (car tc) (cdr tc) got)))))))
    (run *tests*)
    ;; the same, on any Lisp, with the stack emptied at every third call
    ;; that a loop could go round by
    (qsx::tail-calls-counted-p)
    (let ((stretch qsx::*tail-call-stretch*))
      (unwind-protect
	   (progn (setq qsx::*tail-call-stretch* 3)
		  (run (setq stretched *tests*)))
	(setq qsx::*tail-call-stretch* stretch))))
  ;; A procedure's code for resuming its frames is compiled when one is
  ;; first resumed, and once (*LAZY-RESUMPTION*, src/continuations.lisp):
  ;; in a closure, one that calls a procedure around it, and one that binds
  ;; a variable something else assigns.
  (let ((count 0) (checks 0))
    (flet ((machines (form)
	     ;; the lazy machines whose copies FORM's evaluation compiles
	     (let ((before count)) (r7rs:eval form) (- count before)))
	   (check (what expected got)
	     (incf checks)
	     (if (equal expected got)
		 (incf pass)
		 (format t "FAIL ~A~%  expected ~A~%  got      ~A~%" what expected got))))
      (let ((original #'qsx::force-machine) (lazy qsx::*lazy-resumption*)
	    (qsx::*tail-call-stretch* nil)) ; emptying the stack resumes frames too
	(setf (symbol-function 'qsx::force-machine)
	      (lambda (m) (incf count) (funcall original m)))
	(unwind-protect
	     (progn
	       (setq qsx::*lazy-resumption* t)
	       (r7rs:eval "(define lazy-k #f)")
	       (r7rs:eval "(define (lazy-grab x) (call/cc (lambda (c) (set! lazy-k c) x)))")
	       (r7rs:eval "(define (lazy-make a) (define (twice x) (let ((y (lazy-grab x))) (+ y y))) (lambda (b) (let ((r (twice b))) (list a b r (twice (+ r 1))))))")
	       (r7rs:eval "(define lazy-n 0)")
	       (check "a call that captures compiles no copy" 0 (machines "(define lazy-r ((lazy-make 'a) 1))"))
	       ;; the form's own machine, and the closure's (twice is in line)
	       (check "a resumption compiles those of its frames" 2
		      (machines "(let ((r ((lazy-make 'a) 2))) (set! lazy-r (cons r lazy-r)) (if (< lazy-n 2) (begin (set! lazy-n (+ lazy-n 1)) (lazy-k (* 10 lazy-n)))))"))
	       (check "the values" "((a 2 4 40) (a 2 4 20) (a 2 4 10) a 1 2 6)"
		      (r7rs:write-to-string (r7rs:eval "lazy-r")))
	       (check "again: the new form's own, not the closure's" 1
		      (machines "(begin (set! lazy-n 0) (let ((r ((lazy-make 'a) 2))) (set! lazy-r r) (if (< lazy-n 1) (begin (set! lazy-n 1) (lazy-k 5)))))")))
	  (setf (symbol-function 'qsx::force-machine) original
		qsx::*lazy-resumption* lazy)))
      ;; A top-level procedure is compiled when it's first called
      ;; (*LAZY-PROCEDURES*, src/psyntax.lisp), and is the same object
      ;; before and after.
      #+(or sbcl ccl abcl)
      (let ((lazy qsx::*lazy-procedures*))
	(unwind-protect
	     (labels ((run (source) (r7rs:write-to-string (r7rs:eval source)))
		      (waiting (name) (not (qs::pending-compiled (r7rs:eval name))))
		      (failure (source) (handler-case (run source) (error () :error))))
	       (setq qsx::*lazy-procedures* t)
	       (r7rs:eval "(define (late-fact n) (if (= n 0) 1 (* n (late-fact (- n 1)))))")
	       (r7rs:eval "(define late-same late-fact)")
	       (check "a definition isn't compiled" t (waiting "late-fact"))
	       (check "it's a procedure" "#t" (run "(procedure? late-fact)"))
	       (check "it's still not compiled" t (waiting "late-fact"))
	       (check "its first call" "120" (run "(late-fact 5)"))
	       (check "compiles it" nil (waiting "late-same"))
	       (check "it's the same procedure" "#t" (run "(and (eq? late-same late-fact) (eqv? late-same late-fact) (= (late-same 4) 24))"))
	       (check "calls of its variables go straight to the code" t
		      (let ((p (r7rs:eval "late-fact")))
			(and (qs::pending-symbols p)
			     (every (lambda (s) (eq (symbol-function s) (qs::pending-compiled p)))
				    (qs::pending-symbols p)))))
	       ;; the variable is another's by the time the old one is called
	       (r7rs:eval "(define (late-count l) (if (null? l) 0 (+ 1 (late-count (cdr l)))))")
	       (r7rs:eval "(define late-old late-count)")
	       (r7rs:eval "(define (late-count l) 'new)")
	       (check "a redefinition before the first call" "(new 0)" (run "(call-with-current-continuation (lambda (k) (list (late-count '()) (late-old '()))))"))
	       (r7rs:eval "(set! late-count (lambda (l) 100))")
	       (check "an old procedure calls the new one" "101" (run "(late-old '(1 2))"))
	       (check "passed as an argument" "(1 2 6)" (run "(map late-same '(1 2 3))"))
	       (check "a wrong argument count, first" :error (failure "(begin (define (late-one x) x) (late-one))"))
	       (check "and then a right one" "7" (run "(late-one 7)"))
	       (r7rs:eval "(define late-k #f)")
	       (r7rs:eval "(define late-n 0)")
	       (r7rs:eval "(define (late-grab x) (+ x (call/cc (lambda (k) (set! late-k k) 1))))")
	       (check "a continuation captured in the first call" "(4 22)"
		      (run "(let ((r '())) (let ((v (late-grab 2))) (set! r (cons v r)) (if (< late-n 1) (begin (set! late-n 1) (late-k 20)) (map (lambda (x) (if (= x 3) 4 x)) (reverse r)))))"))
	       (r7rs:eval "(define-library (late lib) (export late-f late-g) (import (scheme base)) (begin (define (late-f x) (if (= x 0) '() (cons (late-g x) (late-f (- x 1))))) (define (late-g x) (* x x))))")
	       (r7rs:eval "(import (late lib))")
	       (check "a library's" "((9 4 1) (1 4))" (run "(list (late-f 3) (map late-g '(1 2)))")))
	  (setq qsx::*lazy-procedures* lazy))))
    (format t "~&Continuations: ~D of ~D tests passed.~%" pass (+ checks (length *tests*) (length stretched)))))
