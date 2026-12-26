;;; r7rs-swank, the server SLIME (Emacs's Lisp mode) talks to: a session of
;;; 18 requests, as Emacs sends them, 200 times, without the socket.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
	  (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules (swank-session))

(define n 0)
(define (rex form)
  (set! n (+ n 1))
  (list ':emacs-rex form "(guile-user)" ':repl-thread n))
(define forms
  (map rex
       '((swank:connection-info)
	 (swank:swank-require '(swank-repl swank-arglists))
	 (swank-repl:create-repl nil :coding-system "utf-8-unix")
	 (swank-repl:listener-eval "(define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))")
	 (swank-repl:listener-eval "(fact 20)")
	 (swank-repl:listener-eval "(display \"hi\") (list 1 'a \"s\" #\\c 1.5)")
	 (swank:interactive-eval "(+ 1 2)")
	 (swank:simple-completions "string-prefix-length-" "(guile-user)")
	 (swank:completions "vector-f" "(guile-user)")
	 (swank:operator-arglist "map" "(guile-user)")
	 (swank:operator-arglist "fact" "(guile-user)")
	 (swank:describe-symbol "car")
	 (swank:init-inspector "(list 1 2 (vector 3 4) \"five\")")
	 (swank:inspect-nth-part 2)
	 (swank:inspector-pop)
	 (swank:init-inspector "12345")
	 (swank:compile-string-for-emacs "(define x 10)" "b" '() nil nil)
	 (swank-repl:listener-eval "(* x 2)"))))

(mark! 'load)
(do ((i 1 (+ i 1))) ((= i 200)) (run-session forms))
(display (run-session forms))
(newline)
(mark! 'run)
