;; symbols with bars and braces, record-case, the characters written by number; as Chez 10.4.1
(import (chezscheme))
(define (rd s) (let ([p (open-input-string s)]) (let loop () (let ([x (guard (c [#t 'ERR]) (read p))]) (unless (eof-object? x) (write x) (display " ") (when (symbol? x) (write (symbol->string x))) (display "; ") (unless (eq? x 'ERR) (loop))))) (newline)))
(for-each rd '("|a\\x41;b|" "|\\|" "a|\\|b" "x|\\n\\\\|" "(a{b c}d)" "{ }" "{a + b}" "#{a b}" "'{" "|a b|c" "a\\|b" "[a {] }" "(a . {)" "\\x41;b|c\\d|e" "{{" "#\\{ #\\}"))
(for-each (lambda (x) (write (record-case x [(a) () 'none] [(b c) (x . y) (list x y)] [(d) r r] [else 'other])) (newline)) '((a 1 2) (b 1 2 3) (c 1) (d . 5) (e)))
(write (list (string #\x85 #\x2028 #\x2029 #\delete #\a) #\x85 #\x2028 #\x2029 #\delete '#!base-rtd)) (newline)
