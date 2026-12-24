;; NYACC's C99 parser: a made-up C file of 400 functions, parsed to SXML and printed
;; back as C; and its LALR generator, on a grammar of expressions.
(define t0 (get-internal-real-time))
(define (mark! what)
  (format (current-error-port) "@@ ~a ~a\n" what
          (exact->inexact (/ (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
  (set! t0 (get-internal-real-time)))
(use-modules (nyacc lang c99 parser) (nyacc lang c99 pprint) (nyacc lalr) (ice-9 format))
(mark! 'load)
(define c-text
  (string-append
   "#define MAX(a, b) ((a) > (b) ? (a) : (b))\ntypedef unsigned long word;\nstruct node { int key; struct node *next; word tag[4]; };\n"
   (string-concatenate
    (map (lambda (i)
           (format #f "static int f~a(struct node *p, int n)\n{\n  int i, sum = 0x~x;\n  for (i = 0; i < n; i++) {\n    if (p->key == i && !(i & ~a)) { sum += MAX(p->tag[i % 4], 'a' + 1); }\n    else switch (sum) { case ~a: return -1; default: sum <<= 2; break; }\n    p = p->next;\n  }\n  return n ? f~a(p, n - 1) * sum : sum;\n}\n"
                   i i i i (max 0 (- i 1))))
         (iota 400)))))
(define tree (with-input-from-string c-text (lambda () (parse-c99 #:mode 'file))))
(define printed (with-output-to-string (lambda () (pretty-print-c99 tree))))
(format #t "~a functions, ~a characters\n" (- (length tree) 4) (string-length printed))
(format #t "~a\n" (string-fold (lambda (c h) (modulo (+ (* h 31) (char->integer c)) 1000000007)) 7 printed))
(display (substring printed 0 600))
(mark! 'run)
