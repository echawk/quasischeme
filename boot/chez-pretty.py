#!/usr/bin/env python3
"""Make src/chez/pretty.scm from Chez Scheme's own pretty printer
(s/pretty.ss), at the commit the mats come from
(vendor/chez-mats/README.md).

Usage: python3 boot/chez-pretty.py [OUTPUT]   (default src/chez/pretty.scm)
It fetches the file from GitHub."""
import re, sys, urllib.request
COMMIT = "e3b13636"
url = "https://raw.githubusercontent.com/cisco/ChezScheme/%s/s/pretty.ss" % COMMIT
text = urllib.request.urlopen(url).read().decode("utf-8")
out = sys.argv[1] if len(sys.argv) > 1 else "src/chez/pretty.scm"

def between(start, end):
    i = text.index(start)
    return text[i:text.index(end, i)]

def replace(s, old, new, count=1):
    assert s.count(old) == count, (old, s.count(old))
    return s.replace(old, new)

def adapt(s):
    s = re.sub(r"#'([a-z][-a-z*?]*)", r"\1", s)     # pattern variables of data
    s = s.replace("syntax-case", "fmt-case").replace("$oops", "assertion-violationf")
    return s.replace("(1+ ", "(add1 ").replace("(1- ", "(sub1 ")

parameters = adapt(between("(define pretty-line-length", "(define pretty-print)")).replace(
    "$make-thread-parameter", "make-parameter")
grammar = between(";;; supported formats:", "(define (tab? x)")
formats = adapt(between("(define (tab? x)", "(define-syntax decr"))
macros = between("(define-syntax decr", "(define-record-type prty")
parens = between("(define lparen", "(define check-line-maximum")
printer = adapt(between("(define check-line-maximum", "(set! pretty-print"))
# a black hole of letrec's; it is no object here
printer = replace(printer, """      [(eq? x '#0=#0#)
       (if (limit? lev)
           (make-prty 'x 3 "...")
           (mk-prty x (decr lev) len 'x))]
""", "")
printer = replace(printer, """       ($write-pretty-quick x lev len graph-env pretty-string-output-port)
       (let ([s (get-output-string pretty-string-output-port)])
""", """       (let ([s (written x lev)])
""")
keywords = between("(pretty-format 'alias", "(record-writer (type-descriptor prty)")

HEAD = """;;; -*- Mode: Scheme -*-
;;;; (chezscheme): pretty-print, pretty-format and their parameters --
;;;; Chez Scheme's own, s/pretty.ss at cisco/ChezScheme %s.
;;;;
;;;; Copyright 1984-2017 Cisco Systems, Inc.  Licensed under the Apache
;;;; License, Version 2.0 (vendor/chez-mats/LICENSE).
;;;;
;;;; Made by boot/chez-pretty.py from that file; the changes: its formats
;;;; are data, matched by fmt-case (Chez's syntax-case takes data); the
;;;; state of one printing is pretty-datum's variables, not a thread's;
;;;; $write-pretty-quick is written, $make-graph-env and
;;;; $last-new-vector-element (s/print.ss) are written anew; formats are
;;;; kept in a table, not as properties; $oops is assertion-violationf.

""" % COMMIT

SHIMS = """;; (fmt-case datum (literal ...) [pattern fender body] ...): syntax-case
;; on data.  A pattern is (), a literal, _, a variable or a pair of them.
(define-syntax fmt-case
  (syntax-rules ()
    [(_ e lits clause ...) (let ([v e]) (fmt-clauses v lits clause ...))]))
(define-syntax fmt-clauses
  (syntax-rules ()
    [(_ v lits) (assertion-violation 'pretty-format "invalid format" v)]
    [(_ v lits [pat body] clause ...)
     (let ([next (lambda () (fmt-clauses v lits clause ...))])
       (fmt-match v pat lits body (next)))]
    [(_ v lits [pat fender body] clause ...)
     (let ([next (lambda () (fmt-clauses v lits clause ...))])
       (fmt-match v pat lits (if fender body (next)) (next)))]))
(define-syntax fmt-match
  (lambda (x)
    (syntax-case x ()
      [(_ v () lits yes no) #'(if (null? v) yes no)]
      [(_ v (a . d) lits yes no)
       #'(if (pair? v)
             (let ([x (car v)] [y (cdr v)])
               (fmt-match x a lits (fmt-match y d lits yes no) no))
             no)]
      [(_ v id (lit ...) yes no)
       (exists (lambda (l) (free-identifier=? l #'id)) #'(lit ...))
       #'(if (eq? v 'id) yes no)]
      [(_ v id lits yes no)
       (free-identifier=? #'id #'(... _))
       #'yes]
      [(_ v id lits yes no) #'(let ([id v]) yes)])))

"""

STATE = """;; X as write has it, LEV levels deep
(define (written x lev)
  (let ([p (open-output-string)])
    (if (and lev (record? x))
        (parameterize ([print-level lev]) (write x p))
        (write x p))
    (get-output-string p)))

(define ($last-new-vector-element vlen vref x)
  (let f ([i (fx- (vlen x) 1)])
    (if (and (fx> i 0) (eqv? (vref x i) (vref x (fx- i 1)))) (f (fx- i 1)) i)))

(define (parts x f)
  (cond
    [(pair? x) (f (car x)) (f (cdr x))]
    [(vector? x) (vector-for-each f x)]
    [(box? x) (f (unbox x))]))

;; whether X has a cycle; most are small, and have none
(define (cyclic? x)
  (define (large?)
    (call/cc
      (lambda (return)
        (let ([n 0])
          (let walk ([x x])
            (when (or (pair? x) (vector? x) (box? x))
              (set! n (fx+ n 1))
              (when (fx> n 20000) (return #t))
              (parts x walk)))
          #f))))
  (and (or (pair? x) (vector? x) (box? x))
       (large?)
       (let ([ht (make-eq-hashtable)])
         (call/cc
           (lambda (return)
             (let walk ([x x])
               (when (or (pair? x) (vector? x) (box? x))
                 (case (eq-hashtable-ref ht x #f)
                   [(open) (return #t)]
                   [(done) (void)]
                   [else
                    (eq-hashtable-set! ht x 'open)
                    (parts x walk)
                    (eq-hashtable-set! ht x 'done)])))
             #f)))))

(define ($make-graph-env who x lev len)
  (define (hashable? x)
    (or (pair? x) (and (vector? x) (fx> (vector-length x) 0)) (box? x) (string? x) (bytevector? x)
        (fxvector? x) (flvector? x) (gensym? x) (record? x)))
  (and (or (pair? x) (vector? x) (box? x) (record? x))
       (or (print-graph)
           (and (not (and lev len))
                (cyclic? x)
                (begin
                  (warningf who "cycle detected; proceeding with (print-graph #t)")
                  #t)))
       (let ([ht (make-eq-hashtable)] [count 0])
         (let find-dupls ([x x])
           (when (hashable? x)
             (case (eq-hashtable-ref ht x 'new)
               [(new) (eq-hashtable-set! ht x #f) (parts x find-dupls)]
               [(#f) (eq-hashtable-set! ht x #t) (set! count (fx+ count 1))])))
         (and (fx> count 0)
              (let ([next -1])
                (lambda (msg x)
                  (let ([a (and (hashable? x) (eq-hashtable-ref ht x #f))])
                    (cond
                      [(eq? msg 'tag?) a]
                      [(eq? a #t)
                       (set! next (fx+ next 1))
                       (eq-hashtable-set! ht x (cons 'ref next))
                       (cons 'mark next)]
                      [else a]))))))))

"""

PRINT = """;; X on port P
(define (pretty-datum x port lev len)
  (define si (pretty-standard-indent))          ; standard indent
  (define lines (pretty-maximum-lines))         ; max number of lines to print
  (define col (pretty-initial-indent))
  (define room (min (- (pretty-line-length) col) (pretty-one-line-limit)))
  (define graph-env ($make-graph-env 'pretty-print x lev len))

"""

END = """(check-line-maximum)
(pretty (mk-prty x lev len 'x) 0)
(newline port))

(define pretty-print
  (case-lambda
    [(x) (pretty-print x (current-output-port))]
    [(x p)
     (unless (and (output-port? p) (textual-port? p))
       (assertion-violationf 'pretty-print "~s is not a textual output port" p))
     (pretty-datum x p (print-level) (print-length))]))

"""

TABLE = """;; symbol -> its format
(define pretty-formats (make-eq-hashtable))
(define pretty-format
  (case-lambda
    [(key)
     (unless (symbol? key)
       (assertion-violationf 'pretty-format "~s is not a symbol" key))
     (eq-hashtable-ref pretty-formats key #f)]
    [(key fmt)
     (unless (symbol? key)
       (assertion-violationf 'pretty-format "~s is not a symbol" key))
     (unless (or (eq? fmt #f) (fmt? fmt))
       (assertion-violationf 'pretty-format "invalid format ~s" fmt))
     (if (eq? fmt #f)
         (eq-hashtable-delete! pretty-formats key)
         (eq-hashtable-set! pretty-formats key fmt))]))

"""

with open(out, "w") as f:
    f.write(HEAD + parameters + "(define pretty-procedures\n(let ()\n\n" + grammar + SHIMS
            + formats + macros + "(define-record-type prty (fields fmt len obj) (sealed #t))\n\n" + parens
            + STATE + PRINT + printer + END + TABLE + keywords + "(cons pretty-print pretty-format)))\n(define pretty-print (car pretty-procedures))\n(define pretty-format (cdr pretty-procedures))\n")
