#!/bin/sh
# Smoke tests for the command-line program: sh test.sh path/to/quasischeme
PS=${1:-../../bin/quasischeme}
fail=0; n=0
check() {  # check NAME EXPECTED COMMAND...
  name=$1; expected=$2; shift 2; n=$((n+1))
  got=$("$@" 2>&1)
  if [ "$got" = "$expected" ]; then :; else
    fail=$((fail+1)); printf 'FAIL %s\n  expected: %s\n  got:      %s\n' "$name" "$expected" "$got"
  fi
}
tmp=${TMPDIR:-/tmp}/quasischeme-test.$$; mkdir -p $tmp/lib/my
trap 'rm -rf $tmp' EXIT

check "r7rs -p" "6" $PS -p '(+ 1 2 3)'
check "r6rs -p" "(1 2 3)" $PS --r6rs -p '(list-sort < (list 3 1 2))'
check "r5rs folds case" "#t" $PS --r5rs -p "(eq? 'abc 'ABC)"
check "r4rs: no values" "ERR" sh -c "$PS --r4rs -p '(values 1)' >/dev/null 2>&1 && echo OK || echo ERR"
check "r3rs: the empty list is false" "2" $PS --r3rs -p "(if '() 1 2)"
check "r2rs: #!true and 1+" "(#t 5)" $PS --r2rs -p "(list #!true (1+ 4))"
check "rrs: block and aset" "5" $PS --rrs -p "(block (define x 1) (aset' x 5) x)"
check "r7rs is case-sensitive" "#f" $PS -p "(eq? 'abc 'ABC)"

# R5RS's load and eval in the interaction environment are at R5RS's
# top level, not the R7RS REPL's; a loaded definition can even shadow
# a standard procedure (as J-Bob's does)
cat > $tmp/defs5.scm <<'S'
(define s.car car)
(define (car x) (if (pair? x) (s.car x) 'NOPE))
(define (foo) 'foo)
S
cat > $tmp/load5.scm <<'S'
(load "TMP/defs5.scm")
(define xx 42)
(display (list (foo) (car 5) (eval 'xx (interaction-environment))))
S
sed -i.bak "s|TMP|$tmp|" $tmp/load5.scm
check "r5rs load and eval at R5RS's top level" "(foo nope 42)" $PS --r5rs $tmp/load5.scm

cat > $tmp/hello.scm <<'S'
(import (scheme base) (scheme write) (scheme process-context))
(display "hello ")
(display (cdr (command-line)))
(newline)
(exit 3)
S
check "r7rs program, command-line" "hello (a b)" $PS $tmp/hello.scm a b
$PS $tmp/hello.scm >/dev/null 2>&1; code=$?; n=$((n+1))
[ $code = 3 ] || { fail=$((fail+1)); echo "FAIL exit status: expected 3, got $code"; }

cat > $tmp/lib/my/lib.sld <<'S'
(define-library (my lib)
  (export twice)
  (import (scheme base))
  (begin (define (twice x) (* 2 x))))
S
cat > $tmp/uselib.scm <<'S'
(import (scheme base) (scheme write) (my lib))
(display (twice 21)) (newline)
S
check "r7rs library from -L" "42" $PS -L $tmp/lib $tmp/uselib.scm
check "QUASISCHEME_LIBRARY_PATH" "42" env QUASISCHEME_LIBRARY_PATH=/nonexistent:$tmp/lib $PS $tmp/uselib.scm
mkdir -p $tmp/proj/.akku/lib/my $tmp/proj/src && cp $tmp/lib/my/lib.sld $tmp/proj/.akku/lib/my/
check "--akku finds .akku/lib above" "42" sh -c "cd $tmp/proj/src && $PS --akku $tmp/uselib.scm"

cat > $tmp/lib/my/lib6.sls <<'S'
(library (my lib6)
  (export swap!)
  (import (rnrs))
  (define-syntax swap!
    (syntax-rules () ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp))))))
S
cat > $tmp/prog6.sps <<'S'
#!r6rs
(import (rnrs) (my lib6))
(define tmp 1) (define other 2)
(swap! tmp other)
(display (list tmp other)) (newline)
S
check "r6rs program + library from -L" "(2 1)" $PS --r6rs -L $tmp/lib $tmp/prog6.sps

reenter="(let ((k #f) (n 0)) (let ((v (call/cc (lambda (c) (set! k c) 0)))) (set! n (+ n 1)) (if (< n 3) (k n) (list v n (+ v n)))))"
check "continuations re-enter (full, the default)" "(2 3 5)" $PS -p "$reenter"
check "--continuations=full" "(2 3 5)" $PS --continuations=full -p "$reenter"
check "--continuations=escape can't re-enter" "no" sh -c "$PS --continuations=escape -p '$reenter' >/dev/null 2>&1 && echo yes || echo no"
check "--r5rs re-enters" "3" $PS --r5rs -p "(let ((k #f) (n 0)) (call-with-current-continuation (lambda (c) (set! k c))) (set! n (+ n 1)) (if (< n 3) (k #f) n))"

mkdir -p $tmp/home
cat > $tmp/home/.sbclrc <<'S'
(defun cl-user::rc-loaded-p () 42)
S
check "the init file is loaded" "42" env HOME=$tmp/home $PS -p '(begin (import (quasischeme lisp)) ((lisp-function "rc-loaded-p" "cl-user")))'
check "--no-userinit skips it" "no" env HOME=$tmp/home sh -c "$PS --no-userinit -p '(begin (import (quasischeme lisp)) ((lisp-function \"rc-loaded-p\" \"cl-user\")))' >/dev/null 2>&1 && echo yes || echo no"
printf '(error "broken rc")\n' > $tmp/home/.sbclrc
check "an error in it is reported, and the program runs" "3" env HOME=$tmp/home sh -c "$PS -p '(+ 1 2)' 2>/dev/null"

printf '(import (scheme base) (scheme write))\n(define (twice x) (* 2 x))\n(display (twice 21))\n' > $tmp/emit.scm
check "--emit-lisp writes the Lisp, not running it" "yes" sh -c "$PS --emit-lisp $tmp/emit.scm | grep 'compiles to (r7rs' >/dev/null && echo yes"
check "--chez --emit-lisp -o" "yes" sh -c "printf '(display 1)' > $tmp/emit2.scm; $PS --chez --emit-lisp $tmp/emit2.scm -o $tmp/emit2.lisp && grep -q 'compiles to (chez' $tmp/emit2.lisp && echo yes"

check "error exit" "Error: not a pair 5" sh -c "$PS -e '(car 5)' 2>&1 | head -1"
check "repl" "3" sh -c "printf '(+ 1 2)\n,q\n' | $PS | grep -v '^Quasischeme' | tr -d '> r7s' "

check "(cl common-lisp) from Scheme" "(1 2 3)" $PS -p "(begin (import (prefix (cl common-lisp) cl:)) (cl:sort (list 3 1 2) cl:<))"
check "#:keyword arguments" "((a . 1) (b . 2))" $PS -p "(begin (import (prefix (cl common-lisp) cl:)) (cl:sort (list '(b . 2) '(a . 1)) cl:< #:key cl:cdr))"
check "-l loads a Lisp system" "#t" $PS -l uiop -p "(begin (import (quasischeme lisp)) (procedure? (lisp-function \"getenv\" \"uiop\")))"

check "-V: SRFI 176" '(command "quasischeme")' sh -c "$PS -V | head -1"
check "(command-line) without a program: SRFI 193" '("")' $PS -p '(command-line)'

root=$(cd "$(dirname "$PS")/.." && pwd -P) || exit 1
relocated="$tmp/relocated [tree]"
mkdir -p "$relocated/bin" "$relocated/vendor" &&
  cp "$PS" "$relocated/bin/quasischeme" &&
  cp -R "$root/src" "$relocated/src" &&
  cp -R "$root/vendor/psyntax" "$relocated/vendor/psyntax" || exit 1
relocated=$(cd "$relocated" && pwd -P) || exit 1
cat > "$relocated/src/srfi/90001.sld" <<'S'
(define-library (srfi 90001)
  (export relocation-probe)
  (import (scheme base))
  (begin (define relocation-probe 3)))
S
relocation_expr='(begin (import (srfi 1) (srfi 90001)) (iota relocation-probe))'
check "a relocated CLI loads the copied SRFIs" '(0 1 2)' \
  env QUASISCHEME_HOME= "$relocated/bin/quasischeme" --no-userinit -p "$relocation_expr"
check "QUASISCHEME_HOME overrides the executable location" '(0 1 2)' \
  env QUASISCHEME_HOME="$relocated" "$PS" --no-userinit -p "$relocation_expr"
check "QUASISCHEME_HOME reports missing sources" \
  "quasischeme: QUASISCHEME_HOME has no src/srfi/ directory: $relocated/bin" \
  env QUASISCHEME_HOME="$relocated/bin" "$PS" -V
version_output=$(QUASISCHEME_HOME= "$relocated/bin/quasischeme" -V)
check "-V reports the relocated install directory" "(install-dir \"$relocated/\")" \
  printf '%s\n' "$(printf '%s\n' "$version_output" | grep '^[(]install-dir ')"
check "-V reports a Git build revision or unknown" "yes" \
  sh -c 'printf "%s\n" "$1" | grep -Eq "^[(]git-commit \"([0-9a-f]{40,64}|unknown)\"[)]$" && echo yes' \
  sh "$version_output"
ln "$relocated/bin/quasischeme" "$tmp/quasischeme" || exit 1
check "an isolated CLI can fall back to its build tree" '(0 1 2)' \
  env QUASISCHEME_HOME= "$tmp/quasischeme" -p '(begin (import (srfi 1)) (iota 3))'

# A cached Racket core sees the original bare argv[0]. The shell would
# have ignored the earlier non-executable PATH entry.
mkdir -p "$tmp/shadow/bin" "$tmp/shadow/src/srfi" || exit 1
printf 'non-executable shadow\n' > "$tmp/shadow/bin/quasischeme"
check "a cached relaunch ignores a non-executable PATH shadow" '(0 1 2)' \
  env QUASISCHEME_HOME= PATH="$tmp/shadow/bin:$relocated/bin:$PATH" \
  bash -c 'exec -a quasischeme "$1" --no-userinit -p "$2"' bash "$tmp/quasischeme" "$relocation_expr"

# SRFI 22: links named for the script interpreters run FILE's main
mkdir -p $tmp/ib
for i in scheme-r5rs scheme-r6rs scheme-r7rs; do ln -s "$(cd "$(dirname "$PS")" && pwd)/$(basename "$PS")" $tmp/ib/$i; done
printf '#! /usr/bin/env scheme-r5rs\n(define (main args) (display args) 3)\n' > $tmp/s5
printf '#! /usr/bin/env scheme-r6rs\n(import (rnrs))\n(define (main args) (display (cdr args)) 0)\n' > $tmp/s6
printf '#! /usr/bin/env scheme-r7rs\n(import (scheme base))\n(define (main args) "no")\n' > $tmp/s7
check "SRFI 22: scheme-r5rs" "($tmp/s5 a b) 3" sh -c "$tmp/ib/scheme-r5rs $tmp/s5 a b; echo ' '\$?"
check "SRFI 22: scheme-r6rs" "(x) 0" sh -c "$tmp/ib/scheme-r6rs $tmp/s6 x; echo ' '\$?"
check "SRFI 22: main's value isn't a status" "70" sh -c "$tmp/ib/scheme-r7rs $tmp/s7 2>/dev/null; echo \$?"

# SRFI 138: compile-r7rs writes an executable
ln -s "$(cd "$(dirname "$PS")" && pwd)/$(basename "$PS")" $tmp/ib/compile-r7rs
printf '(import (scheme base) (scheme write) (my lib))\n(cond-expand (shout (display (twice 21))))\n' > $tmp/c.scm
check "SRFI 138: compile-r7rs" "42" sh -c "$tmp/ib/compile-r7rs -A $tmp/lib -D shout -o $tmp/c $tmp/c.scm >/dev/null && $tmp/c"

# --compile: an executable in each mode, run from another directory with
# no source, no cache and no home directory; it takes its own arguments,
# exits with the program's status, and reports errors as the run does
mkdir -p $tmp/exe $tmp/exe/nowhere
printf '(import (scheme base) (scheme write) (scheme process-context) (my lib))\n(write (cdr (command-line))) (display (twice 21)) (newline)\n(exit 3)\n' > $tmp/exe/p7.scm
printf '#!r6rs\n(import (rnrs) (rnrs programs))\n(write (cdr (command-line))) (newline)\n(exit 4)\n' > $tmp/exe/p6.sps
printf "(define (f n) (if (= n 0) 1 (* n (f (- n 1)))))\n(write (list (f 20) 'ABC)) (newline)\n(car 5)\n" > $tmp/exe/p5.scm
printf '(import (chezscheme))\n(printf "~a ~a\\n" (cdr (command-line)) (fx+ 1 2))\n(exit 5)\n' > $tmp/exe/pc.ss
printf '(use-modules (ice-9 format))\n(format #t "~a~%%" (cdr (program-arguments)))\n(exit 6)\n' > $tmp/exe/pg.scm
printf '#lang racket/base\n(write (current-command-line-arguments)) (newline)\n(exit 7)\n' > $tmp/exe/pr.rkt
exe_check() {  # exe_check NAME EXPECTED-OUTPUT EXPECTED-STATUS SOURCE MODE-FLAG...
  name=$1; want=$2; wantcode=$3; src=$4; shift 4; n=$((n+1))
  out=$tmp/exe/${src%.*}.out
  # (the mode flag last: after --chez, --guile or --racket come that language's own options)
  if ! $PS -L $tmp/lib --compile $tmp/exe/$src -o $out "$@" >$tmp/exe/build.log 2>&1; then
    fail=$((fail+1)); printf 'FAIL %s: did not build\n  %s\n' "$name" "$(tail -3 $tmp/exe/build.log)"; return
  fi
  mv $tmp/exe/$src $tmp/exe/$src.moved
  got=$(cd $tmp/exe/nowhere && HOME=$tmp/exe/nowhere QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/exe/nowhere/cache $out a "b c" --help 2>&1); code=$?
  mv $tmp/exe/$src.moved $tmp/exe/$src
  if [ "$got" != "$want" ] || [ $code != $wantcode ]; then
    fail=$((fail+1)); printf 'FAIL %s\n  expected: %s (status %s)\n  got:      %s (status %s)\n' "$name" "$want" "$wantcode" "$got" "$code"
  fi
}
exe_check "--compile r7rs" '("a" "b c" "--help")42' 3 p7.scm
exe_check "--compile r6rs" '("a" "b c" "--help")' 4 p6.sps --r6rs
exe_check "--compile r5rs: error status" "(2432902008176640000 abc)
Error: not a pair 5" 70 p5.scm --r5rs
exe_check "--compile r3rs" "(2432902008176640000 abc)
Error: not a pair 5" 70 p5.scm --r3rs
exe_check "--compile chez" '(a b c --help) 3' 5 pc.ss --chez
if $PS --guile -c '(+ 1 2)' >/dev/null 2>&1; then
  check "guile: arithmetic" "$(cat ../../tests/guile-numbers/arithmetic.out)" $PS --guile ../../tests/guile-numbers/arithmetic.scm
  check "guile: read" "$(cat ../../tests/guile-read/read.out)" $PS --guile ../../tests/guile-read/read.scm
  check "guile: strings" "$(cat ../../tests/guile-read/strings.out)" $PS --guile ../../tests/guile-read/strings.scm
  exe_check "--compile guile" '(a b c --help)' 6 pg.scm --guile
  mkdir -p "$relocated/src/guile/modules/relocation" || exit 1
  printf '%s\n' '(define-module (relocation fixture) #:export (relocation-value))' \
    '(define relocation-value 42)' > "$relocated/src/guile/modules/relocation/fixture.scm"
  check "Guile loads a module from the copied installation" '42' \
    env GUILE_LOAD_PATH= QUASISCHEME_HOME= "$relocated/bin/quasischeme" --no-userinit --guile \
    -c '(use-modules (relocation fixture)) (display relocation-value)'
  check "a relocated CLI uses the copied Guile modules" "$relocated/src/guile/modules/" \
    env GUILE_LOAD_PATH= QUASISCHEME_HOME= "$relocated/bin/quasischeme" --no-userinit --guile -c '(display (car %load-path))'
fi
# Probe with the same language used by the standalone fixture.
if $PS --racket -I racket/base -e '(+ 1 2)' >/dev/null 2>&1; then
  # a subprocess's input is stdin, a file's port or a string's
  printf '#lang racket/base\n(require racket/system)\n(void (system "cat"))\n(void (parameterize ([current-input-port (open-input-file "%s")]) (system "cat")))\n(void (parameterize ([current-input-port (open-input-string "three")]) (system "cat")))\n' $tmp/one-line > $tmp/sys.rkt
  echo two > $tmp/one-line
  check "racket: system's input" "zero
two
three" sh -c "echo zero | $PS --racket $tmp/sys.rkt"
  printf '#lang racket/base\n(define b (box 1))\n(set-box! b 2)\n(define i (box-immutable 3))\n(list (unbox b) (immutable? b) (immutable? i) (equal? i (box-immutable 3)) (with-handlers ([exn:fail:contract? (lambda (e) "no")]) (set-box! i 4) "yes") (box-cas! b 2 5) (unbox b))\n' > $tmp/box.rkt
  printf '#lang racket/base\n(define (up n) (if (= n 0) 0 (+ 1 (up (- n 1)))))\n(up 4000000)\n' > $tmp/deep.rkt
  check "racket: recursion as deep as memory" "4000000" $PS --racket $tmp/deep.rkt
  check "racket: boxes" "'(2 #f #t #t \"no\" #t 5)" $PS --racket $tmp/box.rkt
  exe_check "--compile racket" '#("a" "b c" "--help")' 7 pr.rkt --racket
fi

# --precompile DIR: its libraries compiled into the cache
mkdir -p $tmp/cache
check "--precompile" "1 of 1 compiled" sh -c "QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/cache $PS --precompile $tmp/lib | grep -o '1 of 1 compiled'"
check "a precompiled library loads" "42" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/cache $PS -L $tmp/lib $tmp/uselib.scm

# Chez's command: compile-program writes a fasl, which runs as the program
ln -s "$(cd "$(dirname "$PS")" && pwd)/$(basename "$PS")" $tmp/ib/chez
printf '(import (chezscheme) (my lib))\n(define (f n) (if (= n 0) 1 (* n (f (- n 1)))))\n(printf "~a ~a ~a\\n" (f 20) (twice 4) (cdr (command-line)))\n' > $tmp/p.ss
check "chez: compile-program" "# FASL" sh -c "echo '(compile-program \"$tmp/p.ss\")' | QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/cache $tmp/ib/chez -q --libdirs $tmp/lib >/dev/null && sed -n 1p $tmp/p.so | cut -c1-6"
check "chez: a compiled program runs" "2432902008176640000 8 (a b)" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/cache $tmp/ib/chez --libdirs $tmp/lib --program $tmp/p.so a b

# The library cache keeps a library with a meta definition, and one a
# macro makes at its file's top level (as e's elibrary does).  What's in
# code-* is the script's own kept code
mkdir -p $tmp/clib/mac $tmp/ccache
cat > $tmp/clib/mac/def.ss <<'EOF'
(library (mac def) (export defconst) (import (chezscheme))
  (meta define (twice-datum x) (* 2 x))
  (define-syntax defconst
    (lambda (x)
      (syntax-case x ()
        [(_ n v) (with-syntax ([w (datum->syntax #'n (twice-datum (syntax->datum #'v)))])
                   #'(define n w))]))))
EOF
cat > $tmp/clib/mac/maker.ss <<'EOF'
(library (mac maker) (export mylibrary) (import (chezscheme))
  (define-syntax mylibrary
    (syntax-rules ()
      [(_ name (e ...) body ...)
       (library name (export e ...) (import (chezscheme) (mac def)) body ...)])))
EOF
printf '(import (mac maker))\n(mylibrary (mac made) (k) (defconst k 21))\n' > $tmp/clib/mac/made.ss
printf '(import (chezscheme) (mac made))\n(printf "~a\\n" k)\n' > $tmp/cl.ss
check "chez: macro-made library, cold cache" "42" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/ccache $PS --chez --libdirs $tmp/clib --script $tmp/cl.ss
cached=$(find $tmp/ccache -name '*.fasl' ! -path '*/code-*' | wc -l | tr -d ' ')
check "chez: macro-made library, from the cache" "42 $cached" sh -c "QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/ccache $PS --chez --libdirs $tmp/clib --script $tmp/cl.ss | tr '\\n' ' '; find $tmp/ccache -name '*.fasl' ! -path '*/code-*' | wc -l | tr -d ' '"
check "chez: all three libraries cached" "3" echo $cached

# A gensym written #{name unique}, and a record type made as a macro
# expands and quoted in the code, are the same ones in every compiled
# library: the Nanopass framework's passes depend on both
mkdir -p $tmp/glib/gs
cat > $tmp/glib/gs/m.ss <<'EOF'
#!chezscheme
(library (gs m) (export defr) (import (chezscheme))
  (define-syntax defr
    (lambda (x)
      (syntax-case x ()
        [(k) (with-implicit (k nr make-nr nr? nr-tag)
               #'(define-record-type (nr make-nr nr?)
                   (nongenerative #{nr d47f8omgluol6otrw1yvu5-9})
                   (fields (immutable tag nr-tag))))]))))
EOF
printf '(library (gs base) (export nr) (import (chezscheme) (gs m)) (defr))\n' > $tmp/glib/gs/base.ss
cat > $tmp/glib/gs/a.ss <<'EOF'
(library (gs a) (export mk child?) (import (chezscheme) (gs base))
  (define-syntax child-type
    (lambda (x)
      (syntax-case x ()
        [(_ make pred)
         (let ([rtd (make-record-type-descriptor 'child
                      (record-type-descriptor nr) (gensym "child") #f #f '#((immutable x)))])
           #`(begin (define make (record-constructor (make-record-constructor-descriptor '#,rtd #f #f)))
                    (define pred (record-predicate '#,rtd))))])))
  (child-type mk child?))
EOF
printf '(import (chezscheme) (gs m) (gs a))\n(define (tag x) (defr) (nr-tag x))\n(printf "~a ~a\\n" (tag (mk 3 4)) (child? (mk 3 4)))\n' > $tmp/gp.ss
check "chez: gensyms and types in compiled libraries, cold" "3 #t" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/gcache $PS --chez --libdirs $tmp/glib --program $tmp/gp.ss
check "chez: gensyms and types in compiled libraries, cached" "3 #t" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/gcache $PS --chez --libdirs $tmp/glib --program $tmp/gp.ss

# Properties (define-property) in cached libraries: on a variable and on an
# imported identifier, looked up by another library's macro and by the
# program's; and a constant that is the unspecified value
mkdir -p $tmp/plib/pr
cat > $tmp/plib/pr/keys.ss <<'EOF'
(library (pr keys)
  (export info prop-of prop-ref)
  (import (chezscheme))
  (define info)
  (define (nothing x) (if x (void) 'some))
  (define-syntax prop-of
    (lambda (x)
      (syntax-case x ()
        [(_ id) (lambda (lookup)
                  (let ([p (lookup #'id #'info)])
                    (if p (if (procedure? p) (p #'id) #`(quote (id . #,(datum->syntax #'_ p)))) #''none)))])))
  (define-syntax prop-ref (syntax-rules () [(_ id) (list (nothing #f) (prop-of id))])))
EOF
cat > $tmp/plib/pr/a.ss <<'EOF'
(library (pr a)
  (export one two car)
  (import (chezscheme) (pr keys))
  (define one 1)
  (define-property one info '(first of 3))
  (define-syntax two (identifier-syntax 2))
  (define-property two info (lambda (id) #`(list '#,id #,id)))
  (define-property car info 'head))
EOF
cat > $tmp/plib/pr/b.ss <<'EOF'
(library (pr b)
  (export all one)
  (import (chezscheme) (pr keys) (except (pr a) car))
  (define-syntax all (syntax-rules () [(_ x ...) (list (prop-ref one) (prop-of two) (prop-of x) ...)])))
EOF
cat > $tmp/pr.ss <<'EOF'
(import (except (chezscheme) car) (pr keys) (pr a) (pr b))
(write (list (all one car cdr) (prop-of two) (prop-of car) (car '(5 6)) (+ one two)))
(newline)
EOF
for i in cold cached; do
  check "chez: properties in libraries, $i" "(((some (one first of 3)) (two 2) (one first of 3) (car . head) none) (two 2) (car . head) 5 3)" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/pcache $PS --chez --libdirs $tmp/plib --program $tmp/pr.ss
done
check "chez: libraries with properties are cached" "3" sh -c "find $tmp/pcache -name '*.fasl' ! -path '*/code-*' | wc -l | tr -d ' '"

# A library with a NaN in it is cached like any other
mkdir -p $tmp/nanlib
printf '(library (nl) (export n) (import (rnrs)) (define n (list +nan.0 (quote (1 +nan.0 2.5 +inf.0 -0.0)))))\n' > $tmp/nanlib/nl.sls
printf '(import (rnrs) (nl)) (write n)\n' > $tmp/nl.sps
for i in cold cached; do
  check "a library with a NaN, $i" "(+nan.0 (1 +nan.0 2.5 +inf.0 -0.0))" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/ncache $PS --r6rs -L $tmp/nanlib $tmp/nl.sps
done
check "a library with a NaN is cached" "1" sh -c "find $tmp/ncache -name '*.fasl' ! -path '*/code-*' | wc -l | tr -d ' '"

# The port parameters take a port to set, as Chez's do
printf '(define p (open-output-string))\n(define old (current-output-port))\n(current-output-port p)\n(display "in")\n(parameterize ([current-output-port old]) (display "out "))\n(current-output-port old)\n(display (get-output-string p))\n' > $tmp/port.ss
check "chez: (current-output-port port)" "out in" $PS --chez --script $tmp/port.ss

# (define-syntax (name x) body ...), which Chez allows, also out of a macro
printf '(define-syntax (two x) (define n 2) (datum->syntax #%%two n))\n(let-syntax ([def (syntax-rules () [(_ k) (define-syntax (k x) #%%3)])]) (def three))\n(printf "~a ~a\\n" (two) (three))\n' | tr '%%' "'" > $tmp/ds.ss
check "chez: (define-syntax (name x) ...)" "2 3" $PS --chez --script $tmp/ds.ss
check "chez: a script from a pipe" "piped" sh -c "echo '(display \"piped\")' | $PS --chez --script /dev/stdin"

# Guile's Scheme sources aren't on every machine (GitHub's, say)
if $PS --guile -c '(+ 1 2)' >/dev/null 2>&1; then guile=yes; else guile=no; fi
if [ $guile = yes ]; then
# guile -x .ss: modules in files of that extension
mkdir -p $tmp/gx/ext
printf '(define-module (ext m) #:export (m))\n(define m "from .ss")\n' > $tmp/gx/ext/m.ss
check "guile: -x .ss" "from .ss" $PS --guile -L $tmp/gx -x .ss -c '(use-modules (ext m)) (display m)'

# format in a module that doesn't import (ice-9 format)
check "guile: format's other directives" "005 ff" $PS --guile -c '(use-modules (ice-9 format)) (define-module (y)) (display (format #f "~3,'"'"'0d ~x" 5 255))'
check "guile: simple-format's errors" "(FORMAT: ~A superfluous arguments (1))" $PS --guile -c '(display (catch #t (lambda () (simple-format #f "~a" 1 2)) (lambda (k s m a . r) (list m a))))'

# a script that ends in (exit) is cached like any other
printf '(define (f x) (* x 6))\n(display (f 7))\n(exit 0) ; bye\n' > $tmp/ex.scm
for i in cold cached; do
  check "guile: a script that exits, $i" "42" env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/excache $PS --guile $tmp/ex.scm
done
# (and a module of Guile's own that every script loads)
check "guile: a script that exits is cached" "2" sh -c "find $tmp/excache -name '*.fasl' | wc -l | tr -d ' '"

# a file given to load is compiled once, as Guile's is, but again when a
# file loaded before it, whose macros it may use, has changed
mkdir -p $tmp/ld
printf '(define-syntax-rule (m x) (* x 2))\n' > $tmp/ld/a.scm
printf '(define (g x) (m x))\n(display (g 21))\n' > $tmp/ld/b.scm
printf '(load "a.scm")\n(load "b.scm")\n' > $tmp/ld/main.scm
for i in cold cached; do
  check "guile: loaded files, $i" "42" env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ldcache $PS --guile $tmp/ld/main.scm
done
check "guile: loaded files are cached" "4" sh -c "find $tmp/ldcache -name '*.fasl' | wc -l | tr -d ' '"
printf '(define-syntax-rule (m x) (* x 3))\n' > $tmp/ld/a.scm; touch -d '+5 seconds' $tmp/ld/a.scm
check "guile: loaded after a file that changed" "63" env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ldcache $PS --guile $tmp/ld/main.scm

# a file's definitions compiled together (src/guile/units.lisp)
units=../../tests/guile-units
for i in cold cached; do
  check "guile: a file compiled as one, $i" "$(cat $units/main.out)" env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ucache $PS --guile -L $units $units/main.scm
  check "guile: flonums, complex numbers and tests, $i" "$(cat $units/kinds.out)" env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ucache $PS --guile $units/kinds.scm
  check "guile: definitions that change, $i" "123" env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ucache $PS --guile $units/redef.scm
done
check "guile: form by form" "$(cat $units/main.out)" env QUASISCHEME_GUILE_UNITS=0 QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ucache0 $PS --guile -L $units $units/main.scm
# code kept for a script that found a module's procedure couldn't capture
# a continuation, which it does once the module has changed
mkdir -p $tmp/un
printf '(define-module (un) #:export (f k))\n(define k #f)\n(define (f x) (+ x 1))\n' > $tmp/un/un.scm
printf '(use-modules (un))\n(define n 0)\n(define (g x) (* 10 (f x)))\n(define r (g 1))\n(display r) (display " ")\n(set! n (+ n 1))\n(if (and k (< n 3)) (k n))\n' > $tmp/un/main.scm
check "guile: a script and a module" "20 " env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ucache $PS --guile -L $tmp/un $tmp/un/main.scm
printf '(define-module (un) #:export (f k))\n(define k #f)\n(define (f x) (call/cc (lambda (c) (set! k c) x)))\n' > $tmp/un/un.scm; touch -d '+5 seconds' $tmp/un/un.scm
check "guile: a script whose module has changed" "10 10 20 " env QUASISCHEME_GUILE_CACHE_DIRECTORY=$tmp/ucache $PS --guile -L $tmp/un $tmp/un/main.scm
fi

# QUASISCHEME_EVALUATOR=auto interprets (load ...), not what it loads
printf '(define (count n) (let loop ([i 0]) (if (< i n) (loop (+ i 1)) i)))\n(display (count 30000000))\n' > $tmp/count.ss
printf '(load "%s")\n' $tmp/count.ss > $tmp/count-main.ss
check "evaluator: auto compiles what a script loads" "30000000" env QUASISCHEME_EVALUATOR=auto "$(dirname "$0")/../../scripts/cap" 20 $PS --chez --script $tmp/count-main.ss

# QUASISCHEME_GUILE_GO=user: a module's fresh .go file, compiled by the
# installed guild, loads on the VM; its source (older, and different)
# doesn't, and without the setting the source is compiled
if [ $guile = yes ] && command -v guild >/dev/null 2>&1; then
  mkdir -p $tmp/gsrc/gdemo $tmp/gsrc0/gdemo $tmp/ggo/gdemo
  printf '(define-module (gdemo which) #:export (which))\n(define (which) "go")\n' > $tmp/gsrc0/gdemo/which.scm
  guild compile -o $tmp/ggo/gdemo/which.go $tmp/gsrc0/gdemo/which.scm >/dev/null 2>&1
  printf '(define-module (gdemo which) #:export (which))\n(define (which) "source")\n' > $tmp/gsrc/gdemo/which.scm
  touch -t 202001010000 $tmp/gsrc/gdemo/which.scm
  check "guile: GO=user loads a fresh .go" "go" env GUILE_LOAD_COMPILED_PATH=$tmp/ggo QUASISCHEME_GUILE_GO=user $PS --guile -L $tmp/gsrc -c '(use-modules (gdemo which)) (display (which))'
  check "guile: by default, the source" "source" env GUILE_LOAD_COMPILED_PATH=$tmp/ggo $PS --guile -L $tmp/gsrc -c '(use-modules (gdemo which)) (display (which))'
  touch -t 203001010000 $tmp/gsrc/gdemo/which.scm
  check "guile: GO=user skips a stale .go" "source" env GUILE_LOAD_COMPILED_PATH=$tmp/ggo QUASISCHEME_GUILE_GO=user $PS --guile -L $tmp/gsrc -c '(use-modules (gdemo which)) (display (which))'
fi

# a program with no call/cc needn't be able to be captured, unless a
# library it calls captures: this generator goes back into the program's
# WALK, in the middle of a call of a procedure the program doesn't know
cat > $tmp/lib/my/gen.sld <<'S'
(define-library (my gen) (export make-generator) (import (scheme base))
  (begin (define (make-generator walk)
    (define return #f)
    (define (resume x)
      (walk (lambda (x) (call/cc (lambda (k) (set! resume k) (return x)))))
      (return 'done))
    (lambda () (call/cc (lambda (r) (set! return r) (resume #f)))))))
S
cat > $tmp/lib/my/fold.sld <<'S'
(define-library (my fold) (export fold) (import (scheme base))
  (begin (define (fold f a l) (if (null? l) a (fold f (f (car l) a) (cdr l))))))
S
cat > $tmp/gen.scm <<'S'
(import (scheme base) (scheme write) (my gen) (my fold))
(define (walker tree)
  (lambda (visit) (let loop ((t tree)) (if (pair? t) (begin (loop (car t)) (loop (cdr t))) (if (not (null? t)) (begin (visit t) t))))))
(define g (make-generator (walker '((1 2) (3 (4)) 5))))
(define (all g) (let ((x (g))) (if (eq? x 'done) '() (cons x (all g)))))
(define (compose f g) (lambda (x) (+ 1 (f (g x)))))
(write (fold + 0 (map (compose - abs) (all g))))
S
cat > $tmp/closed.scm <<'S'
(import (scheme base) (scheme write) (my fold))
(define (compose f g) (lambda (x) (+ 1 (f (g x)))))
(define (find p l) (call/cc (lambda (return) (for-each (lambda (x) (if (p x) (return x))) l) #f)))
(define (twice p) (call-with-values (lambda () (values (p) (p))) (lambda (a b) (list a b p))))
(write (list (fold + 0 (map (compose - abs) '(1 2 3))) (find even? '(1 4 5)) (find even? '(1 5))
	     (let ((n 0)) (car (twice (lambda () (set! n (+ n 1)) n))))))
S
for cache in 1 0; do
  check "a library that captures the program (cache $cache)" "-10" env QUASISCHEME_LIBRARY_CACHE=$cache $PS -L $tmp/lib $tmp/gen.scm
  check "a program that can't capture (cache $cache)" "(-3 4 #f 1)" env QUASISCHEME_LIBRARY_CACHE=$cache $PS -L $tmp/lib $tmp/closed.scm
done

# a library's small procedures, constants and record operations in line in
# the program (src/cplibrary.lisp), first from the library's source, then
# from the cache; and after the library changes, the program too
inlines=$root/tests/library-inlines
for i in 0 1 1; do
  check "library inlining ($i)" "$(cat $inlines/expected.txt)" env QUASISCHEME_LIBRARY_INLINES=$i QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/icache$i $PS --r6rs -L $inlines $inlines/use.sps
done
mkdir -p $tmp/ilib/one
for limit in 10 20; do
  echo "(library (one limit) (export limit under) (import (rnrs)) (define limit $limit) (define (under x) (< x $limit)))" > $tmp/ilib/one/limit.sls
  echo "(library (one user) (export f) (import (rnrs) (one limit)) (define (f x) (list limit (under x))))" > $tmp/ilib/one/user.sls
  echo "(import (rnrs) (one user) (one limit)) (write (list (f 15) limit (under 15)))" > $tmp/ilib/use.sps
  check "a library inlined elsewhere changes ($limit)" "$([ $limit = 10 ] && echo '((10 #f) 10 #f)' || echo '((20 #t) 20 #t)')" env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/icache $PS --r6rs -L $tmp/ilib $tmp/ilib/use.sps
done

# iconv's spellings of encodings that SBCL names otherwise
if [ $guile = yes ]; then
check "guile: Shift-JIS" "(97 130 160) 97,12354,98" $PS --guile -c '(use-modules (ice-9 iconv) (rnrs bytevectors)) (display (bytevector->u8-list (string->bytevector (string #\a (integer->char #x3042)) "SHIFT-JIS"))) (display " ") (display (string-join (map (lambda (c) (number->string (char->integer c))) (string->list (bytevector->string (u8-list->bytevector (list 97 130 160 98)) "SHIFT-JIS"))) ","))'
fi

# a process that Chez's system or process starts has our environment
echo '(system "echo $CLI_TEST_VAR") (let ([p (process "echo $CLI_TEST_VAR")]) (display (get-line (car p))))' > $tmp/env.ss
check "chez: system's environment" "here
here" env CLI_TEST_VAR=here $PS --chez --script $tmp/env.ss

if [ $guile = yes ]; then
# in code compiled with GOOPS loaded, arithmetic is in line and still finds
# methods added to it, before and after; a literal bytevector is read-only
cat > $tmp/goops.scm <<'EOF'
(use-modules (oop goops) (rnrs bytevectors))
(define-class <n> () (v #:init-keyword #:v #:getter v))
(define (add a b) (+ a b 1))
(define (at x i) (max x i))
(define (try thunk) (catch #t thunk (lambda (key . rest) key)))
(define (all) (list (add 1 2) (add 1.5 2) (add most-positive-fixnum 1) (try (lambda () (add (make <n> #:v 4) 5)))
                    (= 2 2.0) (< 1 2) (zero? 0.0) (1+ 1/2) (odd? 3) (equal? '(1) (list 1)) (modulo -7 2)
                    (try (lambda () (vector-ref (vector 1 2) 2))) (try (lambda () (at (make <n> #:v 4) 0)))))
(write (all)) (newline)
(define-method (+ (a <n>) (b <number>)) (+ (v a) b))
(define-method (max (a <n>) (b <number>)) (list (v a) b))
(write (all)) (newline)
(define (put! b) (bytevector-u8-set! b 0 7) b)
(write (list (put! (make-bytevector 2 1)) (put! (bytevector-copy #vu8(1 2))) (put! (make-bytevector 1 0)))) (newline)
;; a struct called runs its first field's procedure, a later one too
(define g (make <applicable-struct> #:procedure (lambda (x) (list 'one x))))
(write (g 1)) (slot-set! g 'procedure (lambda (x y) (list 'two x y))) (write (g 1 2)) (newline)
EOF
check "guile: arithmetic with GOOPS" "(4 4.5 2305843009213693953 wrong-type-arg #t #t #t 3/2 #t #t 1 out-of-range wrong-type-arg)
(4 4.5 2305843009213693953 10 #t #t #t 3/2 #t #t 1 out-of-range (4 0))
(#vu8(7 1) #vu8(7 2) #vu8(7))
(one 1)(two 1 2)" $PS --guile $tmp/goops.scm

check "guile: load-extension of a missing file" "misc-error" $PS --guile -c '(display (catch #t (lambda () (load-extension "no-such-library" "init")) (lambda (key . rest) key)))'
fi

# #:name is a gensym in Chez, not a Lisp keyword
check "chez: #:name" "(#t #t #f)" $PS --chez --script /dev/stdin <<'EOF'
(write (list (gensym? '#:name) (string=? (symbol->string '#:name) "name") (eq? '#:name 'name)))
EOF

# a record is written with its type's unique name, and read back
check "chez: records written and read" "(1 #t #t)
#[pt 1 (2)]
#<po>" $PS --chez --script /dev/stdin <<'EOF'
(define-record-type pt (fields x y))
(define p (make-pt 1 '(2)))
(define s (with-output-to-string (lambda () (write p))))
(write (list (pt-x (read (open-input-string s))) (gensym? (record-type-uid (record-rtd p)))
             (string=? (substring s 0 7) "#[#{pt "))) (newline)
(record-reader 'pt (record-rtd p)) (write p) (newline)
(define-record-type po (opaque #t) (fields x))
(write (make-po 1))
EOF

check "chez: quoted forms, displayed and written" "'a | (quote a)
\`(a ,b ,@c) | (quasiquote (a (unquote b) (unquote-splicing c)))
#'a | (syntax a)
(quote a b) | (quote a b)
(1 #('b)) | (1 #((quote b)))
'(3 . 4)" $PS --chez --script /dev/stdin <<'EOF'
(for-each (lambda (x) (printf "~a | ~s\n" x x)) (list ''a '`(a ,b ,@c) '#'a '(quote a b) '(1 #('b))))
(pretty-print ''(3 . 4))
EOF

check "chez: number->string of flonums" '("1000000000.0" "1e10" "1e-7" "-1.5" "+nan.0" "1.5+2.0i")' $PS --chez --script /dev/stdin <<'EOF'
(write (map number->string (list 1e9 1e10 1e-7 -1.5 +nan.0 1.5+2.0i)))
EOF

# a library whose code quotes the unspecified value is compiled once: what
# a (void) or a one-armed if folds to
mkdir -p $tmp/cached/uns
cat > $tmp/cached/uns/one.sls <<'EOF'
(library (uns one) (export f) (import (rnrs))
  (define (f x) (let ([y (if #f #f)]) (if x (list y y) (assert x)))))
EOF
echo '(import (rnrs) (uns one)) (display (length (f 1)))' > $tmp/cached/one.sps
check "a quoted unspecified value in a cached library" "2 1" sh -c "QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/cached/cache; export QUASISCHEME_LIBRARY_CACHE_DIRECTORY; printf '%s ' \$($PS --chez --libdirs $tmp/cached --program $tmp/cached/one.sps); find $tmp/cached/cache -name '*.fasl' | wc -l | tr -d ' '"

if [ $guile = yes ]; then
# a process that spawn starts has our environment, unless it's given one
check "guile: spawn's environment" "here--" env CLI_TEST_VAR=here $PS --guile -c '(define (run . more) (waitpid (apply spawn "/bin/sh" (quote ("sh" "-c" "printf %s- $CLI_TEST_VAR")) more))) (run) (run #:environment (list))'
check "guile: the standard ports are files" "(0 1 2 #t)" $PS --guile -c '(write (list (fileno (current-input-port)) (fileno (current-output-port)) (fileno (current-error-port)) (file-port? (current-output-port))))'

# (srfi srfi-1)'s procedures that are in C up to Guile 3.0.9
check "guile: srfi-1's C half" "((1 2 3) (4 3 2 5) 1 #f (1 3 2) ((2 4) (1 3)) (1 3))" $PS --guile -c '(use-modules (srfi srfi-1)) (write (list (concatenate (list (list 1 2) (list 3))) (append-reverse (list 2 3 4) (list 5)) (count < (list 1 5) (list 2 4 9)) (length+ (circular-list 1 2)) (delete-duplicates (list 1 3 1 2 3)) (call-with-values (lambda () (partition! even? (list 1 2 3 4))) list) (lset-difference! eqv? (list 1 2 3) (list 2))))'

# display of a GOOPS instance is display's generic, not write's
check "guile: a display method" "#<5>#<5>" $PS --guile -c '(use-modules (oop goops)) (define-class <a> ()) (define-method (display (x <a>) (port <port>)) (simple-format port "#<~a>" 5)) (define-method (write (x <a>) (port <port>)) (display x port)) (display (make <a>)) (write (make <a>))'
# the properties of a procedure made inside another are its code's, until
# it's given its own
cat > $tmp/inner.scm <<'S'
(define (make n) (lambda* (a #:optional (b n) . c) "Its documentation." (list a b c)))
(define p (make 1))
(define q (make 2))
(set-procedure-property! p 'documentation "p's own")
(write (list (p 1) (q 1) (q 1 3 4) (procedure-documentation p) (procedure-documentation q)
	     (procedure-documentation (make 3)) (procedure-minimum-arity p) (procedure-minimum-arity q)))
S
check "guile: inner procedures' properties" "((1 1 ()) (1 2 ()) (1 3 (4)) \"p's own\" \"Its documentation.\" \"Its documentation.\" (1 1 #t) (1 1 #t))" $PS --guile $tmp/inner.scm
check "guile: typed arrays' cells" "(-5 70000 #1s32(0 0 -5 0) #u16(60000 1) 2.5)" $PS --guile -c "(define a (make-typed-array 's32 0 3 4)) (array-set! a -5 1 2) (array-cell-set! a 70000 2 3) (define b (make-typed-array 'u16 60000 2)) (array-set! b 1 1) (write (list (array-cell-ref a 1 2) (array-ref a 2 3) (array-cell-ref a 1) b (array-ref (make-typed-array 'f64 2.5 2) 1)))"
echo '(write (string=? (current-filename) (canonicalize-path (cadr (command-line))))) (use-modules (ice-9 popen)) (write (map port-filename (list (car (pipe)) (socket AF_UNIX SOCK_STREAM 0))))' > $tmp/names.scm
check "guile: names of files and ports" "#t(#{read pipe}# socket)" $PS --guile $tmp/names.scm $tmp/names.scm
check "guile: car's name, and the environment programs are read in" "(car cadr #t)" $PS --guile -c '(use-modules (srfi srfi-1)) (write (list (procedure-name car) (procedure-name cadr) (eq? (interaction-environment) (current-module))))'
cat > $tmp/words.ss <<'S'
(define-syntax try
  (syntax-rules () ((_ e ...) (begin (guard (c (#t (display-condition c) (newline))) (eval 'e)) ...))))
(try (car 5) (vector-ref (vector 1 2) 10) (5 1) (+ 'a 1) (length 5) (fx+ 1 'a) (vector-set! 5 0 1)
     (substring "abc" 2 9) (error 'x "not a pair" 5) (assertion-violation 'y "not a list" 5))
(write (list (make-eq-hashtable) (make-hashtable equal-hash equal?)))
S
check "chez: its words for errors" "Exception: 5 is not a pair
Exception: 10 is not a valid index for #(1 2)
Exception: attempt to apply non-procedure 5
Exception: a is not a number
Exception: 5 is not a proper list
Exception in fx+: a is not a fixnum
Exception in vector-set!: 5 is not a vector
Exception: 2 and 9 are not valid start/end indices for \"abc\"
Exception in x: not a pair with irritant 5
Exception in y: not a list with irritant 5
(#<eq hashtable> #<hashtable>)" $PS --chez --script $tmp/words.ss
check "guile: a library the system finds" "misc-error" $PS --guile -c '(display (catch #t (lambda () (dynamic-link "no-such-library")) (lambda (key . rest) key)))'
fi

# what Chez itself prints for each, in the .out
for t in pretty read-write; do
  check "chez: tests/chez-mode/$t.ss" "$(cat ../../tests/chez-mode/$t.out)" sh -c "$PS --chez --script ../../tests/chez-mode/$t.ss 2>/dev/null"
done

# the compiled code of a file Chez loads is kept, by its own forms: the
# second run compiles nothing, and what changed is compiled again
mkdir -p $tmp/kept
printf '(define-syntax twice (syntax-rules () ((_ e) (* 2 e))))\n' > $tmp/kept/mac.ss
cat > $tmp/kept/lib.ss <<'S'
(define (f x) (twice (+ x 1)))
(define (g l) (map (lambda (x) (list x (f x) 'a "s" #\c 1.5 '(b . #(1 2)))) l))
(define k #f)
(define n 0)
(define (h x) (let ((v (+ x (call/cc (lambda (c) (set! k c) 1))))) (set! n (+ n 1)) (if (< n 3) (k (* 10 n)) (list v n))))
(define (undefined-later) (letrec ((a (lambda () b)) (b (a))) b))
(define (marked x) (if (null? x) "kept-procedure-mark" x))
(marked '())
S
printf '(load "%s/mac.ss") (load "%s/lib.ss")\n(write (list (g (list 1 2)) (h 5) (eval (quote (f 3)))))\n(write (guard (c (#t (condition-message c))) (undefined-later)))\n' $tmp/kept $tmp/kept > $tmp/kept/main.ss
kept() { env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/kept/cache $PS --chez --script $tmp/kept/main.ss; }
fasls() { find $tmp/kept/cache -name '*.fasl' | wc -l | tr -d ' '; }
expected='(((1 4 a "s" #\c 1.5 (b . #(1 2))) (2 6 a "s" #\c 1.5 (b . #(1 2)))) (25 3) 8)'
first=$(kept 2>&1)
check "chez: a loaded file's code, first run" "yes" sh -c 'case $1 in "$2"*) echo yes;; *) echo "$1";; esac' sh "$first" "$expected"
files=$(fasls)
check "chez: a loaded file's code, kept" "$first" kept
check "chez: nothing compiled the second time" "$files" fasls
# a procedure's code too, not the top-level forms' alone
check "chez: a called procedure's code is kept" "1" sh -c "find $tmp/kept/cache -name '*.fasl' | xargs grep -l kept-procedure-mark | wc -l | tr -d ' '"
printf '(define-syntax twice (syntax-rules () ((_ e) (* 3 e))))\n' > $tmp/kept/mac.ss
check "chez: kept code, another macro" "(((1 6 a \"s\" #\c 1.5 (b . #(1 2))) (2 9 a \"s\" #\c 1.5 (b . #(1 2)))) (25 3) 12)" sh -c '"$@" | sed "s/)[^)]*$/)/"' sh env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/kept/cache $PS --chez --script $tmp/kept/main.ss
for f in $(find $tmp/kept/cache -name '*.fasl'); do head -c 3000 $f > $tmp/kept/cut; cp $tmp/kept/cut $f; done
check "chez: kept code cut short" "yes" sh -c 'case $("$@" 2>&1) in "(((1 6"*) echo yes;; esac' sh env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/kept/cache $PS --chez --script $tmp/kept/main.ss
check "chez: nowhere to keep code" "yes" sh -c 'case $("$@" 2>&1) in "(((1 6"*) echo yes;; esac' sh env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=/dev/null/x $PS --chez --script $tmp/kept/main.ss

# a program's compiled code is kept too, one as big as makes it many
# forms by its pieces: the second run compiles nothing; a procedure first
# called in the third is compiled then; and a changed program is
for size in 5 700; do
  cat > $tmp/kept/program.scm <<'S'
(import (scheme base) (scheme write) (scheme process-context) (scheme eval))
(define k #f) (define n 0) (define log '())
(define (note x) (set! log (cons x log)))
(define table '(1 "two" #\3 4.5 (six . #(7 8))))
(define (only-later x) (list 'later x table))
(define (undefined-first) (letrec ((a (lambda () b)) (b (a))) b))
S
  i=0; while [ $i -lt $size ]; do
    echo "(define (p$i x) (cond ((assv x '((1 . a) (2 . b))) => cdr) ((< x 0) (list x $i \"s$i\")) (else (let loop ((i 0) (s x)) (if (= i 3) s (loop (+ i 1) (+ s i $i)))))))"
    i=$((i+1)); done >> $tmp/kept/program.scm
  cat >> $tmp/kept/program.scm <<'S'
(define v (+ 1 (call/cc (lambda (c) (set! k c) 1))))
(note v)
(set! n (+ n 1))
(if (< n 3) (k (* n 10)))
(note (map (lambda (p) (p 5)) (list p1 p2 p3)))
(note (eval '(let ((x 2)) (* x 21)) (environment '(scheme base))))
(if (pair? (cdr (command-line))) (note (only-later 5)))
(write (reverse log))
(guard (e (#t (display (error-object-message e)))) (undefined-first))
S
  program() { env QUASISCHEME_LIBRARY_CACHE_DIRECTORY=$tmp/kept/cache2 $PS $tmp/kept/program.scm "$@" 2>&1; }
  entries() { find $tmp/kept/cache2 -name '*.fasl' -path '*/code-*' | wc -l | tr -d ' '; }
  first=$(program)
  check "a program's code, first run, $size" "yes" sh -c 'case $1 in "$2"*) echo yes;; *) echo "$1";; esac' sh "$first" "(2 11 21 (11 14 17) 42)"
  files=$(entries)
  check "a program's code, kept, $size" "$first" program
  check "nothing of a program compiled the second time, $size" "$files" entries
  check "a procedure first called later, $size" "yes" sh -c 'case $1 in "$2"*) echo yes;; *) echo "$1";; esac' sh "$(program x)" "(2 11 21 (11 14 17) 42 (later 5 (1 \"two\" #\\3 4.5 (six . #(7 8)))))"
  sed 's/(p 5)/(p 6)/' $tmp/kept/program.scm > $tmp/kept/changed; cp $tmp/kept/changed $tmp/kept/program.scm
  check "a changed program, $size" "yes" sh -c 'case $1 in "$2"*) echo yes;; *) echo "$1";; esac' sh "$(program)" "(2 11 21 (12 15 18) 42)"
done

# a file's name is what it says: Lisp's wildcards are characters in it
cat > $tmp/names.scm <<'S'
(import (scheme base) (scheme file) (scheme read) (scheme write) (scheme process-context))
(define dir (string-append (cadr (command-line)) "/"))
(for-each
 (lambda (name)
   (let ((f (string-append dir name)))
     (write (file-exists? f))
     (call-with-output-file f (lambda (p) (write name p)))
     (let ((p (open-binary-input-file f))) (close-port p))
     (write (list (file-exists? f) (equal? (call-with-input-file f read) name) (with-input-from-file f read)))
     (delete-file f)
     (write (file-exists? f))))
 '("a*b?.txt" "[x]" "plain" "back\\slash" "two words" "\x3bb;"))
(write (list (file-exists? dir) (guard (e (#t (file-error? e))) (open-input-file (string-append dir "no*")))))
S
check "files with any name" '#f(#t #t "a*b?.txt")#f#f(#t #t "[x]")#f#f(#t #t "plain")#f#f(#t #t "back\\slash")#f#f(#t #t "two words")#f#f(#t #t "λ")#f(#t #t)' $PS $tmp/names.scm $tmp
printf '(define f "%s/c[1]*.ss") (call-with-output-file f (lambda (p) (write (quote (define x 5)) p))) (load f) (write (list x (file-exists? f))) (delete-file f) (write (file-exists? f))' $tmp > $tmp/names.ss
check "chez: files with any name" '(5 #t)#f' $PS --chez --script $tmp/names.ss
cp $tmp/names.ss "$tmp/n[1]*?.ss"; cp $tmp/names.scm "$tmp/n[1]*?.scm"
check "chez: a program with any name" '(5 #t)#f' $PS --chez --script "$tmp/n[1]*?.ss"
cat > $tmp/tails.ss <<'EOF'
(define-syntax tails
  (lambda (x)
    (syntax-case x ()
      [(_ (a . r) (b c ... . d)) #`'#,(datum->syntax #'tails (list (null? #'r) (null? #'d) (null? #'(c ...))))])))
(library (dup) (export a b a) (import (chezscheme)) (define a 1) (define b 2))
(library (own) (export car) (import (except (chezscheme) car)) (define (car x) 'mine))
(define (in . imports) (eval '(car '(1)) (apply environment imports)))
(write (list (tails (1) (2)) (let () (import (dup)) (list a b)) (in '(rnrs) '(own)) (in '(own) '(rnrs))))
EOF
printf "(library (own) (export car) (import (except (chezscheme) car)) (define (car x) 'mine)) (import (rnrs) (own)) (write (car '(1))) (import (own) (rnrs)) (write (car '(1)))" > $tmp/order.ss
check "chez: an import's first binding of a name" "1mine" $PS --chez --script $tmp/order.ss
check "chez: empty tails, exports twice, environment's order" "((#t #t #t) (1 2) mine 1)" $PS --chez --script $tmp/tails.ss
cat > $tmp/clauses.ss <<'EOF'
(define a (case-lambda [(x) 1] [(x) 2] [(x y) 3] [(x . r) 4] [(x y z) 5] [(p q . r) 6] [r 7] [(n) 8]))
(define b (case-lambda [(x) 1] [(x) 2]))
(write (list (a) (a 1) (a 1 2) (a 1 2 3) (b 1) (guard (c (#t 'error)) (b)) (guard (c (#t 'error)) (b 1 2)) (procedure-arity-mask b)))
EOF
check "chez: case-lambda's clauses that nothing reaches" "(7 1 3 4 1 error error 2)" $PS --chez --script $tmp/clauses.ss
cat > $tmp/bound.ss <<'EOF'
(library (m) (export a mac) (import (chezscheme)) (define a 1) (define-syntax mac (syntax-rules () [(_ x) x])))
(import (m))
(define e (environment '(m)))
(define (try p . args) (guard (c [#t (call-with-string-output-port (lambda (p) (display-condition c p)))]) (apply p args)))
(write (list (map (lambda (s) (try top-level-bound? s e)) '(a mac nope)) (map (lambda (s) (try top-level-bound? s)) '(a mac nope))
             (try top-level-value 'a e) (try top-level-value 'mac) (try top-level-value 'nope)))
EOF
check "chez: macros at top level aren't variables" '((#t #f #f) (#t #f #f) 1 "Exception in top-level-value: mac is not a variable" "Exception: variable nope is not bound")' $PS --chez --script $tmp/bound.ss
cat > $tmp/inspect.ss <<'EOF'
(define (f a b . c) a)
(define code ((inspect/object f) 'code))
(write (list (((inspect/object car) 'code) 'name) (cadr ((code 'source) 'value)) (((inspect/object '(1 . 2)) 'cdr) 'value) (vector #vfl(1.0))
             (guard (c (#t (list (condition-message c) (condition-irritants c)))) (errorf 'x "~s!" 1))
             (guard (c (#t (call-with-string-output-port (lambda (p) (display-condition c p))))) (errorf 'x "~s!" 1))))
EOF
check "chez: the inspector, errorf's condition" '("car" (x1 x2 . rest) 2 #(#vfl(1.0)) ("~s!" (1)) "Exception in x: 1!")' $PS --chez --script $tmp/inspect.ss
check "chez: waiter-write" "<3>" sh -c 'echo "(waiter-write (lambda (x) (unless (eq? x (void)) (printf \"<~s>\" x)))) (+ 1 2)" | "$0" --chez -q | tr -d "\n"' $PS
check "a program with any name" "#f(#t" sh -c '$1 "$2" "$3" | cut -c 1-5' sh $PS "$tmp/n[1]*?.scm" $tmp
printf '(display 9)' > "$tmp/n[1]*?.g"
[ $guile = no ] || check "guile: a program with any name" "9" $PS --guile "$tmp/n[1]*?.g"
[ $guile = no ] || check "guile: a script from a pipe" "42" sh -c "echo '(display (* 6 7))' | $PS --guile /dev/stdin"
[ $guile = no ] || check "guile: another script from it" "43" sh -c "echo '(display (+ 6 37))' | $PS --guile /dev/stdin"
[ $guile = no ] || check "guile: documentation, and Guile's directories" "#t string-append" $PS --guile -c '(use-modules (ice-9 documentation) (ice-9 session)) (display (string? (object-documentation string-append))) (display " ") (display (car (apropos-internal "^string-append$")))'

# a Racket module's compiled code loads into the ordinary heap: SBCL's
# space for code is fixed in size, and Typed Racket alone fills it
cat > $tmp/space.rkt <<'S'
#lang racket/base
(require (prefix-in cl: cl/common-lisp))
(define (lisp s) (cl:eval (cl:read-from-string s)))
(define (f x) (list x x))
(display ((lisp "(lambda (f) (if (sb-kernel:immobile-space-obj-p (sb-kernel:fun-code-header (sb-kernel:%fun-fun f))) \"immobile\" \"heap\"))") f))
S
if $PS --racket -I racket/base -e '(+ 1 2)' >/dev/null 2>&1; then
  check "racket: where compiled code goes" "heap" $PS --racket $tmp/space.rkt
  # linklets alike but for what a quoted prefab struct holds are cached
  # apart: (pattern (~datum a)) of one program was another's (~datum b)
  cat > $tmp/prefab.rkt <<'S'
#lang racket/base
(require (prefix-in cl: cl/common-lisp))
(define hash-of (cl:eval (cl:read-from-string "(function quasischeme-racket::linklet-hash)")))
(define (same? a b) (= (hash-of (list 'quote a)) (hash-of (list 'quote b))))
(define (long x) (list->vector (append (for/list ([i 200]) i) (list x))))
(define a (make-prefab-struct 'p (long 1)))
(define b (make-prefab-struct 'p (long 2)))
(write (list (same? '#s(p 5) '#s(p 6)) (same? '#s(p 5) '#s(p 5)) (same? '#&5 '#&6) (same? a b)
             ;; a program's own way to print values isn't asked
             (parameterize ([global-port-print-handler (lambda (v p [d 0]) (write-string "?" p))]) (same? '#s(p 5) '#s(p 6)))))
S
  check "racket: a prefab struct's fields" "(#f #t #f #f #f)" $PS --racket $tmp/prefab.rkt
  # a module that quotes a name of its own (class, match) is compiled
  # once: its code was kept at the second run only
  cat > $tmp/fresh.rkt <<'S'
#lang racket/base
(require (for-syntax racket/base))
(define-syntax (fresh stx) (with-syntax ([s (gensym)]) #'(quote s)))
(define (f x) (eq? x (fresh)))
(write (list (f 1) (eq? (fresh) (fresh))))
S
  check "racket: a name of its own" "(#f #f)" $PS --racket $tmp/fresh.rkt
  find "${QUASISCHEME_LIBRARY_CACHE_DIRECTORY:-$HOME/.cache/quasischeme/libraries}/../racket" -name '*.fasl' | sort > $tmp/fresh.1
  check "racket: and again" "(#f #f)" $PS --racket $tmp/fresh.rkt
  find "${QUASISCHEME_LIBRARY_CACHE_DIRECTORY:-$HOME/.cache/quasischeme/libraries}/../racket" -name '*.fasl' | sort > $tmp/fresh.2
  check "racket: compiled once" "same" sh -c "cmp -s $tmp/fresh.1 $tmp/fresh.2 && echo same"
  # one required while another namespace is current
  sed 's/fresh/other/g; s/^(write .*/(provide f)/' $tmp/fresh.rkt > $tmp/other.rkt
  echo "(module w racket/base (write ((parameterize ([current-namespace (make-base-empty-namespace)]) (dynamic-require (string->path \"$tmp/other.rkt\") 'f)) 1)))" > $tmp/w.rkt
  check "racket: compiled in another namespace" "#f" $PS --racket $tmp/w.rkt
  # a Lisp variable, in a module read back from its .zo
  echo '(module v racket/base (require (prefix-in cl: cl/common-lisp)) (set! cl:*print-base* 16) (display (cl:format #f "~a" 255)))' > $tmp/v.rkt
  check "racket: a Lisp variable" "FF" $PS --racket $tmp/v.rkt
  check "racket: a Lisp variable, compiled" "FF" $PS --racket $tmp/v.rkt
fi

echo "$((n-fail)) of $n CLI tests passed"
[ $fail = 0 ]
