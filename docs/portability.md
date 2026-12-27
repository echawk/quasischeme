# Portability

Quasischeme's rule: what the standard Scheme layer does (R5RS, R6RS, R7RS,
the SRFIs, continuations, the optimizer, Lisp interop) is portable Common
Lisp, and anything that uses one implementation's internals is a fast
path beside it. This page says how far that holds: what passes where,
what each Lisp gets differently, and what still needs SBCL.

## What passes

December 2026, x86-64 Linux. Each number is passed of run.

| suite | SBCL 2.6.10 | CCL 1.13 | ECL 26.5.5 | ABCL 1.9.3-dev |
|---|---:|---:|---:|---:|
| R5RS | 189/189 | 189/189 | 189/189 | 189/189 |
| R7RS | 978/978 | 978/978 | 978/978 | 977 of 978 |
| R6RS | 8902/8902 | 8902/8902 | 8902/8902 | 8,899 of 8,902 |
| syntax-case | 17/17 | 17/17 | 17/17 | 17/17 |
| the reports' examples | 993/993 | 993/993 | 993/993 | 993/993 |
| continuations | 75/75 | 75/75 | 75/75 | 75/75 |
| core language (a) | 223/223 | 134/134 | 134/134 | 133 of 134 |
| libraries | 85/85 | 85/85 | 85/85 | 83 of 85 |
| Lisp interop | 116/116 | 116/116 | 116/116 | 116/116 |
| optimizer | 30/30 | 30/30 | 30/30 | 29 of 30 |
| SRFIs 18, 106, 170, 229 | 62/62 | 62/62 | 61/61 (b) | 60 of 62 |

(a) SBCL's run has tests of its own. (b) UDP isn't tested: usocket can't
make an unconnected datagram socket on ECL.

Run them with `scripts/check.sh --full --lisp ecl` (or `ccl`), or one with

```sh
QUASISCHEME_LIBRARY_CACHE=0 ecl --norc --load tests/run-r6rs-tests.lisp --eval '(ext:quit)'
QUASISCHEME_LIBRARY_CACHE=0 ccl --no-init --batch --load tests/run-r6rs-tests.lisp --eval '(ccl:quit)'
```

ABCL needs `--add-opens=java.base/java.lang=ALL-UNNAMED`, JNA on its class
path, and a larger stack: its main thread has 4 MB whatever `-Xss` says, so
load from a thread of your own (`threads:make-thread`) and start Java with
`-Xss512m`, or `-Xss1000m` for R6RS's `base` tests. Debian's ABCL 1.9.0 can't load
cl-unicode (a loop's variable is unbound in its fasl), so use a newer one.

The first load compiles everything: SBCL and CCL take about a minute, ABCL
two, and ECL, which goes through C, three.

## Lisps tried once

December 2026, each built from its newest source or newest package. These
aren't kept to by the baseline.

| | R5RS | R7RS | R6RS | the rest |
|---|---:|---:|---:|---|
| [Miser](https://github.com/coalton-lang/miser) (bytecode and a JIT) | 189/189 | 978/978 | 8902/8902 | everything but 2 of the 85 library tests |
| [Evergreen](https://github.com/atgreen/evergreen) 0.1.0, 2f6e813 (native x86-64) | 189/189 | 976 of 978 | 6746 of 6853 without `base`, which doesn't finish | continuations 75, interop 116, reports 993, syntax-case 17: all; 83 of 85 library tests, 70 of 71 optimizer tests; the thread tests (SRFI 18) and the core language's don't finish |
| [Miricl](https://github.com/ak-coram/miricl) 0.674.1 (WebAssembly, Node.js 26) | 189/189 | 976 of 978 | not run | not run |
| [emacs-cl](https://github.com/echawk/emacs-cl) (Emacs 29.3, byte-compiled) | 183 of 188 | | | only the translator's own front end (`--classic`) was tried, which passes the same 183 on SBCL |

- **Miser** has ports of the libraries we use, as patches in its
  `tests/bench/deps`; float-features' needed fitting to our version. Its
  arrays of complex numbers are arrays of anything, so SRFI 4's and 160's
  complex vectors aren't told apart.
- **Miricl** has ports of bordeaux-threads, closer-mop, trivial-features and
  trivial-gray-streams in its `compatibility`. trivial-garbage,
  float-features and cffi were small stand-ins, with no foreign calls. Its
  `mapcar` refuses a circular list, which is R7RS's two failures. The first
  program takes a minute and a half to start.
- **Evergreen** has forks of the libraries we use at github.com/atgreen
  (branches `egcl` and `egcl-support`); float-features was a small
  stand-in. Its `(loop for x on list do ...)` signals an error on a dotted
  list, where the standard's stops at the last atom: we walk code that way
  in many places, so its loop was mended here
  (`compiler/bootstrap/control.lisp`, `:while (consp tail)`) before
  anything ran. What still fails: it signals an error for any comparison
  with a NaN and for making a single float of an infinity or a NaN,
  whatever the traps say (`flonum-compare` asks about NaNs first there),
  and it has few kinds of typed arrays, so SRFI 4's and 160's vectors
  aren't told apart. Its `(setf compiler-macro-function)` is missing:
  `set-compiler-macro`, `src/psyntax.lisp`. It compiles the whole system
  in 19 seconds.
- **emacs-cl** has no trivial-features, trivial-garbage, float-features,
  bordeaux-threads or cffi; the first three were stand-ins.
- **Clasp** wasn't built: it needs LLVM and fetches some seventy projects,
  a lot to install for one more check. Skipped for now, by the human's word
  of 2026-12-24 (QSM-3.9).

## Tail calls and deep recursion

| | SBCL | CCL | ECL | ABCL |
|---|---|---|---|---|
| loops, and procedures bound together calling each other in tail position | any length | any length | any length | any length |
| tail calls of an unknown procedure | any length | any length | any length, by emptying the stack | the same |
| recursion through unknown procedures | 100,000 deep | 5,000 | any depth, by emptying the stack | the same |
| other recursion, on each Lisp's own stack | 100,000 deep | 30,000 | 10,000 | the stack's size |

A procedure's tail calls to itself, and those among procedures of one
`letrec`, body or named `let` that are only called in tail position, are
loops in the Lisp we write, so they take no stack anywhere. A tail call of a
procedure that isn't known when it's compiled (one passed as an argument, or
kept in a vector; or two definitions of a top level calling each other) is an
ordinary Lisp call, for which ECL's C and bytecode, and the JVM, keep a frame.

On those two, such calls are counted, and so are the calls that need a
continuation's frame. At every 400th the stack is emptied: the continuation
is captured as `call/cc` does, everything on the stack is left by a throw,
and the call is made in the continuation re-entered. What the calls that
are over left there isn't in it. The count costs little: on eight small
programs ECL takes no longer than before. `QUASISCHEME_TAIL_CALLS` sets the
number, on any Lisp (QSM-3.2; "Tail calls on a Lisp that doesn't make them
so" in src/continuations.lisp).

Lisp code that calls a Scheme procedure and has more to do after must push
a frame (docs/continuations.md, "Frames for Lisp code") or be
`with-stack-kept`, or the rest of it would be lost with the stack. A loop
inside such a call, in a sort's comparison for one, still fills the stack.

## What a Lisp gets differently

Found by running the suites; each has a workaround where it's noted.
Characters aren't always `eq` to themselves (emacs-cl), so a table of them
is searched with `assv`: the reader's own of `#` syntax wasn't.

**CCL**

- `=`, `<` and `<=` of a NaN are true with float traps off (x86-64's
  `COMISD` sets the flags of both equal and below): `flonum-compare`,
  `src/numbers.lisp`.
- A Lisp error that begins as a hardware trap (`(car 5)`) turns the float
  traps on again for the thread: `disable-float-traps` turns them off in a
  callback, where the kernel remembers them.
- Converting a rational past the largest double signals an overflow
  whatever the traps say: `real-double`.
- `(funcall #'f x)` is `(f x)` before compiler macros are looked for, so a
  compiler macro whose slow path is that expands forever; ECL does the same.
  The slow path is a call declared `notinline` there.
- `(apply f)`, with no list, is an error of the whole form's when it's
  compiled: cp0 writes it another way.
- Dividing a float by an integer past the largest double, or the reverse,
  signals an overflow; ABCL does the same. (Not worked around: `/` is
  Lisp's own.)
- `digit-char-p` knows ASCII's digits only: `decimal-digit-value`.
- `defvar`'s and `defmacro`'s compile-time effects happen in
  `compile-file` only: `process-compile-time`, `src/interop.lisp`.
- A shift by 2^60 is an attempt at 2^57 bytes, and running out of memory
  isn't an `error`: `shift`, `src/r6rs/arithmetic.lisp`.

**ECL**

- The least fixnum divided by -1 is itself: `exact-truncate` and its like.
- `(funcall '#<function> x)` isn't callable by the evaluator:
  `call-literal-functions`.
- `phase` of a negative real is minus pi: `scheme-angle`.
- A weak hash table read by two threads at once can crash the process, so
  the ones all threads use are `make-shared-hash-table`'s.
- A file name can't have a `*` in it.
- trivial-cltl2 has nothing for ECL, nor for ABCL: `lexical-variable-p` and
  `local-function-p` read their environments.
- Programs are evaluated as bytecode, and libraries, when cached, are
  compiled through C: a call of GCC takes a third of a second for the
  smallest procedure, and R6RS's `base` tests, with 2,000 of them, took ten
  minutes instead of one and a half. A procedure past what a bytecode jump
  reaches goes through C too: `evaluate-in-ecl`.
- GCC took three minutes over psyntax's image, one C file of 8 MB, with
  ECL's usual flags; it takes one with `-O1` and no debugging information.

**ABCL**

The table's figures are from before tail calls were counted there (QSM-3.2), and
most suites have grown since. The continuation suite, which now runs its cases
twice, hadn't finished after 40 minutes, for the most part compiling. Taking ABCL
further is QSM-3.13, for later.

- A fixnum past 255 or below 0 isn't `eq` to itself, so `eq?` on numbers says no
  (as R7RS allows); `equal?` asks `eql`.
- `sqrt` ignores the sign of a negative number's zero imaginary part.
- Writing to a closed string port isn't an error.
- An array of 16-bit integers or of complex numbers is one of anything
  (`upgraded-array-element-type`), so SRFI 4's and 160's vectors of those
  aren't told apart.
- float-features turns on the overflow and underflow traps it's asked to
  mask: `call-with-ieee-arithmetic` sets the modes itself.
- A shift by 2^31 or more is a Java exception, which ends the thread: `shift`.
- An `eq` table hashes a cons by its contents, four deep, so a table of deeply
  nested lists is slow, and a list changed while it's a key can be lost.
- In a very large procedure, two uses of one quoted list may be two lists
  (two of R6RS's `base` tests; not in small ones).
- An environment variable can't be set, and a wait on a condition variable
  that timed out says that it was notified (the two of SRFI 18's and 170's
  tests that fail).
- The clock ticks every millisecond (the optimizer's test).

## What needs SBCL

References to SBCL's packages (`sb-ext:`, `sb-sys:`, …) by part of the source.
Those outside a feature conditional are counted by `scripts/check.sh`, and
that count may only fall.

| part | references | without SBCL |
|---|---:|---|
| the compiler's core and its passes | 75 | portable: SBCL's sizing of compile jobs, immutable data, names on procedures |
| continuations | 105 | portable frames, pushed as vectors ([continuations.md](continuations.md)); SBCL reads the control stack instead |
| `src/sbcl-*.lisp`: VOPs, compiler patches | 390 | not loaded; the code they speed up is ordinary Lisp |
| R6RS and R7RS libraries | 27 | portable: records are structures of a vector, clocks are Lisp's |
| SRFIs | 18 | portable, through bordeaux-threads, usocket and osicat |
| Chez mode | 119 | loads and runs its reports' tests; Chez's own system calls (`foreign-procedure`, processes) are SBCL's |
| the REPL's line editor | 49 | the plain REPL |
| the command, `bin/quasischeme` | 44 | not yet: it's a saved SBCL image (QSM-3.5) |
| Guile mode | 1,049 | SBCL only: the VM is VOPs, ports and processes are `sb-posix` |
| libguile | 200 | SBCL only: alien callbacks |
| Racket mode | 686 | SBCL only: threads, ports and the FFI are written on SBCL's |

Guile's and Racket's modes could move to CFFI, osicat and
bordeaux-threads a file at a time; whether that's worth it is QSM-3.6.
