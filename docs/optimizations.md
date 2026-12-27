# Optimization: what's done, what could be, and how it could be chosen

Quasischeme's output is meant to stay readable: a Scheme procedure
becomes a Lisp function a person could have written, and SBCL does the
optimizing. This document lists what the translator already does for
speed and the ideas that remain, with each one's status and an example
of where it would help. Most of the ideas are for a later major version.
The aim throughout is to make the output faster by *adding*
declarations and knowledge, not by restructuring the code into
something unrecognizable.

Where speed stands (2026-12-23): ecraven's r7rs-benchmarks (bench/)
run at 1.14× Chez Scheme's time as a geometric mean, with full
continuations, measured side by side on one x86-64 machine against Chez
with its native procedures (1.41× on 2026-10-26, on another machine; the
0.96× in bench/RESULTS.md's first tables is on an M4 against Chez with
Akku's R7RS libraries, which are slower than its own procedures). "Summary", at the end, lists what is
done and what isn't.

## What the translator does now

| technique | where | what it does |
|---|---|---|
| definitions as `letrec` | `definitions-as-letrec`, src/psyntax.lisp | A body's definitions (a program's or library's too) bound once to lambdas become one `labels`, so calls between them are direct calls, not `funcall`s through boxed variables. |
| hoisting big bodies | `hoist-definitions`, src/psyntax.lisp | A top-level form too big for SBCL as one code object has its definitions hoisted into top-level ones, compiled one by one. |
| inline boolean tests | `truep`, src/core.lisp | A Scheme `if` on a value that isn't already a Lisp boolean is an inline `eq` test, not a call, against `#f` as a constant of the code (see idea 7). |
| inline arithmetic | `def-arith`, src/numbers.lisp | Two-argument `+`, `-`, `*`, the comparisons, `quotient`, `remainder`, `modulo` and `zero?` have an inline fixnum (and flonum) case before the generic one. Inexact complex arithmetic has typed parts. |
| open-coded primitives | src/builtin.scm | `car`, `vector-ref`, `string-ref` and the like become `(car (the cons x))`, `(svref (the simple-vector v) i)`: one type check, then the machine instruction. |
| inline host primitives | `*inline-primitives*`, src/psyntax.lisp | Compiler macros for procedures defined in the runtime (the bytevector accessors, the two-argument string comparisons, R7RS record accessors on a record of exactly their type, the flonum, fixnum and bitwise operations, flonum vectors) that keep the common case inline and call the full procedure otherwise. |
| inline Racket primitives | src/racket/linklet/inline.lisp | The same for what only Racket has: `add1`, `unbox`, fxvectors, and the operations of a `struct` the linklet compiler recognizes, on a plain instance of exactly that type. |
| strings and text ports | src/strings.lisp, src/char-ports.lisp | Loops over the strings' own characters (`memmove` for long copies), ASCII case mapping and UTF-8 without the general procedures, characters read from and written to SBCL's stream buffers inline, and `display` and `write` of strings and fixnums without the printer. Each has a portable version. |
| `call-with-values` | `sink-consumer`, src/cp0.lisp | The consumer goes where the producer returns its `values`, through its `begin`, bindings and (for a small consumer) `if`. An iteration of Racket's `for` then needs no closure and no frame. |
| continuation analysis | `find-safe-procedures`, `escape-call/cc-p`, src/continuations.lisp | Calls that can't reach `call/cc` aren't capture sites; a `call/cc` used only to escape is a Lisp `catch`. With full continuations, `fib` compiles to the same code as without (docs/continuations.md, "What makes it fast"). |
| shared compiled lambdas | `canonical-lambda`, src/psyntax.lisp | Macro transformers of the same shape are compiled once, with their constants as arguments. |
| compiled library cache | src/library-cache.lisp | Libraries are expanded and compiled once and loaded as fasls after that; SBCL's `compile` is about 90% of importing a library. |
| size limits | `*inline-arithmetic-limit*`, src/psyntax.lisp | Very big forms are compiled without inline arithmetic, which SBCL can't handle at that size. |

The policy is SBCL's default (`speed 1`, `safety 1`, `debug 1`),
except that full-continuation code is compiled with
`(sb-c::insert-debug-catch 0)` (`*full-policy*`, src/continuations.lisp).
`--continuations=escape` is the one speed option the user chooses
today.

Here is `fib`, as the translator writes it (identifiers simplified):

```lisp
(labels ((fib (n)
           (if (qs:scheme< n '2)
               n
               (qs:scheme+ (fib (qs:scheme- n '1))
                           (fib (qs:scheme- n '2))))))
  #'fib)
```

and a loop over a vector:

```scheme
(lambda (v)
  (let loop ((i 0) (acc 0.0))
    (if (= i (vector-length v))
        acc
        (loop (+ i 1) (+ acc (vector-ref v i))))))
```

```lisp
#'(lambda (v)
    (prog (i acc)
       (psetq i '0 acc '0.0d0)
       (go loop)
     loop
       (if (qs:scheme= i (length (the simple-vector v)))
           (return acc)
           (progn
             (psetq i (qs:scheme+ i '1)
                    acc (qs:scheme+ acc (svref v i)))
             (go loop)))))
```

The ideas below are judged against code like this.

## Ideas

Each idea has a status: **done**, **partly**, or **not started**. For
each, an example shows where it would help.

### 1. A chosen optimization level (partly: which passes run, not SBCL's policy)

Every other idea fits under a level the user chooses. A level would map
to an SBCL policy and switch the more aggressive transformations on.

| level | SBCL policy | meaning |
|---|---|---|
| 0 | `(debug 2) (safety 3)` | debugging: full backtraces, every check |
| 1 (default) | today's | safe, with every error Scheme requires |
| 2 | `(speed 2) (debug 0)` | safe, fewer frames in backtraces (about 8% on the call-heavy benchmarks, ROADMAP section 1) |
| 3 | `(speed 3) (safety 0)` | unsafe, as Chez's `optimize-level 3`: a wrong type is undefined behavior, not an error |

How it could be chosen:
- on the command line, `--optimize-level=N`;
- per library or program, by a declaration form in a library of our
  own, `(import (quasischeme optimize))` then `(declare-optimize-level
  3)`, in the body it applies to;
- by each mode's own mechanism, which the modes already accept and
  ignore: Chez's `optimize-level` parameter and `(optimize-level 3)`
  in `compile-file` (src/chez/top-level.scm has the parameter, with no
  effect), and Guile's `-O0`…`-O3` to `guild compile` and
  `%auto-compilation-options`;
- from Lisp, a special variable, as `qsx::*full-continuations*` is
  now.

The level is part of the library cache's key, as the continuations
mode is.

Unsafe code has to stay unsafe only where it was asked for: a level-3
library calling a level-1 library mustn't remove the second one's
checks. Since a level is a policy around a form, this falls out of how
the translation is compiled.

### 2. Records as one object (done, October 2026: see the Plan, item 7)

A record is now a struct holding a vector of fields: two allocations,
and an extra indirection on every field access (`gcbench` 2.1×). A
record type could instead be a `defstruct` of its own (or one SBCL
instance of the right length), so `(point-x p)` would compile to a type
check and one load, and SBCL's `typep` of the struct would be the
predicate.

```scheme
(define-record-type point (make-point x y) point? (x point-x) (y point-y))
(define (norm2 p) (+ (* (point-x p) (point-x p)) (* (point-y p) (point-y p))))
```

`norm2` does four field accesses; each now costs two dependent loads
and a type check of the rtd.

Complications: R6RS's procedural record layer, record-type inheritance
(SBCL's `:include` covers single inheritance, which is all R6RS has),
nongenerative types redefined at the REPL, and Chez's and Guile's
reflection on record types (src/chez/, src/guile/ structs and vtables).

### 3. Cross-form and cross-library knowledge (partly)

Inside one top-level form, a known procedure is called directly and its
safety for continuations is known. Across forms (the REPL, or a script's
top level with hoisted definitions) and across libraries, a call goes
through the variable, is a capture site if the callee is unknown, and
can't be inlined. Racket's schemify keeps "known" information per
library export (a procedure of N arguments, a constant, a struct
accessor) for exactly this.

What it would take: the library cache records, for each export, what
the translator learned (known procedure, its arity, whether it's safe
for continuations, whether it's a record accessor or predicate, a small
body to inline). An importing library then uses that.

```scheme
(library (geometry) (export square) (import (rnrs)) (define (square x) (* x x)))
(import (geometry))
(define (sum-squares l) (fold-left (lambda (acc x) (+ acc (square x))) 0 l))
```

*Done 2026-12-23 (QSM-0.31, src/cplibrary.lisp)* for libraries: a
library's small procedures that aren't recursive (60 conses), its
immediate and symbol constants and its record types' operations are noted
on its variables' locations, written in its fasl, and used by cp0 in
whatever imports it. `square` here is `(* x x)` in the lambda. Across the
forms of a REPL or a script nothing is, as those can be defined again.

### 4. Type inference into declarations (partly: cptypes, typed loop variables)

Chez's `cptypes` pass learns types from predicates and from the
primitives' result types, and drops checks it has made redundant. Ours
could emit `(declare (type ...))` and `the` forms, which SBCL uses for
its own unboxing and dispatch. The code stays the same code, with
declarations added.

```scheme
(define (count-to n)
  (let loop ((i 0) (s 0))
    (if (fx<? i n) (loop (fx+ i 1) (fx+ s i)) s)))
```

`fx<?` and `fx+` already imply fixnums, and an R6RS `fx+` that
overflows must raise, so `i` and `s` can be declared `fixnum` and the
loop compiled without the generic case. With generic `+`, a variable
initialized to a fixnum and only incremented by a fixnum isn't
necessarily a fixnum (it can overflow to a bignum), so inference has to
stop there; at level 3 it could assume it.

Flonums profit most: `(fl+ acc (flvector-ref v i))` in a loop could keep
`acc` an unboxed `double-float`, where now each iteration allocates a
boxed one. In the vector loop above, `acc` starts as `0.0` but the
vector's elements are unknown, so nothing can be declared without
type-checking `(vector-ref v i)`.

### 5. `dynamic-extent` (partly done, October 2026: cpdx)

Rest-argument lists that don't escape, and closures passed to
`for-each`, `map`, `vector-for-each` and the like that the procedure
can't keep (the continuation analysis already knows which primitives
these are), could be declared `dynamic-extent` and allocated on the
stack.

```scheme
(define (sum . xs) (apply + xs))
(define (print-all l port) (for-each (lambda (x) (write x port)) l))
```

Done (src/cpdx.lisp, the third pass of OPTIMIZE-CORE, so every mode's
core forms get it): a lambda passed to a primitive that only calls it
during the call (`map`, `for-each`, `vector-for-each`, `filter`,
`call-with-values`, ...) is declared `dynamic-extent` when neither its
body nor the call's other arguments can capture a continuation; a rest
list is when the lambda's body can't capture and only reads the list
(`car`, `null?`, `length`, `cdr` read in turn). Not yet: a rest list
passed on to a loop or to `apply` (as in `sum` above: `apply`'s
procedure may keep its rest list), and procedures defined in Scheme
rather than as host primitives (Guile mode's `map` is boot-9's).
Why "can't capture": a continuation captured while the object is live
copies frames that refer to it, and re-entered after the call returned
they would refer to a stack that is gone. A first version that checked
only the lambda crashed four SRFI tests: in `(map (lambda (p) ...)
(permutations ...))` the closure, made before the other argument ran,
was live across that capturing call.

Effect: none measurable on bench/ (geometric mean within run-to-run
noise; few of its loops pass closures to `map`); 2-3% on a loop that
does nothing but call `map` with a closure, since SBCL's nursery
allocation is already cheap. `QUASISCHEME_CPDX=0` turns it off,
`closures` or `rest` keeps one kind; `QUASISCHEME_OPTIMIZE_STATS=1`
prints, at exit, how many forms each pass handled and what cpdx marked.

`xs` and the closure over `port` are each heap-allocated today.

### 6. Scheme-level inlining and constant folding (partly: cp0)

Chez's `cp0` inlines small procedures, folds constants and removes dead
code before compiling. We rely on SBCL for this, which works inside a
`labels`, but SBCL inlines a local function only when it's called once
or declared `inline`. Declaring small known procedures inline in the
`labels` (within a size budget) would get most of `cp0`'s benefit
without a pass of our own.

```scheme
(define (square x) (* x x))
(define (dist2 x y) (+ (square x) (square y)))
```

`square` is a `labels` function, called twice from `dist2`, so it isn't
inlined; declared `inline`, it would be.

**Small `labels` functions inline (done, October 2026).** In each
`labels` the translator writes, the functions of at most 40 conses that
can't reach themselves through the others are declared `inline`
(`inline-small-labels`, src/psyntax.lisp). On 16 of the r7rs-benchmarks,
best of two runs each way, it's 7% faster as a geometric mean: `simplex`
1.83 → 1.10 s, `earley` 1.26 → 0.98, `mazefun` and `puzzle` 18%. No
benchmark was consistently slower; `paraffins` and `conform` vary as
much from run to run as between the two.

### 7. Boolean results (partly)

`truep` is now an inline `eq` test, so a test whose value is a Scheme
boolean costs a comparison. It and `true?` compare with `#f` as a
constant of the code that uses them (`load-time-value`), not by reading
the special variable `qs:false`, which on arm64 cost two dependent loads
and a check that it's bound on every test (October 2026): `puzzle` went
from 71 to 45 billion instructions, `triangl` from 37 to 27, `browse`
5% fewer, `nqueens` and `matrix` 3-4%. A procedure known to return a CL boolean,
`null`, `consp` or one that only ever returns `#t`/`#f`, could be used
as a Lisp test directly. The gain is small since the test went inline;
it matters in predicates called in tight loops.

### 8. Faster compilation (partly: the library cache, QUASISCHEME_EVALUATOR)

A different direction: importing a library spends about 90% of its time
in SBCL's compiler. At level 0, or for code run once (a program's top
level, a REPL form), the translation could be evaluated by SBCL's
interpreter (`sb-eval`, or `sb-fasteval` where the SBCL was built with
it), or compiled with `(compilation-speed 3)`. The library cache
(done) already covers libraries loaded more than once.

### 9. Continuation frames for Lisp code (partly)

Already per form: calls that can't capture aren't sites (done).

**Across top-level forms in Guile mode (done, October 2026).**
- A top-level definition whose lambda can't capture is wrapped in
  `%note-safe`, which records the procedure in `qsx::*safe-functions*`
  when the definition runs, including when it's loaded from a cached
  fasl.
- `qsx::*safe-operator-hook*` lets a language mode say when an operator
  form the transformation can't see into is safe. Guile mode's says so
  for `(%guile-ref site)` in two cases:
  - the site's variable holds a recorded procedure, in a declarative
    module (bound once, as Guile's own compiler assumes);
  - it holds a primitive that calls no procedure: a host primitive the
    transformation knows doesn't, or one of Guile mode's whose
    parameters include none named as procedures (`proc`, `thunk`,
    `less`, ...).
- A call of such an operator isn't a capture site, and the operator
  counts as safe when passed to `map` and the like.
- The effect: Guix's package definitions call record constructors from
  other modules. Before, each of those calls was a site, and the
  transformation made a package's code about ten times bigger: `hello`
  went from 808 conses of core to 6,527 transformed.

**Across libraries in the psyntax modes (R6RS, R7RS, Chez; done,
October 2026).**
- A library's exports are locations psyntax makes for it: gensyms,
  assigned once by its invoke code, and immutable (R6RS requires it). The
  library cache marks them as it installs the library
  (`mark-library-locations`, src/continuations.lisp).
- When the invoke code assigns one a procedure that can't capture,
  `find-safe-locations` marks the location safe, and the cache writes
  that into the library's fasl, so it holds when the library is loaded
  from the cache in a later session.
- An importer's call of a safe location isn't a capture site. A loop in a
  program calling a one-line procedure from a library, 30 million times,
  went from 0.29 s to 0.07 s.
- A REPL's or a script's top-level variables are left out: they can be
  defined again.

**At psyntax's top level (Chez mode, R5RS and the earlier reports, the
REPL; done, October 2026).**
- There a definition's variable is a location that can be defined
  again, so `(define (fib n) ... (fib (- n 1)) ...)` calls whatever the
  location holds, and each such call was a site: Chez mode's `fib` ran
  at 3x R7RS mode's time.
- psyntax evaluates the defined lambda by itself (`eval-core`) before
  it assigns the location, so the transformation doesn't see the
  definition. While `eval-top-level` runs, a lambda that calls exactly
  one location with no value yet (a new definition's own, unless it
  calls a procedure defined later) is made W, F and M as Guile mode's
  definitions are (`guard-top-level-self-calls`, src/continuations.lisp).
  W reads the location only if it has a value: if the guess was wrong,
  W never finds the location holding it, and runs M, the lambda as
  written.
- The same corner case as in Guile mode: a continuation captured in a
  procedure the location was changed to during a call of F, by F's own
  extent, can't be re-entered after that call returns (an error says
  so).
- Chez mode's `fib` went from 209 to 69 billion instructions (35 to 13
  billion cycles), `tak` from 92 to 40; R5RS mode's the same.

What remains:
- procedures passed into the runtime's higher-order primitives that
  aren't open-coded (`sort`, `hashtable-walk`), which use the
  frame-aware versions whenever the procedure passed might capture.

## Plan (2026-10-18): a Chez-style optimizer between psyntax and the translator

Chez runs cp0, cpletrec and cptypes on its core forms; we hand psyntax's
core forms straight to the translator and rely on SBCL, which can't see
through our generic calls. The user approved this list, in this order:

1. **cp0: inlining, constant folding, copy propagation, dead code**
   (idea 6, extended) on core forms, so every mode gains: R7RS and Chez
   libraries, Racket linklets after lowering, Guile's Tree-IL. Library
   definitions are immutable, so their small procedures can be inlined.
   For Guile, running Guile's own `peval` on Tree-IL first is a cheap
   step. *First pass done 2026-10-18* (src/cp0.lisp): it runs on
   every core form, whatever made it; `QUASISCHEME_OPTIMIZE=0` turns
   it off, `1` runs cp0 alone, `2` (the default) adds cptypes, and
   `QUASISCHEME_OPTIMIZE_TRACE=1` prints each form before and after.
   The library cache's signature records a level other than 2.
2. **cptypes: type recovery** (idea 4): facts from predicate tests and
   result types (`(pair? x)` → `car` unchecked; fixnum loop counters;
   `fl` results are flonums), emitted as `truly-the`, typed bindings or
   specialized primitives. *First pass done 2026-10-18, with 1*
   (src/cptypes.lisp). *2026-10-19:* expressions as well as variables:
   a generic operation's result cptypes knows is a flonum or fixnum is
   wrapped so (`%cp-assume-flonum`) where another operation takes it or
   a let binds it. cp0 also, since then: an `or` or `and` in a test is
   two tests, with no temporary (`(if (or (null? l) (null? (cdr l))) l
   ...)`), and `(car (cons a b))`, `(cdr (cons a b))` and `(apply f
   (list a ...))` are simplified.
3. **Unboxed flonums**: flonum-typed loop variables declared
   `double-float`, so SBCL keeps them in registers (fibfp, mbrot,
   nucleic, fft, ray box every intermediate). *Done 2026-10-19*
   (DECLARE-LOOP-TYPES, src/cptypes.lisp): the translator makes a loop a
   PROG; a PROG variable every value assigned to which is of one type
   (a literal, a value cptypes marked, what `fl+` or `fx+` returns) is
   declared so. It applies where the types are known from the program:
   bench/'s flonum benchmarks start their loops from values `read`
   returns, so their types are unknown, and their instruction counts
   didn't change; run-time tests choosing a specialized copy of a loop,
   a *flonum version*, came next (ADD-TYPED-VERSIONS). *2026-12-23*
   (QSM-0.30): *fixnum versions* of loops and recursive procedures that
   step a parameter by a constant. In one the parameter is a fixnum, and
   the test before a call is that the step stays one, which a test in the
   program often shows: `(< n 2)` false makes `(- n 1)` and `(- n 2)`
   fixnums, so fib's version tests nothing. The procedure itself is left
   for other numbers, and for what comes after an overflow. sumfp, a
   flonum loop, had read a special variable at each turn's test, and
   takes a seventh of its time.
4. **Closed world**: in a `--compile` executable, and inside a library
   body, top-level definitions are constant, so calls between them are
   direct `labels` calls without capture frames; "may capture"
   summaries across the program or library extend the self-call guard
   (idea 9; src/continuations.lisp) to every known call. Outside those,
   the same is the opt-in "declarative top level" (pending: a flag, an
   environment variable or an importable declaration). R6RS and R7RS
   programs and libraries were already one letrec. *Done 2026-10-19 for
   `--compile` at the late-bound top levels* (Chez scripts, R5RS and the
   older reports; CLOSE-TOP-LEVEL, src/cpletrec.lisp): a procedure
   defined once and never assigned is bound in a letrec around the
   file's forms, its global still defined; `fib 32` in a compiled Chez
   script 56 ms to 20 ms. `QUASISCHEME_CLOSED_WORLD=0` turns it off.
5. **Escape analysis** (idea 5): `dynamic-extent` for closures and rest
   lists that don't escape (a lambda passed to a known `for-each`,
   `map`, `vector-for-each`; `apply`'s lists); closures with no free
   variables lifted, so making one allocates nothing. *First pass done
   2026-10-19* (src/cpdx.lisp; idea 5 above): closures passed to
   primitives, and rest lists only read. SBCL already makes a lambda
   with no free variables once, so lifting isn't needed.
6. **cpletrec**: `letrec`, named `let` and internal defines of lambdas
   as `labels` everywhere, without letrec checks when the inits are
   lambdas (Racket's linklet compiler does this already). *Done
   2026-10-19* (src/cpletrec.lisp, the first step of OPTIMIZE-CORE):
   lambdas were `labels` already; now a body's other definitions are
   nested lets, each bound once, as soon as what its init refers to is
   bound, instead of variables assigned in order, so SBCL can infer
   their types. `QUASISCHEME_CPLETREC=0` turns it off. Inside a
   full-continuation state machine variables live across capture sites
   are assigned again, so it helps code with no capture sites. It made
   SRFI 14's library body one machine, inside which a million-deep
   recursive merge then overflowed the stack; the merge is a loop now.
7. **Representation**: records as one object (idea 2); boxes only for
   assigned variables a closure captures. *Records done 2026-10-19*
   (src/r6rs/records.lisp): a record is one SBCL instance with its
   fields after the type slot (`%make-instance` at the full length), and
   R7RS constructors build it without a vector; `gcbench` 14% fewer
   instructions.

Where: 1, 2, 3, 5 and 6 are one new pass on core forms (after psyntax,
before the translator); 4 is src/continuations.lisp; 7 is the record
runtime (src/r6rs/). Each must keep every mode's conformance suites
passing.

## VOPs: faster code from SBCL (October 2026)

An optional layer, `src/sbcl-vops.lisp` and, for x86-64,
`src/sbcl-vops-x86-64.lisp` (system `quasischeme/fast`),
loaded by `bin/quasischeme`'s build after everything else: it changes how
SBCL compiles the code compiled at run time (programs, libraries,
`--racket`'s linklets), never the runtime's own or a bootstrap's.
`QUASISCHEME_FAST=0` turns it off for a process; code compiled with and
without it is as correct, and goes together, so no cache is keyed by it.
For SBCL on arm64 (written against 2.6.9) and on x86-64 (2.6.10), whose
internals it uses; elsewhere it does nothing. On x86-64 it uses only the
baseline instruction set: compiled code is cached and saved in
executables, which may run on another processor, and nothing here would
gain from a newer one.

- **Small stack vectors inline.** A site's frame is a `dynamic-extent`
  `(vector ...)`, which SBCL compiles on arm64 to a call of the assembly
  routine `allocate-vector-on-stack`, a zeroing loop, whatever the
  length. With a constant length of at most 60 words it is now the same
  instructions inline. Instructions retired: `lattice` 11% fewer in
  R7RS and Racket mode, `ctak` 2-3%, `peval` and `parsing` 1-2%; `fib`,
  `destruc`, `gcbench` the same.

SBCL's compiler is also patched for big generated code
(src/sbcl-compiler.lisp, SBCL 2.6.10 only): `sb-c::select-tagging` and
`sb-c::map-all-dests` keep what they have seen in sets that become hash
tables as they grow, not in lists searched with `memq`, which made
compiling a function of thousands of local functions quadratic, and
`sb-c::assignment-group` visits each function once: it was cubic in the
local functions that tail call each other. In
src/continuations.lisp, `free-lexicals` counts bound variables in a
table for the same reason (a body of thousands of definitions).

## Deep recursion and the return-address stack (2026-10-25)

A list recursion 500 calls deep took 3.3 times the cycles of the same
work 10 deep, at the same instruction count, in SBCL and in C alike;
Chez Scheme took no more. The processor predicts `RET` from its stack of
return addresses, a few dozen deep, and every return past that
mispredicts, about 20 cycles each on an M4. Chez's code returns by a jump
to the frame's return address instead. So, in the fast layer
(src/sbcl-vops.lisp), a function that calls itself in exactly one place
that isn't a tail call, and makes no tail call of another function,
calls itself by `ADR LR` and `B`, which push nothing on that stack. Each
of its returns compares the return address with that call's and branches
straight back there if they're equal, else `RET`s to its caller, which
the undisturbed stack predicts. By cycles, interleaved, against
`QUASISCHEME_SELF_CALLS=0`: ack 0.39, divrec 0.59, primes 0.62, fft
0.93, the rest within 2% (mazefun 2-6% more).

What didn't work:
- Every return of such a function by `BR LR`, predicted by the
  indirect-branch predictor: the same gains, but nboyer 25% and peval 8%
  more cycles, where most returns go to callers elsewhere.
- Choosing `BL` while the recursion is shallow, by the return addresses
  of the frames 1, 4 and 16 calls up: nothing measurable saved.
- The first version allowed a tail call of another function: its `RET`
  to a return address never pushed mispredicts, and so does every
  return after it. sboyer's `rewrite-args`, which ends in a tail call of
  `scons`, took 40% more cycles. The generic arithmetic's slow-path
  calls (`generic+`, ack's `(+ n 1)` on a bignum) are allowed.

**On x86-64** (2026-12-23, src/sbcl-vops-x86-64.lisp) the same functions
do the same, and the layer's other parts are there too:

- The call is `LEA r, [RIP+back]`, `PUSH r`, `JMP`. A return compares its
  address with `back` after `LEAVE` and jumps there if they're equal; an
  equal comparison clears the carry flag, which is how SBCL says that one
  value is returned. (ack 3 10) in Lisp went from 372 to 92 ms.
- A fixnum sum is `ADD` on the tagged words and `JO`. The bignum of an
  overflow is the sum with the carry rotated in, `RCR r, 1` (after `CMC`
  for a difference, whose borrow is the sign's complement).
- The frame pointer after a local call is `LEA RBP, [RSP+size]`. On the
  Xeon measured, fib gained a quarter and tak 3%: its store forwarding
  hides most of the wait that cost tak half its time on an M4.
- Stack sites are marked by a NOP after the call (docs/continuations.md).

BMI2's shifts (`SHLX`, `SARX`) would save an instruction or two in a
variable shift; with the run-time check of the processor that they'd
need, nothing.

**Collections and the control stack.** On arm64, SBCL zeroes the whole
unused part of every thread's control stack at every collection
(`scrub_thread_control_stack`, from the stack pointer to the guard page).
With the command line's 256 MB stack, a nursery collection took 7.9 ms,
against 0.3 ms with a 2 MB stack. The finalizer thread, started before a
program runs, has a 256 MB stack too. Restarting it with 8 MB brought a
collection to 6.1 ms, but isn't kept: SBCL frees a thread's memory by
the current stack size, so raising the size again (as `--compile` does
before saving its image) unmapped the wrong length, a memory fault. A
smaller main stack would limit recursion depth. This is why a smaller
nursery costs more, as "Tried and not kept" records: each collection
carries a fixed 6-8 ms.

## Three slow paths found by profiling (2026-10-26)

By instructions retired on the r7rs-benchmarks, before and after:

- **scheme, 153G to 81G.** cpletrec makes the program's body one form,
  of 53,000 conses. Past 50,000 a form was compiled without SBCL's
  constraint propagation (`*constraint-propagation-limit*`, set for
  Typed Racket's linklets, whose constraint sets took over 3 GB). Without
  it, SBCL compiled each frame's `(vector ...)`, declared
  dynamic-extent, as a full call of `VECTOR` consing on the heap. A
  form that `eval-compiled-or-interpreted` compiles (a program, a
  script, the REPL's) now keeps propagation up to 200,000 conses
  (`*eval-constraint-propagation-limit*`). This one took 80 MB and 7%
  more to compile. Linklets and other `compile-file` chunks keep 50,000.
- **compiler, 63G to 51G.** Its program is hoisted into globals, and a
  `set!` of one (`qs:set!-aux`) went through `CL:SET`'s checks (package
  lock, constant, declared type), then `setf symbol-function` or
  `fmakunbound`, which update SBCL's information on the name. A compiler
  macro now stores a known symbol, declared special where it is
  assigned, and sets the function cell through its fdefn.
- **matrix, 35.5G to 33.1G.** With full continuations, `map` and
  `for-each` of several lists made a list of the cars and one of the
  cdrs at each step. Two lists, the usual case, have their own loops.

matrix is otherwise the cost of capture sites: its procedures call
`coef-+` and `coef-*` passed in as arguments, so every call is unknown.
With `--continuations=escape` it retires 22G instructions against 35G.
Chez's cp0 wouldn't specialize `make-row-reduce` either (it is far past
cp0's size limit); Chez's unknown calls are just cheap.

## Slow calls found by profiling every benchmark (2026-12-25)

QSM-0.49 ran all of r7rs-benchmarks under `sb-sprof` for the procedures of
ours that programs wait on: `(void)`, a vector's type tested at each access,
`positive?` and other arithmetic of one argument, `(* 2 x)` on a flonum, `assq`.
They're open-coded now, or known to the optimizer; 5% on average, `puzzle` 38%.
notes/QSM-0.49.md says what was found.

## Run time against upstream Racket (October 2026)

By instructions retired, Racket mode's over upstream Racket's on the same
programs (r7rs-benchmarks' Racket versions, warm), before and after:
`lattice` 2.48 to 2.16, `parsing` 2.07 to 1.80, `gcbench` 2.14 to 1.68,
`peval` 1.58 to 1.55, `destruc` 1.53 to 1.28, `nqueens` 1.29 to 1.23,
`fib` 1.22, `tak` 1.20 to 1.13. What did it:

- the stack-vector VOP above (sites' frames);
- a struct instance one object, made by `%new-instance` inline
  (`gcbench` 21%);
- primitives a sweep of 10M calls each found slow, by a factor of ten
  to a hundred: `char-alphabetic?` and the other character predicates
  (cl-unicode's property lookup by name, 13,000 instructions a call),
  `string-ci=?` (cl-unicode's full case folding; an ASCII character or
  string is now told by its code, src/r6rs/enums.lisp, src/rts.lisp), `string->number` of
  digits, `string->list`, `vector->list`, `format`'s `~a`, `length`;
- a mutable hash table's own lock in place of SBCL's synchronized
  tables' mutex (`hash-ref` 543 to 379 instructions);
- `*fstack*` always bound (so a site's read of it doesn't check), hash
  table operations not sites.

Tried and not kept: a smaller nursery (4-16 MB, to stay in the caches):
`gcbench` took 2-5 times the cycles, the collections costing more than
the misses saved.

What is left, by profile: a site costs about 60 instructions against a
plain call's 10 (the frame, the binding of `*fstack*` and the
binding-stack check; the body's closure is gone since, 11% of
`lattice`), most of `lattice`'s time; SBCL's
zeroing of new allocation regions (`__bzero`, 17-30% of `lattice` and
`gcbench`).

## Racket mode against Racket CS on 110 programs (December 2026)

`bench/workloads.py` times the programs of a published comparison on both,
on x86-64 Linux; `notes/QSM-0.22.md` has the figures. What was slow, the
largest gains first:

- **Nested loops** (`meteor`, 11 times Racket's time to about 1.1).
  `for*`'s inner loop returns no values and its outer one goes on in a
  `call-with-values` consumer. cp0 moves a consumer to where the producer
  returns, but gave up at a call of a loop. `returned-count` finds how
  many values a `letrec`'s procedure returns, when all its exits agree.
  `check-range` and `check-list`, which `for` calls first, end in
  `(apply raise-argument-error* ...)`, which counted as a capture site
  and made them ones; and `(variable-reference-from-unsafe?
  (#%variable-reference))` is folded.
- **A module's own procedures** were wrapped in `(racket:named 'f
  (lambda ...))` where they were bound, so no analysis saw a lambda:
  their calls were unknown calls and sites. The variable is bound to the
  lambda and named after (`unnamed-lambda`, `named-after`).
- **The second start ran slower code than the first.** What a linklet
  knew of its imports wasn't in its .zo, so if its machine code had to be
  compiled again it was compiled without it, and cached so.
- **Subtypes.** An accessor was inline only for an instance of its own
  type. A struct type has its ancestors in a vector, so that an instance
  of a subtype is told by one reference at a known depth. Types defined in
  a procedure's body are inline too.
- **Integer division** called a procedure even for fixnums, and
  comparisons passed as arguments (`(sort l <)`) went through the general
  case.
- **The nursery**, on Linux: SBCL collects after a twentieth of the heap,
  400 MB, so each page was new to the process, a page fault, and to the
  cache. 64 MB, more once more is live, and 2 MB pages took up to 40% off
  programs that allocate steadily. (On macOS smaller nurseries cost more
  than they saved: "Tried and not kept".)
  The nursery is also kept: SBCL gives free memory back to the system after
  a collection of more than its youngest generation, every few of them, and
  the next 64 MB were page faults again, at one and a half times the time.
  It does so now only after one of generation 2 or older (QSM-0.52: `deriv`
  and `cps-fib` a quarter faster, `gcbench` a third).
- **Immutable hash tables, parameters, byte-string ports**: tries whose
  hashes and shifts are typed, fixnum keys that are their own hash (so
  near keys share nodes), a parameter told by its code and not by a
  synchronized weak table, output bytes in a simple vector.

After stack sites on x86-64 (QSM-2.7b), which took a fifth to a third off
the programs that call unknown procedures in loops, the ones furthest
behind were taken in order again (QSM-0.23; figures in
`notes/QSM-0.23.md`):

- **Closures** (`lazy-sieve`, 3.8 times Racket's time to 1.9; `kanren`,
  the metacircular evaluators). A closure whose lambda calls something
  unknown, made in a procedure that does too, was two closures and a cell
  for each variable. It's one closure: docs/continuations.md, "Closures
  made in a machine". On x86-64 its stores need no GC card marks
  (src/sbcl-compiler.lisp), which were a third of making it.
- **`+`, `-`, `*`, `max` and `min` as values** (`scheme-i`, `scheme-c`):
  `(f a b)` with `f` one of them made a list of its arguments and
  `reduce`d it. Two arguments are now taken as such.
- **A site's copies** (x86-64) go to the stack at once, not to registers
  that SBCL saves over the call and loads again after it for the mark.

What is left, over 2 times Racket's: deep recursion that isn't a loop
(`nfa`), where the code is as good as SBCL's calls allow: a return past
the processor's stack of return addresses is mispredicted, a frame is
200 bytes (a component's functions share one frame size), and a return
address is moved twice, against Chez's 24 bytes and no moves; `map` with
a procedure that may capture (`deriv`, `dderiv`); and reading numbers
from a string port (`sum1`).

## Interpreting instead of compiling (October 2026)

Much of what a mode evaluates runs once: a module's top-level forms, a
linklet's body, a REPL's input. Compiling it with SBCL costs more than
running it. `QUASISCHEME_EVALUATOR` (src/psyntax.lisp, `*EVALUATOR*`)
chooses, for every mode's top-level forms:

- `compile` (the default): SBCL compiles every form, as before (Guile
  mode still interprets forms that make no procedure, `trivial-core-p`);
- `auto`: a translated form that makes no closure (no `lambda`,
  `function`, `flet`, `labels`) is interpreted;
- `interpret`: every form is interpreted, and Racket mode doesn't
  compile linklets into its cache (it still loads the ones there).

SBCL's interpreter is sb-eval, or sb-fasteval in an SBCL built with
`sh make.sh --fancy --with-sb-fasteval --without-sb-eval` (Homebrew's
isn't); `:interpret` is whichever the image has, so nothing else
changes. Measured 2026-10-19 on SBCL 2.6.9, stock and built with
sb-fasteval, each building its own `bin/quasischeme`:

| run | stock (sb-eval) | sb-fasteval |
|---|---|---|
| Guile, five library modules, `QUASISCHEME_GUILE_CACHE=0`: compile | 2.0 s | 1.8 s |
| ... `auto` | 2.1 s | 1.8 s |
| ... `interpret` | 0.75 s | 0.78 s |
| Racket, `#lang racket/base` hello, cold cache: compile | 71 s | 70 s |
| ... `interpret` | over 900 s (stopped) | 212 s |
| Racket or Guile hello, warm cache, any setting | 2 s / under 1 s | the same |

So: interpreting pays where code runs once and little of it is called
afterwards (loading a Guile module without the cache, 2.7x faster with
either interpreter); it doesn't where the code is the hot path, as
Racket's expander is during a cold start: compiled, it expands
`racket/base` in 70 s; under sb-fasteval, which is about 4x faster than
sb-eval here, it takes 212 s. Interpreted procedures stay interpreted,
so `interpret` is for short scripts and one-off loads, not programs
that compute. `auto` gains nothing measurable in these runs: Guile mode
already interprets its run-once forms, and Racket's and the psyntax
modes' cold time is in compiling procedures, which `auto` compiles too.

## Summary: what is done and what isn't (2026-10-26)

Where speed stands: the r7rs-benchmarks at 1.41 times Chez Scheme's run
time (geometric mean over all 57, full continuations, measured side by
side on one machine against Chez 10.4 at `--optimize-level 2` with its
native procedures; startup and compiling not counted). 13 run faster
than in Chez, from 0.20 (`tail`) to 0.99 (`nboyer`); the slowest are
those that call unknown procedures in loops (matrix, lattice, ctak,
fibc, quicksort, cpstak, scheme, at 2.5 to 3.5).

**Passes on core forms** (OPTIMIZE-CORE: cpletrec, cp0, cptypes, cpdx),
against Chez's:

| Chez's pass | here | status | what is left |
|---|---|---|---|
| cpletrec | src/cpletrec.lisp | done | |
| cp0: inlining | cp0, `inline-small-labels` | partly | a call is judged by the lambda's size before (60 conses), not by the size it *becomes* (Chez's score): tried and left out, as it fires in 5 of 57 benchmarks and helps none for sure (notes/QSM-0.36.md) |
| cp0: a procedure that a call returns, inlined | INLINE-RETURNED, src/cp0.lisp (QSM-0.56) | done | `(let ((add2 (adder 2))) (add2 x))`, by walking the form again |
| cp0: a procedure passed to a loop called directly in it | src/cpspecialize.lisp (QSM-0.32) | done | copies for constant arguments; matrix's `coef-*` reach their calls through a record of closures, still unknown |
| cp0: folding, copy and constant propagation, dead code | cp0 | done | more primitives folded (strings, characters) |
| cp0: `or`/`and` in tests, `(car (cons a b))`, `call-with-values` | cp0 | done | |
| cp0: record procedures inlined | EXPOSE-RECORDS (src/cplibrary.lisp), the record runtime | done | for a record of exactly the type; a constructor with a parent's protocol is a closure's call |
| cptypes: predicates and results | src/cptypes.lisp | done | |
| cptypes: known procedures' parameters, from all their calls | cptypes, with clones of procedures that escape | done | |
| cptypes: known procedures' results | src/cptypes.lisp | done | |
| fixnum loop counters | cptypes: bounds from tests, and fixnum versions (QSM-0.30) | done | a step by more than a constant, as in `(+ i k)`; a recursion that's also a loop (`ack`), and an argument that's a call's result (`tak`) keep their tests |
| unboxed flonums in loops | `declare-loop-types`, flonum versions | done | complex numbers (`mbrotZ`) are boxed |
| unboxed flonums in expressions | `ADD-FLONUM-EXPRESSIONS`, src/cptypes.lisp (QSM-0.42) | done | flonums stored in a record are boxed |
| unboxed flonum results | `MARK-FLONUM-RESULTS`, src/cptypes.lisp (QSM-0.42) | done | a call in tail position returns what its caller's callee does |
| recursion that builds a list as a loop | src/cpmodcons.lisp (QSM-0.33) | done | recursion through `append` or arithmetic is a recursion |
| strings of ASCII at one byte a character | src/compact-strings.lisp (QSM-0.53, [compact-strings.md](compact-strings.md)) | done | from 256 characters; SBCL only |
| vectors of flonums unboxed while loops run | src/cpunpack.lisp (QSM-0.43, [flonum-vectors.md](flonum-vectors.md)) | done | a nest that calls an unknown procedure, or reaches a vector through another, stays boxed |
| dynamic extent (closures and rest lists on the stack) | src/cpdx.lisp | partly | rest lists passed to `apply` or a loop; procedures written in Scheme (Guile mode's `map`) |
| cpcommonize (merging similar lambdas) | src/cpcommonize.lisp | done | code size only |
| optimize-level 3 (unsafe) | | not started | idea 1 |

**The translator and the runtime:**

| idea | status |
|---|---|
| definitions as `labels`, closed world for `--compile` executables | done |
| open-coded primitives, inline fixnum and flonum arithmetic | done |
| boolean tests in line | partly (idea 7): procedures known to return a Lisp boolean aren't used as tests directly |
| records as one SBCL instance | done |
| knowledge across forms and libraries | done for libraries (idea 3): which procedures can't capture, small procedures, constants, record types; a bigger procedure is still a call through its variable |
| safe parameters (a parameter only given safe procedures isn't a capture site) | done (2026-10-26) |
| escape-only `call/cc` as a catch | done |
| the library cache, interpreting run-once code | done (idea 8: `QUASISCHEME_EVALUATOR`) |

**Code generation (SBCL, src/sbcl-vops.lisp, arm64 and x86-64):**

| idea | status |
|---|---|
| small stack vectors in line | done on arm64; SBCL does it itself on x86-64 |
| deep self-recursion without the return-address stack | done (2026-10-25) |
| the frame pointer after a local call from the stack pointer | done (2026-10-26), in functions with nothing on the stack above their frame |
| capture sites cheaper | done on SBCL/arm64 (2026-10-27) and x86-64 (2026-12-23): stack sites (docs/continuations.md) make no frame, and a capture reads the live variables from SBCL's own frames; a site is 4 instructions, not about 45. The portable sites, kept for other Lisps, no longer zero their frames |
| `x - 1` and `a + b` on fixnums in two instructions, not four | done: ADDS or SUBS (ADD or SUB on x86-64) on the tagged words and a branch on overflow (src/sbcl-vops.lisp, `QUASISCHEME_FIXNUM_VOPS=0` turns it off) |
| fewer spills around calls | not started (SBCL's register allocator) |
| an unsafe policy for level 3 | not started |

## Tried and not kept (October 2026)

Measured by instructions retired and cycles (`/usr/bin/time -l` on
macOS), which vary by well under 1% from run to run where wall-clock
times on a loaded machine varied by 2x.
- **One frame per call of a machine**, filled in by each site, in place
  of a stack vector per site: SBCL's sampling profiler charged
  `allocate-vector-on-stack` with a tenth of `lattice`, but the shared
  frame's stores carry GC card marks, and in a microbenchmark a site
  cost the same either way; `lattice` took 13% more instructions.
- **`(debug 0)`**, or `(speed 2) (debug 0)`, for the translated code:
  under 3% on `fib`, `tak` and `lattice` (full-continuation code already
  has `insert-debug-catch` off), and backtraces lose frames. Again in
  December 2026, for Racket linklets on x86-64: `combinators` 9% faster,
  `tak` 24% and `ack` 15% slower.
- **Bigger allocation regions** (`gencgc_alloc_granularity`, 32 KB to
  2 MB) for programs that allocate steadily: no difference.
- **A smaller nursery** (`bytes-consed-between-gcs`, 429 MB with the
  command line's 8 GB heap): 32-128 MB made `lattice` slower, by 3-75%
  in cycles; the collections cost more than the cache misses saved.
  Kept in December 2026 for Linux alone, where each new page is a fault
  ("Racket mode against Racket CS on 110 programs").
- **A site's body inline** when the binding stack isn't deep, rather than
  in a `dynamic-extent` closure, alone: about 0.5 ns of a site's 3-6 ns.
  Kept later in another form: a site's body is one call of a function,
  and `with-pushed-frame` makes it in line, giving the function and its
  arguments to `call-with-assigned-fstack-apply` when the binding stack
  is deep, with no closure (`lattice` 10.8% fewer instructions, `ctak`
  5.7%, a cold compile some 15% more; `QUASISCHEME_SITE_CLOSURES=1`
  restores the closure).
- **Lazy resume** (October 2026): a machine compiled without its resume
  code (the dispatch and each site's restores, which only a re-entered
  continuation runs), its frames holding a resumer that makes the full
  machine, from a copy kept as core, the first time one is re-entered.
  On a cold `#lang racket/base` (3,162 forms), the resume code is a
  third of the conses SBCL compiles, and dropping it outright cut
  SBCL's time by about a quarter; but keeping the copies cost as much:
  in the code's fasl, warm start took 12% more instructions; in a
  compiled fasl beside it, cold start took 3.6% more (561G against 542G
  instructions, though 5% less wall-clock); printed beside it, 7% more.
  Nested procedures had to refer to each other's copies, not contain
  them (each copy holding its inner ones' grows exponentially with the
  nesting).
