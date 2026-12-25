# Quasischeme

Quasischeme 1.0 grew from Jonathan Rees' Pseudoscheme, a
Scheme-to-Common-Lisp translator and evaluator (versions up to 2.13,
1991-1994, targeting CMU CL, Symbolics, VAX Lisp and LispWorks). It runs
every Revised Report, R1RS through R7RS, and all the final SRFIs,
on modern Common Lisp (developed on SBCL), as a library inside a Lisp
image or as a standalone `quasischeme` command. It also runs other
Schemes' own code: Chez Scheme programs (`--chez`), GNU Guile with its
own boot-9 and modules (`--guile`), Racket through Racket's own expander
(`--racket`), and C programs written against libguile, LilyPond among
them, on a libguile of its own.

Scheme is *compiled* to Lisp, not interpreted on top of it: R5RS, R6RS
and R7RS source is expanded by psyntax (the R6RS `syntax-case` expander)
into a handful of core forms, the translator turns those into Common Lisp, and the host
compiles that. Scheme procedures are Lisp functions, lists are Lisp
lists, strings are Lisp strings, and errors in either language are
conditions in both.

## Quick start

From the shell:

```sh
make -C contrib/cli                 # builds bin/quasischeme
bin/quasischeme                    # R7RS REPL: ,help, ,language chez, ,q (docs/repl.md)
bin/quasischeme --r6rs prog.sps a b
bin/quasischeme --chez --script script.ss   # a Chez Scheme script (docs/chez.md)
bin/quasischeme --guile prog.scm     # GNU Guile, its own boot-9 and modules (docs/guile-guide.md)
bin/quasischeme --racket prog.rkt    # Racket, on Racket's own expander (docs/racket-guide.md)
bin/quasischeme --racket -I typed/racket   # after --chez, --guile or --racket: that language's
bin/quasischeme --guile -c '(display 1)'   # own command line (scheme --help, guile --help, racket -h)
bin/quasischeme --r4rs prog.scm     # or --ieee, --r3rs, --r2rs, --rrs: the older reports (docs/reports.md)
bin/quasischeme --compile prog.scm -o prog --guile   # a standalone executable, in any mode, its flag last (docs/executables.md)
bin/quasischeme -p '(exact-integer-sqrt 17)'
bin/quasischeme --lisp               # a Lisp REPL with all of it, for SLY/SLIME (docs/emacs.md)
bin/quasischeme --help            # environment settings: docs/configuration.md
```

Threads a program makes get 32 MB control stacks (the main thread has
256 MB), since SBCL takes time in proportion to make one;
`QUASISCHEME_THREAD_STACK_SIZE` (in megabytes) changes that.

From Lisp:

```lisp
(push #P"/path/to/quasischeme-asdf/" asdf:*central-registry*)
(asdf:load-system :r7rs)                    ; or :r6rs, :r5rs: the same system

(r7rs:import (only (srfi 1) fold filter iota) (srfi 26))
(filter #'evenp (iota 10))                  ; => (0 2 4 6 8)
(mapcar (cut * 2 <>) '(1 2 3))              ; a Scheme macro, in Lisp

(r7rs:define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))
(mapcar #'fact '(1 2 3 4))                  ; => (1 2 6 24)

(r7rs:eval "(import (scheme base)) (exact-integer-sqrt 17)")
(r7rs:load "prog.scm")
(r7rs:repl)
```

And Scheme using Lisp: a Lisp package is a library, macros included.

```scheme
(import (scheme base)
        (prefix (cl common-lisp) cl:)
        (prefix (cl ironclad) ic:)          ; loaded on demand (ASDF/Quicklisp)
        (quasischeme lisp))

(cl:sort (list '(b . 2) '(a . 1)) cl:< #:key cl:cdr)
(cl:loop for x in '(1 2 3 4) when (even? x) collect (* x x))
(ic:byte-array-to-hex-string (ic:digest-sequence #:sha256 (string->utf8 "abc")))
(lisp-let ((cl:*print-base* 16)) (cl:princ-to-string 255))   ; => "FF"
```

The packages `R5RS`, `R6RS` and `R7RS` each have `IMPORT` (not R5RS),
`DEFINE`, `EVAL`, `SCHEME`, `LOAD`, `REPL`, `EXPAND`, `TRANSLATE`,
`PROCEDURE` and more. Scheme sources can be ASDF components
(`:r7rs-library`, `:r7rs-file`, ...). See `docs/interop.md` and
`examples/`.

## Status

| | front end | tests |
|---|---|---|
| R6RS | psyntax | Racket's R6RS suite: all 8902; all 25 library test programs run |
| R7RS-small | psyntax | chibi's R7RS suite: all 978 |
| R5RS | psyntax | chibi's R5RS suite: all 189 |
| R4RS, IEEE, R3RS, R2RS, the Revised Report | psyntax | the reports' own examples: all 993 (docs/reports.md) |
| Chez Scheme (`--chez`) | psyntax, Chez's top level | Chez's mats: about 17,500 clauses pass (docs/chez.md) |
| Guile (`--guile`) | Guile's own psyntax, to Tree-IL | Guile's test suite: 42,702 pass (docs/guile.md) |
| Racket (`--racket`) | Racket's own expander, as a linklet | `#lang racket/base` and `#lang racket` programs run; Racket's own suite is measured file by file (docs/racket.md) |

Core forms from every front end pass through an optimizer before the
translator: cp0 (inlining, constant folding, copy propagation), cptypes
(type recovery), cpletrec and cpdx (stack allocation of what doesn't
escape), after Chez's (src/cp0.lisp, src/cptypes.lisp,
src/cpletrec.lisp, src/cpdx.lisp, docs/optimizations.md).
`QUASISCHEME_OPTIMIZE=0` turns it off, `1` runs cp0 only; `2`, both,
is the default. An optional layer of SBCL VOPs (src/sbcl-vops.lisp,
system `quasischeme/fast`, for SBCL 2.6.9 on arm64) makes code compiled
at run time a little faster; `QUASISCHEME_FAST=0` turns it off.

Continuations are full and re-entrant, and delimited ones (prompts) are
native too (docs/continuations.md);
`--continuations=escape` makes them escape-only, a little faster in code
that calls unknown procedures in loops.

Speed (`bench/`, ecraven's r7rs-benchmarks, full continuations): all
57 run, at <!-- bench geomean Quasischeme/ChezAkku -->0.96×<!-- /bench -->
Chez Scheme's time as a geometric mean. On the same programs, Guile
mode runs at <!-- bench geomean QuasischemeGuile/Guile -->0.58×<!-- /bench -->
Guile 3.0.11's time, and Racket mode at
<!-- bench geomean QuasischemeRacket/RacketBase -->1.03×<!-- /bench --> Racket
CS's. `bench/run.sh modes` runs the programs in each mode, each its own
column; R6RS mode is as fast as R7RS mode. See bench/RESULTS.md and
bench/README.md. Whole programs people wrote for Chez, Guile and Racket,
and how they fare: docs/real-world.md.

Real-world libraries (`tests/run-library-corpus.lisp`): 228 of 387 Akku
libraries and 91 of 130 snow-fort libraries load.

Every final SRFI that hasn't been withdrawn, 217 of them through SRFI 279, ships in `src/srfi/` or is built into the reader, the expander or
the command line (`(srfi 1)`, `(srfi :1 lists)` and `(srfi srfi-1)`
alike). `make test-srfi` runs their tests. See src/srfi/README.md for
where each comes from and what each leaves out.

All of `(rnrs ...)` is present. The R6RS libraries' namespaces and
syntax come from psyntax; the procedures behind them are in `src/r6rs/`
(records with inheritance, compound conditions, hashtables, bytevectors
with all the integer/float accessors, fixnums, flonums, bitwise, enums,
`(rnrs io ports)` with binary/textual/custom/transcoded ports, Unicode
case mapping and normalization, sorting, ...). `ROADMAP.md` has the
details, including what fails and why.

The other Schemes' modes:
- **Chez** (`--chez`, `src/chez/`): Chez scripts at Chez's top level, and
  R6RS programs and libraries importing `(chezscheme)`, which has 1257
  of Chez 10.4.1's 1715 names: engines, ftypes, the FFI, threads, Chez's
  writer and its printer parameters, generic ports, `extend-syntax`.
  Idris 2 bootstraps and compiles programs under it, and the e editor
  starts, edits and detaches (docs/chez.md).
- **Guile** (`--guile`, `src/guile/`): Guile 3.0's own `boot-9.scm`,
  psyntax and modules, loaded from a Guile installation and run on
  libguile's primitives written in Lisp. User code is compiled from
  Tree-IL to native code; Guile's `.go` files run on a VM written in
  Lisp (docs/guile-vm.md). GOOPS, `(system foreign)`, Emacs Lisp
  (`,language elisp`) and Guile's REPL work. In a Linux container
  (`utils/container/`), Guix computes the same derivation for `hello`
  as real Guix (tests/guix/).
- **libguile** (`src/libguile/`, docs/libguile.md): a
  `libguile-3.0.so.1` ABI-compatible with Guile 3.0.11, a thin C layer
  over the Guile mode. Extensions and programs built against Guile's own
  headers run on it; LilyPond 2.24.4 typesets a small score on it, the
  same page as on Guile (tests/lilypond/).
- **Racket** (`--racket`, `src/racket/`): Racket's expander,
  and its regexp layer, are extracted from Racket's source by Racket's
  own build recipe (`utils/racket/extract.sh`) and compiled as linklets
  to Lisp; `racket/base` and `racket` load from the collections in
  Racket's source tree, with Racket's primitives written in Lisp
  (`src/racket/native/`). Compiled modules are cached. Run time is
  measured against upstream Racket's in docs/optimizations.md.

## Repository layout

```
quasischeme.asd     -- all ASDF systems
src/                 -- the implementation: .lisp (hand-written Lisp),
                        .scm (the self-hosted translator and other Scheme
                        source), .qso (that Scheme, pre-translated to
                        Lisp -- see "Bootstrap artifacts")
src/numbers.lisp     -- Scheme numerics on CL numbers: syntax, printing,
                        exactness, IEEE edge cases
src/psyntax.lisp     -- psyntax as the front end: host environment,
                        library search, entry points
src/continuations.lisp
                     -- full continuations (docs/continuations.md)
src/cp0.lisp, src/cptypes.lisp, src/cpletrec.lisp, src/cpdx.lisp
                     -- the optimizer (docs/optimizations.md)
src/check-core.lisp  -- the core language's validator (docs/core-language.md)
src/sbcl-vops.lisp   -- the optional VOP layer (quasischeme/fast)
src/library-cache.lisp
                     -- the compiled-library cache
src/r6rs/            -- the R6RS standard libraries' procedures
src/r7rs/            -- R7RS-small: its procedures, and define-library
                        on psyntax (front.lisp, syntax.sls)
src/srfi/            -- SRFI libraries, mostly reference implementations
                        (see src/srfi/README.md)
src/chez/            -- Chez Scheme: (chezscheme), its top level
                        (--chez), threads, the FFI on CFFI
                        (docs/chez.md)
src/reports/         -- the older Revised Reports as languages (--r4rs,
                        --ieee, --r3rs, --r2rs, --rrs; docs/reports.md)
src/guile/           -- Guile (--guile): libguile's primitives in Lisp,
                        a Tree-IL compiler, a VM for .go files, Guile's
                        own boot-9 and modules loaded from a Guile
                        installation (docs/guile.md); and (guile),
                        Guile's procedures for R6RS programs
src/libguile/        -- libguile-3.0.so.1, Guile's C API over the Guile
                        mode (docs/libguile.md)
src/racket/          -- Racket (--racket): the linklet compiler
                        (linklet/), Racket's primitives (native/), the
                        Chez-fork layer (cs/), the module cache
                        (docs/racket.md)
src/control.sls      -- (quasischeme control): delimited
                        continuations, as Guile has them
src/compat/          -- (ikarus), for the Ikarus variants of Akku
                        packages
src/environments.lisp
                     -- native environments the R5RS/R7RS layers build on
src/api.lisp         -- the R5RS / R6RS / R7RS packages for Lisp
src/interop.lisp, src/interop/
                     -- the Scheme <-> Lisp bridge: (cl <package>)
                        libraries, (quasischeme lisp), use-library
src/asdf.lisp        -- Scheme sources as ASDF components
vendor/psyntax/      -- Ghuloum & Dybvig's psyntax, patched, and the
                        image of it built on Quasischeme
vendor/guile-test-suite/ -- GNU Guile 3.0.11's test suite, unmodified
                        (LGPL), run by make test-guile
vendor/chez-mats/    -- Chez Scheme's mats, run by make test-chez
utils/               -- setup and teardown of what the modes need from
                        outside: Racket's source and its extracted
                        layers (racket/), Chez (chez/), a Linux
                        container with Guile, Guix and LilyPond
                        (container/)
contrib/cli/         -- the `quasischeme' command
boot/                -- making the generated files from source, with
                        other Schemes (boot/README.md)
examples/            -- Scheme using Lisp, Lisp using Scheme, a mixed
                        ASDF system
bench/               -- ecraven's r7rs-benchmarks (vendored), a runner,
                        results
tests/               -- test runners and the suites they run (chibi's
                        R5RS/R7RS, Racket's R6RS), and each mode's:
                        racket/, libguile/, lilypond/, guix/
docs/                -- interop (the bridge), libraries (Akku and
                        snow), continuations, the REPL, Emacs (SLY and
                        SLIME), and racket, guile and chez (designs)
contrib/emacs/       -- quasischeme.el, sly-quasischeme.el,
                        slime-quasischeme.el (docs/emacs.md)
```

## Systems

- `quasischeme/rts`, `quasischeme/translator`, `quasischeme/evaluator`
  -- the classic core: run-time, the self-hosted translator (loaded
  pre-translated), `scheme-eval`/`scheme-load`. `quasischeme` is all
  three.
- `quasischeme/reader` -- the Scheme reader/writer (`read.scm`,
  `write.scm`).
- `quasischeme/r5rs` -- the core plus the reader.
- `quasischeme/environments` -- native environments for the R5RS and
  R7RS implementation layers.
- `quasischeme/r7rs-runtime` -- the procedures behind R7RS-small.
- `quasischeme/r6rs` -- psyntax, the R6RS libraries, `(chezscheme)`,
  full continuations and the compiled-library cache.
- `quasischeme/r7rs` -- R7RS-small on psyntax.
- `quasischeme/api` -- the `R5RS`/`R6RS`/`R7RS` packages and the
  Scheme/Lisp bridge. The systems `r5rs`, `r6rs` and `r7rs` are
  shorthands for it. See the [report API host checks](docs/harness/baseline.md#report-api-host-checks)
  for the smoke test and measured Lisp versions.
- `quasischeme/asdf` -- ASDF component types for Scheme sources.
- `quasischeme/fast` -- the optional VOP layer (src/sbcl-vops.lisp),
  loaded last by `bin/quasischeme`'s build.
- `quasischeme/guile`, `quasischeme/libguile`, `quasischeme/racket` --
  the Guile, libguile and Racket modes.
- `quasi-guile`, `quasi-racket` (`quasi-guile.asd`, `quasi-racket.asd`)
  -- Common Lisp and Guile, or Racket, calling each other: the packages
  `QUASI-GUILE` (`QG`) and `QUASI-RACKET` (`QR`) evaluate the language
  and take its procedures as Lisp's; Lisp's packages are reached from
  Racket as the collection `cl` (docs/interop.md).
- `quasischeme/repl` -- the command's REPL: a line editor, meta-commands,
  every mode's language, and Guile's own REPL (docs/repl.md).
- `quasischeme-cli` (`contrib/cli/`) -- the command.
- `quasischeme/bootstrap` -- regenerates the `.qso` files.

## psyntax: the front end

`vendor/psyntax/` is Ghuloum and Dybvig's portable R6RS library and
`syntax-case` system (2007, MIT): the same expansion algorithm as
Chez Scheme's, with R6RS libraries, implicit phasing, identifier macros,
`datum->syntax`, `quasisyntax`, `define-record-type`, conditions, and
the rest of the R6RS syntax. It is written as R6RS libraries and runs
here *expanded into core Scheme*, as `psyntax-quasischeme.pp`, an image
that psyntax built of itself on Quasischeme (`(qsx:rebuild)`; it
reproduces itself). Every R6RS library export that isn't syntax is a
reference to a host global of the same name, which is what `src/r6rs/`
provides.

The 2007 code predates the final R6RS in a few places and assumed full
continuations in one. The patches, and the hooks added for compiled
libraries, are listed in
`vendor/psyntax/README-quasischeme.md`.

R7RS is on psyntax too. A `define-library` is translated into an R6RS
`library` form: `include` and `cond-expand` are handled, and integers in
names become `(srfi :1)`-style symbols, as Akku does. The `(scheme ...)`
libraries are generated from the R7RS export table. R5RS runs on
psyntax as well, at a top level whose bindings are `(quasischeme r5rs)`
(`(scheme r5rs)` plus string ports, `cond-expand` and `flush-output`), reading with case folding. One
expander serves every standard; the translator's native `syntax-rules`
remains only as its own bootstrap expander.

Libraries are found on a search path (`qsx:*library-path*`, or `-L` on
the command line, or the colon-separated `QUASISCHEME_LIBRARY_PATH`,
searched before `-L`'s): `(foo bar)` is `foo/bar.sls`, `.ss`, `.sld` or
`.scm`. Akku's layout also works:
- implementation variants such as `foo.chezscheme.sls` are tried after
  a generic file (`qsx:*implementation-variants*`);
- `:1` is accepted in file names, and so are Akku's escapes for other
  characters: `(srfi :1)` is `srfi/%3a1.sls`, `let-optionals*` is
  `let-optionals%2a.sls`.

`src/srfi/` comes after the user's path, so `(srfi 1)`, `(srfi :1 lists)`
and the R7RS-large names like `(scheme list)` resolve with no setup.

R7RS systems such as chibi and Gauche let a library define a name it also
imports, shadowing the import, and real libraries (irregex, SSAX) rely on
that. psyntax therefore allows it too, while a name defined twice in one
library is still an error. An imported library's body runs on import,
not only when one of its variables is used.

## Loading real libraries: Akku and snow

Scheme has no ASDF. The two package managers that matter are:
- **Akku**: R6RS and R7RS, mirrors snow-fort, installs into a project's
  `.akku/lib`;
- **snow-fort**: R7RS, used through `snow-chibi`.

Both lay files out the way the search path expects, so pointing `-L` (or
`qsx:*library-path*`) at `.akku/lib`, or at a snow install directory,
is all it takes; `--akku` finds the project's `.akku/lib`. docs/libraries.md
is a walkthrough of both, from the shell and from Lisp.
`tests/run-library-corpus.lisp DIR` imports every portable library in
such a tree and reports what loads.

Libraries loaded from files are compiled once and cached, in
`~/.cache/quasischeme/libraries/`; later imports load the compiled
code, unless the library or something it depends on has changed.
So is the compiled code of a program run from a file: a second run
of the same program starts at once.
`QUASISCHEME_LIBRARY_CACHE=0` turns that off, and
`QUASISCHEME_LIBRARY_CACHE_DIRECTORY` puts the cache elsewhere
(src/library-cache.lisp).

To compile every bundled SRFI library into the cache ahead of time (359
libraries, about half a minute per continuation mode), run
`make precompile-srfi`, which does both modes, or
`bin/quasischeme --precompile-srfi` for one (`--continuations=escape`
before it for escape-only). `--precompile DIR` does the same for your own
libraries (`.sld` files) under `DIR`, and from Lisp it is
`(quasischeme-api:precompile-libraries :directory DIR)`. A library that
takes long to compile then loads at once (SRFI 148: 1.2 s to 0.14 s);
one that is quick to compile but large still takes the time to load.

## Symbols and case

Scheme symbols are CL symbols in the `SCHEME` package named by
*inverting* case, as CL's `:invert` readtable case does: `car` is
`SCHEME::CAR`, `Hello` is `SCHEME::|Hello|`, `ABC` is `SCHEME::|abc|`.
So Scheme is case-sensitive, as R6RS and R7RS require, while the
standard names are the upper-case CL symbols the translator and every
`.qso` file have always used, and Lisp code can write `'scheme::car`.
`#!fold-case` / `#!no-fold-case` switch the reader to R5RS-style
folding and back; `--r5rs` and `r5rs:eval` fold.

## Numbers

`src/numbers.lisp` makes CL's numeric tower behave as Scheme's: inexact
means `double-float` (CL's transcendental functions return single
floats for rational arguments); `(integer? 3.0)`, `(floor 3.5)` ⇒ `3.0`,
`(max 1 2.0)` ⇒ `2.0`; `(sqrt 16)` ⇒ `4` exact; comparisons that
handle infinities and NaN; and Scheme number syntax (`#x`, `#e`, `#i`,
ratios, any exponent marker, `+inf.0`, `-nan.0`, `-0.0`, `3+4i`,
`1@2`) parsed and printed by Scheme's rules rather than the CL reader's.
Float traps are turned off for IEEE behavior (`(/ 1. 0.)` ⇒ `+inf.0`)
by the command line program and the test runners, via
`qs:disable-float-traps`.

## Readers

- **The CL-reader bridge** (`qs:scheme-read-using-commonlisp-reader`)
  reads with the host's reader, so package-qualified symbols like
  `qs-lisp:setf` work. It's for the translator's own sources and is what
  `quasischeme/bootstrap` always uses.
- **The Scheme reader** (`quasischeme/reader`) is for Scheme: R6RS and
  R7RS syntax including `[ ]`, `#u8(...)`/`#vu8(...)`, `#'x` `` #`x ``
  `#,x` `#,@x`, `|symbols|`, `\x41;` escapes, `#\x41`, `#true`/`#false`,
  `#!fold-case`, `#;` and `#| |#`, Unicode identifiers, the number
  syntax above, and `#:name` for Lisp keywords. (`#'x` used to be a
  Quasischeme escape naming a CL function; it's R6RS's `(syntax x)`
  now, and Lisp is reached through `(cl <package>)` libraries, see
  docs/interop.md.)

## Bootstrap artifacts

The translator is Scheme, loaded pre-translated: the `.qso` file next to
each `.scm`. After changing a translator source, `builtin.scm`'s
integrations, or the reader/writer:

```lisp
(asdf:load-system :quasischeme/bootstrap)
(quasischeme-bootstrap:regenerate-pso-files)      ; or '("builtin") etc.
(quasischeme-bootstrap:regenerate-closed-pso)     ; after builtin.scm changes (fresh image)
(quasischeme-bootstrap:regenerate-reader-writer)  ; after read.scm / write.scm changes
```

Then clear the fasl cache (ASDF's timestamps have one-second
resolution), reload in a fresh image and run the tests. psyntax's image
is rebuilt with `(qsx:rebuild)` or `make bootstrap-psyntax`, see
vendor/psyntax/README-quasischeme.md. ASDF compiles the image to a
fasl like any other source (the `psyntax-image` component), so booting
psyntax is quick; that fasl is a build product, not checked in, and a
boot falls back to the `.pp` while the fasl is older than it.

Both kinds of generated file can also be made from source alone, with
`make bootstrap`. First the translator's sources, running in Chibi,
Guile, Gauche, CHICKEN, Chez, Racket or Scheme 48, write the `.qso`
files (`SCHEME=guile` to choose; an s7 adapter is there, untested).
Then Quasischeme, loaded from those, builds psyntax's image from a
seed: one that Chez Scheme expands natively from psyntax's sources, or
(`SEED=stage0`) one that any R5RS or R7RS Scheme (Chibi, Scheme 48,
Gauche) builds through boot/stage0/. `make bootstrap-check` builds from
both seeds without installing anything and checks each result against
what's checked in. See boot/README.md.

## Tests

`scripts/check.sh --quick` checks the five core suites against the
recorded baseline. `scripts/check.sh --full` also runs the remaining
Lisp suites and, on SBCL, builds the CLI and runs CLI, SRFI, and
differential tests. Select a host with `--lisp sbcl|ecl|ccl`. Each run
writes its logs and caches under `build/check/` and prints one
machine-readable `TALLY` line per suite. [Conformance baseline](docs/harness/baseline.md)

The full check compares generated programs at optimizer levels 0 and 2
and against installed Chez Scheme, Chibi Scheme, and Racket. Use
`--oracles` to select upstream implementations for a direct run.
Missing oracles are reported and skipped. A mismatch leaves a reduced
program and each implementation's output in the `--keep` directory.

```sh
python3 -B tests/fuzz/difftest.py --seed 42 --count 8 --configs O0,O2 \
  --oracles chez,chibi,racket --keep build/check/difftest
```

```sh
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-r5rs-tests.lisp [--classic | --continuations=escape]
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-continuation-tests.lisp
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-r7rs-tests.lisp [-v] [--continuations=escape]
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-r6rs-tests.lisp [-v] [--continuations=escape] [name ...]
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-library-tests.lisp
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-syntax-case-tests.lisp
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-library-corpus.lisp DIR
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-interop-tests.lisp
sbcl --dynamic-space-size 1GB --control-stack-size 64MB --script tests/run-srfi-system-tests.lisp
make -C contrib/cli test
make test-srfi                           # src/srfi/tests/, 122 programs
sh tests/run-program-tests.sh [bin/quasischeme [name ...]]   # needs Quicklisp
python3 tests/check-r7rs-exports.py      # export table vs. the R7RS PDF
```

Each other Scheme's tests:

```sh
make test-chez [CHEZ_MATS="5_1 hash"]   # Chez's mats on --chez
make test-guile [GUILE_TESTS="hash"]    # Guile's test suite on --guile (needs Guile 3.0's sources)
sh tests/racket/run.sh linklet          # --racket: linklets, the expander, tests/racket/programs/
sh tests/racket/run-suite.sh            # Racket's own test suite, file by file
sh tests/libguile/run.sh                # programs built against libguile
sh utils/container/run.sh test 'sh tests/lilypond/run.sh'   # LilyPond, in the container
```

The Racket tests need `sh utils/racket/setup.sh` (Racket's source, and
`racket` of the same version for extracting its layers); the container
needs podman (utils/container/README.md).

`make test` runs the suites, `make test-escape` the standards' suites
with escape-only continuations, `make test-cli` the command line's. GitHub Actions
(`.github/workflows/ci.yml`) runs all of them, plus the bootstrap chain
from other Schemes (both kinds of generated file must come out as
checked in). The benchmarks, in both modes, are a workflow of their own
that runs by hand (`.github/workflows/bench.yml`: Actions, Benchmarks,
Run workflow).

`make test-programs` runs the programs in `tests/programs/`: Scheme and
Lisp using each other, with Common Lisp libraries from Quicklisp and C
libraries through CFFI (tests/programs/README.md). It needs Quicklisp,
which downloads the libraries the first time.

`tests/r6rs/` is Racket's R6RS test suite (MIT/Apache-2.0, see its
`LICENSE-racket.txt`); `tests/chibi/` has chibi-scheme's R5RS and R7RS
suites.

## Known gaps

The big ones; `ROADMAP.md` has the rest, and what 1.0 left out.

- **Continuations through Lisp code.** A continuation captured in a
  Scheme procedure that Lisp code called (through the bridge, or a Lisp
  primitive with no frame-aware version such as the sorts) can escape
  but not be re-entered: re-entering it is an error. Code compiled
  escape-only (`--continuations=escape`) isn't recorded in captured
  continuations at all (docs/continuations.md, "Further work").
- **Only libraries from files are cached.** Libraries defined at the
  REPL or in a program, and `(cl <package>)` libraries, are expanded
  and compiled again in every session, and so is whatever depends on
  them. Nothing cleans stale cache entries yet.
- **Racket is partial.** `racket/base` and `racket` programs run, but
  many of Racket's own test files still crash or fail, places and
  futures are stand-ins (parallel thread pools run threads in
  parallel), and a cold module cache takes minutes to fill
  (docs/racket.md).
- **Chez mode is partial.** 1257 of `(chezscheme)`'s 1715 names, the
  missing ones mostly Chez's internals (the inspector, `$` system
  procedures, compiler knobs); the writer accepts `print-precision`
  but doesn't consult it (docs/chez.md).
- **Guile mode.** Guile's compiler internals beyond Tree-IL, and many
  of libguile's C functions (634 of 1,793 are stubs), are still to
  come; Guile mode's code runs slower than R7RS mode's where top-level
  procedures call each other (docs/guile.md, "Speed").

## Project plan and agent workflow

[The compiler pipeline](docs/pipeline.md) follows each front end through
its intermediate representations to executable Common Lisp.
[The core language](docs/core-language.md) specifies the Scheme every
front end produces and the back end reads.

Work on QuasiScheme is planned as tickets for coding agents, with
reviewer gates per milestone. [`docs/harness/roadmap.md`](docs/harness/roadmap.md)
is the plan of record (decisions, the verified baseline, milestones and
tickets), [`docs/harness/TICKETS.md`](docs/harness/TICKETS.md) is the
status board, [`docs/harness/agent-protocol.md`](docs/harness/agent-protocol.md)
is the ticket lifecycle, and [`AGENTS.md`](AGENTS.md) holds the rules
every agent follows. Handoff, review and gate notes are in `notes/`.
To work a ticket, open the repository in Claude Code and say "start the
next ticket"; to review, "review QSM-N.n"; to close a milestone, "run
gate N".
