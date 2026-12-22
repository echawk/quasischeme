# QSM-0.20 — SBCL 2.6.10's compile time, and small Linux faults

- **Status:** done
- **Branch:** `ticket/QSM-0.20-compile-time`
- **Builder:** Claude
- **Date:** 2026-12-22

## Compile time

`src/sbcl-compiler.lisp` replaces two of SBCL's functions whose work grows
with the square of a component. It does so only where they take the
arguments its copies do, and in 2.6.10 they don't, so it did nothing.
2.6.10 also added a third, `assignment-group`, which is cubic in the
number of local functions that tail call each other.

- `select-tagging` and `map-all-dests` are copied from 2.6.10 with sets
  for their lists. Past 2,000,000 steps in one component the analysis is
  given up and each choice is the tagged operation.
- `assignment-group` visits each function once.
- These copies are used on 2.6.10 only, by its version, since one of
  SBCL's macros they need isn't in its image. `tests/run-sbcl-tests.lisp`
  times a form that needs `assignment-group`, so an SBCL that needs the
  patch and doesn't get it fails there.

| Form | Before | After |
|---|---|---|
| 50 procedures calling each other (takr2's shape), run included | 32 s | 0.5 s |
| 100 of them | over 100 s | 1.2 s |
| 800 local functions, each with two tail calls | 30 s | 3.2 s |

On four test forms the machine code is the same with and without the
copies, apart from the card marks this file's other patch adds.

`racket-benchmarks`' `takr2`, which the comparison page has at over 240 s,
compiles, and its timed part takes 0.3 s.

What is left of the last one is `find-blocks-from-here`, SBCL's loop
analysis.

## Small faults

- `utils/racket/rktio.sh` asked for a `librktio.so` target that rktio's
  Makefile doesn't have on Linux, so Racket mode had no REPL there.
- `(lisp-require 'trivial-garbage)` and `(lisp-require "trivial-garbage")`
  looked for a system named `TRIVIAL-GARBAGE`. Quicklisp forgave it, ASDF
  doesn't.
- Guile mode's `setsid` was called with a malformed type list.
- Guile mode didn't start with Guile 3.0.9's `boot-9.scm`, which reads
  `%active-exception-handlers`. It is defined now. Not tried with 3.0.11,
  the version Guile mode follows: it isn't installed here.
- `scheme-report-environment`'s error for a wrong version didn't name it.

## Seen, not fixed

- SRFI 250's test doesn't finish in 280 s here and SRFI 254's finds that
  fewer than 100 of 200 unreachable objects were collected. Both did so
  before QSM-0.18 too. The other 128 SRFIs' tests pass.
- A Racket program with hundreds of threads doesn't end on `SIGTERM`
  (`timeout` left `thread-ring` running until `kill -9`).
- `racket-benchmarks`' `scheme-c2` and `scheme-i2` recurse 500,000 deep,
  past the 256 MB control stack.
- Compiling Racket's libraries in one process from an empty cache takes
  10 minutes here. A nursery of 256 MB made no difference.
