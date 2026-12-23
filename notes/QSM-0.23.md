# QSM-0.23 — Racket mode's largest gaps, again

- **Status:** done
- **Branch:** `ticket/QSM-0.23-racket-gaps`
- **Builder:** Claude
- **Date:** 2026-12-23

The human asked on 2026-12-23 for the programs furthest behind Racket CS,
`lazy-sieve` first. `docs/optimizations.md` ("Racket mode against Racket
CS") and `docs/continuations.md` ("Closures made in a machine") say what
changed and why.

## Timings

One x86-64 Linux machine (Xeon at 2.1 GHz, 4 cores), Racket CS 9.3, the
version before and this one in turn for each of the 110 programs of
QSM-0.21.

| times Racket CS's time | before | after |
|---|---:|---:|
| geometric mean | 1.08 | 0.95 |
| median | 1.21 | 1.08 |
| at most its time | 42 | 48 |
| over twice its time | 16 | 6 |
| `lazy-sieve` | 3.51 | 1.85 |
| `scheme-i` | 2.69 | 1.40 |
| `scheme-c` | 2.49 | 1.26 |
| `scheme-c2` | 2.37 | 1.91 |
| `kanren` | 2.39 | 1.92 |
| `lattice2` | 1.57 | 1.26 |
| `fannkuch-redux` | 2.18 | 1.68 |
| `binarytrees-struct` | 2.52 | 2.03 |
| `combinators` | 2.16 | 1.85 |
| `cpstak` | 1.90 | 1.53 |
| `heapsort` | 1.96 | 1.70 |
| `cps-fib` | 2.04 | 1.83 |

Over twice now: `dderiv` (2.4), `sum1` (2.4), `hasheq-adds` (2.1), `deriv`
(2.1), `binarytrees-struct` (2.0) and `nfa` (2.0).

`sum`, `hash-remove` and `puzzle` came out 15-28% slower in that run, on
programs of a millisecond or less.

## A wrong answer, fixed

With stack sites (arm64 since October, x86-64 since QSM-2.7b), SBCL could
put its check of an unknown call's result between the call and the mark
after it. The frame was then not found when a continuation was captured
inside that call, and resuming the continuation skipped it. Nested closures
that are re-entered showed it. `sb-c::assert-call-type` no longer checks a
site's call, since the value goes to a variable of type `t`.

## A fault made and found here

A mistake in the new `closure-init` VOP made SBCL fail on one procedure of
`range-query`. A Racket linklet that doesn't compile is interpreted, so
the program printed the right answer a thousand times slower.
`QUASISCHEME_WARN_INTERPRETED=1` now says so in every mode, none of the 110
programs prints it, and `tests/run-fast-layer-tests.lisp` has the case.

## Tests

- `tests/run-continuation-tests.lisp`: eleven more, ten with Chez's answers:
  closures over variables of a procedure that is re-entered, captured
  variables as parameters in self loops, more than eight of them, more
  than fourteen live at a site, `letrec` procedures, lazy streams, and
  arithmetic procedures as values; and a body compiled in chunks that uses
  a procedure it defines.
- `tests/run-fast-layer-tests.lisp`: one more.

arm64 shares the changes to machines and to sites' calls, and no arm64
machine ran them here. The `closure-init` change and the copies on the
stack are for x86-64 only.
