# QSM-0.22 — Racket mode's largest gaps to Racket CS

- **Status:** done
- **Branch:** `ticket/QSM-0.22-racket-gaps`
- **Builder:** Claude
- **Date:** 2026-12-23

The programs of QSM-0.21 furthest behind Racket CS were profiled in turn
and the causes fixed in the compiler, the optimizer and the runtime.
`docs/optimizations.md`, "Racket mode against Racket CS on 110 programs",
says what each was.

Ratios of Quasischeme's time to Racket CS 9.3's, both on one x86-64 Linux
machine (4 cores at 2.8 GHz), three runs of each program. "Before" is
QSM-0.20 with QSM-0.21's clock.

| | before | after |
|---|---:|---:|
| geometric mean of 110 programs | 1.62 | 1.16 |
| median | 1.87 | 1.16 |
| as fast as Racket CS or faster | 21 | 37 |
| over twice its time | 46 | 20 |
| `meteor` | 10.79 | 1.09 |
| `binarytrees-struct` | 5.79 | 1.65 |
| `kanren` | 5.36 | 2.77 |
| `hash-remove` | 4.57 | 1.88 |
| `primes` | 4.00 | 1.85 |
| `peval` | 3.97 | 1.96 |
| `quicksort` | 3.86 | 1.70 |
| `heapsort` | 3.72 | 2.42 |
| `param-bind-loop` | 3.59 | 0.79 |
| `fannkuch-redux` | 3.57 | 2.23 |
| `combinators` | 3.54 | 2.01 |
| `browse` | 2.96 | 1.09 |
| `nboyer` | 2.94 | 1.12 |
| `lazy-sieve` | 3.59 | 2.89 |
| `ack` | 2.98 | 2.95 |
| `scheme-c2` | 3.82 | 3.71 |

The rest: `python3 bench/workloads.py table --before FILE`, FILE being the
results before (`git show REV:bench/workloads/results.json`, REV being
QSM-0.21's commit).

Four are over a tenth slower: `sum` (1.29 to 2.37, with the same machine
code: below), `string-grow` (0.51 to 0.68), `dynamic2` (0.91 to 1.08) and
`tak` (1.21 to 1.40). Compiling Racket's libraries from an empty cache up
to `racket/base` takes 105 s, against 135 s before.

## Checks

- Racket CS gave the expected output of three new programs in
  `tests/racket/programs/`: `procedure-names`, `struct-subtypes` and
  `hash-tables`. The last checks immutable tables against association
  lists, for keys whose hashes are near, far, negative or equal.
- `tests/run-optimizer-tests.lisp` compares quotient, remainder, modulo
  and the comparisons, inline and called, with each other and with exact
  arithmetic, for pairs of 15 and 19 numbers.
- `tests/racket/cache-metadata.lisp` reads back what a .zo keeps of a
  linklet's imports. A first version wrote it in Racket's syntax, which
  has no Lisp keywords, and nine programs failed once a library's code
  had to be compiled again.

## Seen, not fixed

- The same machine code can take twice as long from one run of the
  compiler to the next: `sum`'s loop, whose total is in the stack frame,
  takes 1.5 or 3 ns a turn depending on where it lies. Differences under
  a tenth, or in one short loop, say nothing.
- Evaluated from Lisp with floating-point traps on, `(< x +nan.0)`
  compiled inline signals an error where the procedure returns `#f`.
  Programs run with traps off.
- An immutable `hasheq` of 100,000 keys is looked up in 4 times Racket's
  time: its nodes lie among the garbage of building it until a
  collection moves them.
