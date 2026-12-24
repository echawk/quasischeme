# QSM-6.7 — Resumption code compiled when first resumed

- **Status:** done, but for the target, which moves to QSM-6.8
- **Branch:** `ticket/QSM-6.7-lazy-resume`
- **Builder:** Claude
- **Date:** 2026-12-24

With full continuations a procedure that may be captured in the middle of a
call is a state machine with an entry for each such call. Those entries were
most of what it cost to compile, and few programs use them.

- `%lazily` (`src/continuations.lisp`) compiles a machine without them. The
  first time one of its frames is resumed, a whole copy of the machine is
  compiled, and it resumes there. docs/continuations.md, "Code for
  resuming, compiled when it's needed", has the scheme.
- The chunks that a very long body is cut into are compiled when first
  called.
- Neither applies to code compiled to a file (the library, Guile and Racket
  caches).
- `QUASISCHEME_LAZY_RESUMPTION=0` turns both off; `difftest.py` has a
  configuration for it.

## Times

Seconds:

| | before | after | `--continuations=escape` |
|---|---:|---:|---:|
| Minlog's load (`bench/real-world`) | 65.9 | 25.8 | 11.4 |
| r7rs-benchmarks' `compiler`, as top-level definitions | 11.1 | 5.9 | 2.7 |
| `slatex`, the same | 0.96 | 0.82 | 0.59 |
| `scheme`, the same | 0.56 | 0.47 | 0.18 |

`ctak`, `fibc` and a generator made with `call/cc` run as fast as before; the
copy the generator needs took 3 ms to compile.

The ticket asked for Minlog within 1.5 times escape mode's; it's at 2.3. What
is left isn't resumption code. The calls that may be captured cost about a
third of a millisecond each to compile, 32,000 of them. But 60% of the time
that goes into Minlog's procedures goes into 1,217 that are never called, in
escape mode too: that is QSM-6.8's.

## Tried and dropped

- Compiling the original of a guarded definition (`guard-definition`) when
  it's first called: a program of 200 definitions has 2 to 13 guarded ones, and
  nothing changed.
- Frames pushed out of line (`*compact-frames*`) in code that isn't known to be
  hot: no faster to compile, as most sites are stack sites already. Without
  stack sites it takes 1.7 times as long.
