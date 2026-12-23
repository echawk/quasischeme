# QSM-2.7a to 2.7d — x86-64's fast layer

- **Status:** done
- **Branch:** `ticket/QSM-2.7b-x86-64-stack-sites`
- **Builder:** Claude
- **Date:** 2026-12-23

The human asked on 2026-12-23 for VOPs on "modern amd64 chips",
"everywhere we have aarch64", ahead of GATE-0. What arm64 had and x86-64
didn't:

| arm64 | x86-64 now | where |
|---|---|---|
| stack sites: a capture site makes no frame | the same, marked by a NOP after the call | `src/sbcl-vops-x86-64.lisp`, `src/continuations.lisp` |
| fixnum `+` and `-` on tagged words | the same | `src/sbcl-vops-x86-64.lisp` |
| self-recursion without the return-address stack | the same | same |
| the frame pointer after a local call | the same | same |
| small stack vectors in line | SBCL does it | |
| the VOPs of Guile's VM (24, and two with a constant) | the same | `src/guile/vm-vops.lisp` |
| a cheap test of the floating-point traps | the same | `src/guile/vm.lisp` |

`docs/continuations.md` ("Stack sites") and `docs/optimizations.md`
("Deep recursion and the return-address stack") say how each works. All
of it is in the baseline instruction set, so nothing asks which processor
it's on: compiled code is cached and saved in executables, which may run
elsewhere, and nothing here would gain from a newer instruction.

arm64's VOPs and instructions read as the same forms as before
(compared with the reader, with `:arm64` in `*features*`), but no arm64
machine ran this. The walk of the stack, in Lisp, is shared and changed:
it stops at the prompt of a delimited capture.

## Timings

One x86-64 Linux machine (Xeon at 2.1 GHz, 4 cores), three runs of each
program, Racket CS 9.3, the version before and this one in turn for each
of the 110 programs of QSM-0.21. (The machine isn't the one of QSM-0.22's
table, and its speed drifts by a fifth: only runs side by side compare.)

| | before | after |
|---|---:|---:|
| geometric mean, times Racket CS's | 1.15 | 1.08 |
| median | 1.20 | 1.17 |
| over twice its time | 21 | 16 |
| `ack` | 3.23 | 1.38 |
| `divrec` | 2.88 | 1.53 |
| `primes` | 2.56 | 1.40 |
| `nfa` | 3.12 | 2.19 |
| `scheme-c2` | 3.23 | 2.33 |
| `scheme-c` | 2.96 | 2.25 |
| `combinators` | 2.75 | 2.16 |
| `lattice2` | 2.50 | 1.96 |
| `kanren` | 2.82 | 2.43 |
| `lazy-sieve` | 4.06 | 3.75 |

`fibo` (1.32 to 1.79) and `binarytrees-struct` (2.04 to 2.38) came out
slower; run again with each part of the layer off and on, they took the
same time.

Guile's VM (`tests/guile-vm/bench.sh`, best of three, milliseconds, the
clock moving by 4):

| | before (`jit`) | after (`vop`) | Guile 3.0.9's VM | its JIT |
|---|---:|---:|---:|---:|
| fib 30 | 120 | 36 | 70 | 14 |
| loop 10^6 | 16 | 4 | 14 | 2 |
| tak 24 16 8 | 96 | 32 | 56 | 14 |
| vector sum 10^6 | 76 | 20 | 34 | 6 |
| cons 10^6 | 52 | 12 | 33 | 17 |

## Checks

- `tests/run-fast-layer-tests.lisp`, new: the VOPs at the edges of the
  fixnums; recursion left by returns of any number of values, by a throw
  and by a collection; frames with things above them; and the
  continuation suite with the layer on. In `make test`, so in CI.
- `tests/run-guile-vops-tests.lisp`, new: `tests/guile-vm/vops.lisp` as a
  suite, 591,890 comparisons with Lisp's arithmetic. In `make test`.

- With `vop` and with `jit`, Guile's `rtl`, `rtl-compilation`, `compiler`,
  `numbers`, `srfi-1` (over the installed `.go`), `bytevectors` and
  `control` give the same counts. Guile 3.0.9, installed here, has part of
  (srfi srfi-1) in C, so its suite doesn't start in Guile mode with it,
  before this either; it was run with Scheme stand-ins for those
  procedures, not kept.

## Found on the way

- The mark's data was at first among the instructions, after the code.
  `save-lisp-and-die` disassembles each function from end to end to find
  the calls it must adjust, lost its place in the data, and left a call
  into nowhere in the saved image. The data is with the constants now.
- With stack sites a capture walks the stack from its own frame to the
  base. A program that only raises and catches (`except`) took 1.6 times
  as long; a delimited capture's walk stops at its prompt now, and on
  x86-64 the marks aren't cached (finding one is two loads), and it takes
  0.8 of the time it took before stack sites.
