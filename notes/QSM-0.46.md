# QSM-0.46 — Guile mode's arithmetic through the optimizer

- **Status:** done
- **Branch:** `ticket/QSM-0.46-guile-numbers`
- **Builder:** Claude
- **Date:** 2026-12-24

The types of `src/cptypes.lisp`, and the flonum versions made from them,
hardly fired on Guile code: `-`, `/`, `abs`, `sqrt` and the comparisons are
Guile mode's own there, because they report a wrong argument as Guile does,
and the optimizer took them for unknown procedures.

- `type-primitive-as` says which standard primitive one of a mode's own is
  typed as, and `standard-operator` puts the standard one in its place where
  the arguments' types show the two do the same. `(- 0 x)` with a flonum `x`
  stays Guile's own: for 0.0 it is -0.0 there.
- `1+` and `1-` compile to `+` and `-`.
- More of the numeric procedures are resolved when a program is compiled
  (`/`, `inexact`, `sqrt`, `abs`, `positive?`, `negative?`).
- `tests/guile-numbers` compares 273 lines of arithmetic, errors included,
  with what Guile 3.0.9 printed. It found that `abs` took a complex number,
  and that `/` blamed the wrong argument; both are fixed.

## Times

Seconds, `--guile`, r7rs-benchmarks as R7RS programs, with QSM-0.48 (what
is said above of types had no effect before it):

| | before | after | Guile 3.0.9 |
|---|---:|---:|---:|
| `sumfp` | 3.92 | 0.74 | 28.80 |
| `mbrot` | 6.05 | 1.93 | 2.00 |
| `fft` | 1.84 | 0.89 | 4.49 |
| `ray` | 8.41 | 5.28 | 8.29 |
| `nucleic` | 6.54 | 5.94 | 8.26 |
| `fibfp` | 2.29 | 2.70 | 13.66 |
| `triangl` | 5.32 | 5.59 | 4.46 |
| `conform` | 8.25 | 8.28 | 5.37 |
| `simplex` | 5.49 | 8.34 | 6.26 |

56 programs: 0.53 times Guile's time on average, from 0.60; faster than Guile
on 43. `simplex` got slower, 6.5 s against 5.1 when the two are run in turn:
not yet explained. `triangl` and `conform` gain in a plain Guile script but not
here: a program that imports `(scheme base)` runs `triangl` in 5.0 s, one that
doesn't in 3.3.

A script's top-level procedures still call each other through variables,
which another module may set. Guile itself makes a declarative module's
bindings known to the compiler; quasischeme doesn't yet.
