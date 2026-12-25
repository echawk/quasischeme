# QSM-0.50 — Guile mode: a file's definitions compiled together

- **Status:** done
- **Branch:** `ticket/QSM-0.50-guile-files`
- **Builder:** Claude
- **Date:** 2026-12-25

Guile mode compiled each top-level form apart from the others. A call of a
procedure the file defines read a module variable, needed a continuation frame
(the variable might hold anything), and could be neither inlined nor known to
the type pass. Guile's own compiler makes a declarative module's definitions
one `letrec*` (its letrectify pass). Now Guile mode does the same with a file
loaded from the load path and with a script (docs/guile.md, "A file at once").

- **A file is one body** (`src/guile/units.lisp`): expanded whole, as
  `compile-file` does it; its fixed definitions become variables that cp0,
  the specializer, cptypes and the continuation transformation see as they
  see an R7RS program's. The module's variables are defined all the same.
  Where a file can't be taken whole it's loaded form by form, as before.
- **Which definitions are fixed.** A declarative module's, once defined and
  never assigned. A script's too, unless its text names something that could
  change them.
- **Lambdas are set first**, before the file's expressions run, so that they
  don't pass for variables that may not have a value yet. A variable of the
  other kind is checked, and gives Guile's own unbound-variable error.
- **Settled procedures.** A fixed procedure of another declarative module that
  can't capture a continuation needs no frame at its calls; `map` and
  `for-each` of one list become loops. A file's kept code records what it
  took for granted, and is compiled anew when that has changed.
- **The stack's limit** was checked in every procedure. Now only in ones whose
  calls of themselves take stack, and a small one of those has a second copy
  without the check for when no limit is set.
- **`#nil`.** A test whose value can't be `#nil` is a plain test.

`QUASISCHEME_GUILE_UNITS=0` compiles form by form.

## What differs from Guile

In a script, a procedure called before its definition works (in Guile it's an
unbound variable, as `(guile-user)` isn't declarative), and a module the
script uses can't be seen to redefine the script's procedures.

## Tests

`tests/guile-units` (expected output from Guile 3.0.9's compiler), five more
command-line tests, and `guile-forms` in the difftest. Guile's own test suite
gives the same results for all 186 files as before, but for two that couldn't
start with Guile 3.0.9's files and now do.

`ports.test` crashed in SBCL now and then on the way: QSM-0.51.

## Tried and not kept

A file's data definitions in one vector, so that procedures load them without
a closure cell each: no gain on `triangl`, which reads the most of them.

## Times

Seconds in Guile mode, the better of two or more runs each, nothing else
running; the geometric mean of all 57 of r7rs-benchmarks is 0.76. Against Guile
3.0.9 (its times of December 24, `bench/run.sh guile`) 56 programs go from
0.51 to 0.39, and 49 of them are faster than there.

| | form by form | a file at once |
|---|---:|---:|
| `ctak` | 2.97 | 0.15 |
| `fibc` | 2.62 | 0.31 |
| `nucleic` | 5.51 | 1.10 |
| `ray` | 5.64 | 1.20 |
| `simplex` | 5.01 | 1.81 |
| `triangl` | 5.80 | 2.89 |
| `maze` | 3.25 | 1.74 |
| `slatex` | 18.40 | 11.00 |
| `divrec` | 4.41 | 2.68 |
| `ack` | 7.69 | 4.94 |
| `conform` | 8.56 | 5.62 |
| `graphs` | 6.54 | 4.68 |
| `tak` | 2.66 | 1.92 |

`fib` reads 12% slower and `nqueens` 7%. `fib`'s loop is the same Lisp code to
the letter both ways, so that is where the compiler's output lands in memory.
Slowest against Guile are `string` (8.7), `compiler` (2.4) and `pi` (2.3).
