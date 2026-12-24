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

FIGURES46

A script's top-level procedures still call each other through variables,
which another module may set. Guile itself makes a declarative module's
bindings known to the compiler; quasischeme doesn't yet (QSM-0.49).
