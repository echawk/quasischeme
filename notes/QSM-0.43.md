# QSM-0.43 — Vectors of flonums, unboxed

- **Status:** done
- **Branch:** `ticket/QSM-0.43-flonum-vectors`
- **Builder:** Claude
- **Date:** 2026-12-24

docs/flonum-vectors.md has the design and what it does. `src/cpunpack.lisp`
is new; `cptypes` calls it first, so that types, unboxed expressions
and fixnum loops are found in the second version as anywhere else.

What wasn't in the design:

- **What says that a store is a flonum.** The second version is put in, the
  types are inferred, and it's taken out again where they don't show it. A
  number from outside the nest gets a test (`flonum-guards`): it's one
  that is added or multiplied and isn't an index or compared with an integer.
- **When to copy.** After twice as many accesses as elements, not as many: a
  single pass that reads and writes each element would have copied for its
  last turn.

Three things in the other modes were in `fft`'s way, and help other programs:

- **Chez mode's `vector-set!`** and its other checked mutators, comparisons
  and constructors (`chez:vector-set!`) weren't known to call no procedure.
  Each call was a place where a continuation might be captured.
- **Guile mode's `sin`, `cos`, `tan`, `atan`** were calls through the root
  variable, though Guile's compiler resolves them.
- **R7RS's name `inexact`** in Guile mode, which is Guile's
  `exact->inexact`, wasn't recognized.

Also: `(exp 0)` is 1.0 in Guile mode, as in Guile.

Checked: 6 programs in the optimizer's tests, each with the pass and without
(errors part way, one vector twice, exact numbers, NaNs and signed zeros), and a
new kind of expression in tests/fuzz/difftest.py, a nest of loops with
random stores: 360 of them agree with Chez in R7RS, Chez and Guile modes. One
difference it found isn't new: `(* 0 1.5)` is 0 in Chez and 0.0 here, as in
Guile.
