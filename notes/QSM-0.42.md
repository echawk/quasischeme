# QSM-0.42 — Flonums unboxed across calls and in expressions

- **Status:** done
- **Branch:** `ticket/QSM-0.42-flonum-results`
- **Builder:** Claude
- **Date:** 2026-12-24

The ticket asked for copies of procedures for flonum arguments. Most of
that was there already (flonum versions, QSM-0.30, are made of recursive
procedures too); what cost time was the results, and arithmetic on what a
vector or a list held. All of it is in `src/cptypes.lisp`, on core forms, so
every mode gets it.

- **Results.** SBCL returns a flonum unboxed from a local procedure only if
  every way out of it does. A tail call in a procedure that is also called
  from outside broke that. Such a call is now wrapped so that it isn't a
  tail call (`%cp-flonum-result`, a sum with -0.0), but only in a procedure
  that doesn't itself always return a flonum, so no loop grows the stack.
- **Expressions.** `(- (* wr (vector-ref v j)) (* wi (vector-ref v k)))` is
  likely all flonums, which the compiler can't know. It is made twice, one
  version for flonums behind a test of its operands, the other as it was.
  A variable whose value only such expressions use is never boxed. The
  comment "Flonum expressions" in the file says when it's likely.
  `QUASISCHEME_FLONUM_EXPRESSIONS=0` turns it off; `difftest.py` has a
  configuration for it.
- The inference takes up to 24 turns to settle, from 12, and doesn't look
  into a branch the test's type rules out.

## Times

FIGURES42

`mbrotZ` works on complex numbers (QSM-0.37). `fft` still boxes every flonum it
stores in the vector (QSM-0.43).

## Tried and dropped

- Putting the unlikely version of an expression first or last: SBCL orders
  the code its own way, and `fft` ran 15% slower with the test turned round.
