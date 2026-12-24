# QSM-0.48 — The optimizer knows R6RS's primitives in every mode

- **Status:** done
- **Branch:** `ticket/QSM-0.48-r6rs-primitives`
- **Builder:** Claude
- **Date:** 2026-12-24

`primitive-symbol-p` (`src/psyntax.lisp`) says which names are the host's own
procedures, and every pass from cp0 on asks it. Its table held R5RS's and
R7RS's names only. So `fl*`, `fx+`, `bitwise-and`, `f64vector-ref` and the
others that R6RS and the SRFIs add were unknown procedures to the optimizer,
though src/cptypes.lisp and cp0 have had rules for them all along: a flonum
from `fl*` had no type, `(fx+ 1 2)` wasn't folded, and a library's
procedure that used one couldn't be inlined elsewhere. Racket mode's `fl`,
`fx` and `unsafe-` operations are the same procedures, so it was blind to
those too.

The table has them now. It's made again when a mode has added primitives
since.
