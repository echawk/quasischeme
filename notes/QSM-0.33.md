# QSM-0.33 — Deep recursion

- **Status:** done
- **Branch:** `ticket/QSM-0.33-deep-recursion`
- **Builder:** Claude
- **Date:** 2026-12-24

Brought back by the human on 2026-12-24 ("Yes, bring it back"), with the
goal of every optimization there is.

## What changed

- docs/deep-recursion.md: where the time goes, the options, their costs.
- The out-of-line case of inline arithmetic and comparisons returns one
  value known to be one (src/numbers.lisp).
- `cpmodcons` (src/cpmodcons.lisp): recursion that builds a list is a
  loop. Its list head is on the stack.

## Tried and left out

A pass over the translated Lisp that wrapped tail calls of any runtime
procedure known to return one value in `VALUES`, and a closure's tail call
of a local procedure whose calls all end in such, so that SBCL returns
from the local procedure in registers. Seven small programs were within 3%
of the same without it.

FIGURES
