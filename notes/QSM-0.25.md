# QSM-0.25 — Smaller heap and stack

- **Status:** done
- **Branch:** `ticket/QSM-0.25-memory`
- **Builder:** Claude
- **Date:** 2026-12-23

The human, on 2026-12-23: "it is a tad strange that quasischeme needs as
big of a heap as it does; that points to me a leak somewhere in
compilation (or some lifetime is being extended too much)". The
measurements, and what was found, are in `docs/memory.md`.

Each figure is the smallest heap or stack, searched for by halves, with
which the command exits 0 and no exhaustion is printed.

## Wrong answers, fixed

The test of the inline flonum operations had been interpreted, since SBCL
failed to compile it, so it tested nothing inline. Compiled, it showed:

- `flmax` and `flmin` of a number and a NaN, in line, gave the number:
  SBCL takes `(>= a b)` to follow from `(not (< a b))`. They give a NaN, as
  the procedures, Chez and Racket do.
- `(fl+ -0.0 -0.0)` gave 0.0 when called as a value, and `(flmax 0.0 -0.0)`
  the first argument where Chez and Racket give the second.

The same test shifted 1 by 1,000,000,007 bits, a number of 125 MB: that
was the rest of its 1.5 GB. It shifts by a thousandth of that now.

## Not measured

macOS and arm64; Guix, LilyPond and Guile's own test suite.
