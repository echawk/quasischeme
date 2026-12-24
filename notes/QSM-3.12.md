# QSM-3.12 — Evergreen

- **Status:** done
- **Branch:** `ticket/QSM-3.12-evergreen`
- **Builder:** Claude
- **Date:** 2026-12-24

Evergreen 0.1.0 (`2f6e813`), built with iced-x86, lazy_static and libc
("Yes, just Evergreen", 2026-12-24; Clasp is skipped for now), runs
quasischeme. docs/portability.md has the counts, what still fails there and
why, and what stood in for libraries.

Its `loop` had to be mended for anything to run: `for x on list do` tested
the rest of the list for `nil`, not for an atom, so a dotted list was an
error. One line of its `compiler/bootstrap/control.lisp`; it hasn't been
reported to Evergreen's author.

Changed here, all portable: `set-compiler-macro` (src/psyntax.lisp), since
it lacks `(setf compiler-macro-function)`; `realp` is defined only where
neither `:ansi-cl` nor `:common-lisp` is a feature; `concatenate` and
`coerce` are given `(vector (unsigned-byte 8))`, not a type of our own;
comparisons of flonums ask about NaNs first (`flonum-compare`). The Guile
and Racket modes, which run on SBCL only, keep `(setf
compiler-macro-function)`.

Not run to the end there: R6RS's `base`, whose one large program compiles
for minutes and then runs out of storage; SRFI 18's threads; the core
language's tests, which print a circular list.
