# QSM-0.37 — Unboxed complex numbers

- **Status:** done
- **Branch:** `ticket/QSM-0.37-complex`
- **Builder:** Claude
- **Date:** 2026-12-24

`src/cptypes.lisp` has a type for complex numbers of two flonums. `+`, `-`
and `*` of two such, or of one and a flonum, are again one, as is
`(make-rectangular x y)` of two flonums, and the parts of one are flonums.
Where the types are known, these are open-coded on the parts, by the same
formulas as the general procedures (`generic+` and so on), and a loop's
variable of the type is declared, so SBCL keeps it in one register.

There are no versions of procedures for complex arguments, as there are for
flonums: only what inference finds is unboxed. Complex arithmetic starts from
literals and `make-rectangular`, which show their type, more often than
real arithmetic does.

`mbrotZ` takes 0.43 s of the 1.31 it took.

tests/run-optimizer-tests.lisp compares the open-coded operations with the
general ones on every combination of five parts out of 0.0, -0.0, 1.5,
-2.25, an infinity and a NaN.
