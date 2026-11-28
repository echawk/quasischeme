# QSM-0.14 — Portable runtime load

- **Status:** review
- **Branch:** `ticket/QSM-0.14-host-loads`
- **Date:** 2026-11-27

Replaced an unguarded SBCL infinity reference with existing portable
constants, and the gensym table's host-specific keywords with
`trivial-garbage`. `tests/run-host-load-tests.lisp` covers identity,
large positive and negative division, an error path, and Scheme evaluation.

With caches under `build/qsm-0.1/` and a 90-second cap per host, the focused
test passed on SBCL 2.6.10, ECL 26.5.5, ABCL 1.9.2, and CCL. SBCL R7RS
passed 978/978 and R5RS 189/189. Chez, Guile, and Racket suites were not run.

This ticket establishes runtime loading and basic execution. QSM-0.7 and
Milestone 3 still own full suite portability. No north-star hook changed.
