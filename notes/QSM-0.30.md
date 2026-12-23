# QSM-0.30 — Number types

- **Status:** done
- **Branch:** `ticket/QSM-0.30-number-types`
- **Builder:** Claude
- **Date:** 2026-12-23

Asked for by the human on 2026-12-23, with continuations (QSM-0.27) and
inlining across libraries.

## What changed

- **The flonum versions' test** (`%cp-flonum?`) was made into a boolean by
  reading the special variable `qs:false`, and then compared with it. It's
  the type test itself now. A loop whose sum starts from an exact 0 goes
  to its flonum version after one turn; `sumfp` takes a seventh of its
  time.
- **Bounds.** In `(< i 10)`'s false branch, `i` is 10 or more, so
  `(- i 3)` stays a fixnum if `i` is one. Only `(< i n)`'s true branch and
  steps by 1 were known. Also `<=`, `>=`, `positive?` and `negative?`, a
  quotient by a constant, and a remainder by a fixnum.
- **Fixnum versions** of loops and recursive procedures that step a
  parameter by a constant (docs/optimizations.md, "Plan", item 3).
- cpcommonize doesn't merge a version with the procedure it's a copy of,
  which it did where nothing in the bodies told them apart.

## Two attempts that were slower

The first fixnum versions tested each argument after computing it.
SBCL kept the untested sum as a machine integer, so the test untagged and
tagged it again, and a counting loop took half as long again. So a step
is tested before it's made: is `i` below the last fixnum?

Versions of `ack` and `tak` were 2.4 and 1.4 times slower. They leave for
the general procedure in a tail call, and then the fast layer can't make a
deep recursion's returns as jumps. Procedures that both loop and recurse
have no version, nor do parameters given a call's result.

## Figures

Seconds, r7rs-benchmarks, best of two, before (QSM-0.28) and after:

| Program | Before | After | Chez 10.0 |
|---|---|---|---|
| sumfp | 2.47 | 0.33 | 3.62 |
| sum | 4.07 | 1.32 | 2.92 |
| fib | 4.51 | 3.12 | 3.06 |
| diviter | 2.31 | 2.19 | 1.73 |
| divrec | 3.98 | 3.80 | 2.20 |

The others I timed (`primes`, `fibfp`, `mbrotZ`, `nucleic`, `quicksort`,
`matrix`) are within 4% of before.
