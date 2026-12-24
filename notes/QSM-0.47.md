# QSM-0.47 — What range an integer is in, and cheaper vectors of numbers

- **Status:** done
- **Branch:** `ticket/QSM-0.47-index-types`
- **Builder:** Claude
- **Date:** 2026-12-24

A hand-written `fft` (docs/flonum-vectors.md) showed what's left between it
and the compiled one: tests of the index, of its overflow, and of the
vector, at every access.

- **Ranges.** `src/cptypes.lisp` had one type for the fixnums. It has four
  now: an index (from 0 to a sixteenth of the fixnums), a small negative, and
  the rest above and below. Arithmetic works on the ranges
  (`integer-result-type`), a comparison narrows both sides in each branch
  (`comparison-facts`), and one the ranges decide is folded. An index is
  told to the host as `(integer 0 n)`, so a sum of two needs no overflow
  test. `QUASISCHEME_INTEGER_RANGES=0` turns the arithmetic and the
  comparisons off; `difftest.py` has a configuration for it.
- **Vectors of numbers.** All of SRFI 4's are open-coded, where only the
  f64vectors were. The call that reports a wrong argument is followed by one
  the host knows never returns (`qs::not-reached`), so what comes after it
  knows the vector's type, and a loop tests it once. The same goes for
  bytevectors.

## Times

Seconds, 10,000 transforms of 1024 numbers, in one process:

| | before | after |
|---|---:|---:|
| `fft` on a vector | 0.61 | 0.58 |
| `fft` on an f64vector | 0.76 | 0.21 |
| the same by hand in Common Lisp, a vector | 0.48 | |
| the same by hand, an f64vector | 0.12 | |

The other r7rs-benchmarks that use vectors (`array1`, `puzzle`, `quicksort`,
`matrix`, `triangl`, `simplex`) don't change: their tests are predicted and
cost next to nothing. So the ranges matter to vectors that hold no
descriptors, where nothing else is left.

## Tried and dropped

- **Common subexpressions (QSM-0.39) and moving code out of loops
  (QSM-0.40)**, by hand, on the two programs with the most to gain. `fft`
  with every repeated index and element named once took the same time, on
  either kind of vector; `simplex` with the row of its inner loop named once
  gained 1 to 2%. A second load comes from the cache, and its test is
  predicted. Moving a load out of a loop also needs to know that no store in
  the loop reaches it, which Scheme's nested vectors don't show. Neither
  pass is written.
- Scanning a port's buffer directly for a token's end, and for the end of
  whitespace: `read1` and `sum1` within 3%. What's left of `read` is spread
  over interning, the list and the dispatch (QSM-0.38).
