# QSM-6.12: Every NaN `eqv?` to every other

- **Status:** done
- **Builder:** Claude

`eqv?` was `eql`, which compares a NaN's bits, and amd64's `(/ 0. 0.)` has a
sign that `+nan.0` hasn't. It's `qs:scheme-eqv-p` now (`src/core.lisp`):
`eql`, and where that fails and both are flonums (or inexact complex
numbers), whether both are NaNs. `equal?`, `memv`, `assv`, `remv`, `case` and
Guile's `delv` and `sloppy-assv` go through it, and an `eqv?` table's or
hash function's key that's a NaN is one NaN (`qs:nan-key`).

Guile and Racket answer the same on every case in the tests. Chez 9.5.8
answers `#f` for some pairs of NaNs whose signs differ; R6RS leaves that to
the implementation.

It must cost nothing where no flonum is:

- the constant's type is asked first, so a comparison with a symbol, as
  `case` with one datum expands, is still one instruction;
- `(memv x '(datum ...))` with no flonum in it is still `member`, by a
  compiler macro. Without that `lattice` took 21% longer.

Eleven of r7rs-benchmarks that use `case`, `assv` or `equal?` take what they
did before, within 2%.
