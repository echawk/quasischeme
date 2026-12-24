# QSM-0.32 — Specialize a procedure on the procedures passed to it

- **Status:** done
- **Branch:** `ticket/QSM-0.32-specialize`
- **Builder:** Claude
- **Date:** 2026-12-24

"Yes, specialization next" (the human, 2026-12-24).

`src/cpspecialize.lisp` is a pass between two runs of cp0: a call that
passes a known procedure to a known procedure becomes a call of a copy
without that parameter, in whose body the argument's calls are direct, and
cp0 then inlines the small ones. The file's head says which calls qualify.
It is portable: nothing in it is SBCL's. `QUASISCHEME_SPECIALIZE=0` turns
it off.

Beyond the ticket's words, an argument that *makes* a procedure
(`(make-row->func 1 -1)`) is inlined first, or `matrix`, the program the
ticket was for, would gain 4% and not 17%.

## Times

x86-64, seconds, the best of two runs, with the pass off and on in the same
build, alternating:

| program | off | on | ratio |
|---|---:|---:|---:|
| Chicken's `integ` | 0.343 | 0.018 | 0.05 |
| Bigloo's `sieve` | 0.716 | 0.575 | 0.80 |
| `matrix` | 2.02 | 1.69 | 0.84 |
| Chicken's `matrix` | 0.213 | 0.172 | 0.81 |
| Chicken's `dfa` | 0.0245 | 0.022 | 0.90 |
| Chicken's `graphs` | 0.0596 | 0.0551 | 0.92 |
| Chicken's `lattice` | 0.359 | 0.331 | 0.92 |
| `cpstak` | 6.5 | 6.27 | 0.96 |
| `lattice` | 3.49 | 3.38 | 0.97 |
| `graphs` | 2.65 | 2.61 | 0.98 |
| Bigloo's `queens` | 1.45 | 1.45 | 1.00 |
| `nucleic` | 2.27 | 2.32 | 1.02 |
| `mazefun` | 1.87 | 1.98 | 1.06 |

- `cpstak` can't gain: each call makes a new continuation, so no copy fits
  the next. `queens` gets every copy it could, but its time goes to a loop
  that calls no procedure passed to it.
- `mazefun` is 6% slower from the command line and 5% faster in an SBCL
  that loads the sources, both every time, with the same bytes allocated.
  Its time is in `list-read`, a small loop this doesn't touch, so I take it
  for where the code lands in memory, not for the pass.
- Thirteen more programs that get copies (`compiler`, `peval`, `slatex`,
  `kanren`, `puzzle`, `boyer`, ...) are within 3% either way. The rest of the
  three suites get only a copy of the timing harness's own loop, and weren't
  all timed.
- Expanding and optimizing a program takes up to a third longer where
  copies are made (`kanren`, 0.64 to 0.96 s), and less than a tenth
  elsewhere.

## Tried and dropped

- Copying a made procedure for its own arguments too: `graphs` got 8%
  slower and allocated 11% more, its closures holding more variables.
- Refusing an argument with several free variables where closures would
  hold it: `graphs` went from 3.0 s to 4.6 s, since cp0 already knew that
  procedure and the rule took it away.
- A second round of the pass: more copies, no program faster.
