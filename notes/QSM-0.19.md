# QSM-0.19 — Inline flonum, fixnum, bitwise and struct operations

- **Status:** done
- **Branch:** `ticket/QSM-0.19-inline-operations`
- **Builder:** Claude
- **Date:** 2026-12-22

## Why

The comparison page Ethan sent (Jens Axel Søgaard's, of commit `bd7a6ed`
on an M4 Pro) has Racket mode at 1.5 times Racket CS's time over its
programs, but 268 times for `nbody-flvector`, 28 for `strcat`, 10 for
`nsievebits` and 7 for `binarytrees-struct`. The cause was the same for
most: `fl+`, `flvector-ref`, `bitwise-and`, a struct's accessor and
`add1` were calls. `fl+` also took its arguments as a list, ran its body
in a closure with the float traps masked, and boxed its result.

## What changed

- `*inline-primitives*` (`src/psyntax.lisp`) has the two- and
  three-argument flonum operations, `flsqrt`, `flabs`, `flmin`, `flmax`,
  the flonum comparisons, the rest of the common fixnum operations, the
  exact-integer bitwise ones, and flonum vectors (SRFI 4's, which are
  Chez's and Racket's). Every mode gets them. An entry can now give a
  body for each number of arguments. A form past
  `*inline-arithmetic-limit*` is compiled without the arithmetic ones,
  as it is without `+`.
- `src/racket/linklet/inline.lisp` (new) does the same for primitives only
  Racket has: `add1`, `unbox`, `mcar`, fxvectors, `unsafe-struct-ref`, and
  the reference of an imported variable in a linklet compiled whole.
- The linklet compiler knows what each procedure of a recognized `struct`
  definition does (`struct-safe-ids`), and lowers a call to the operation
  on a plain instance of exactly that type. A subtype's instance, a
  chaperone, an applicable instance or a wrong argument takes the call
  that was made before.
- cp0 moves the consumer of `call-with-values` to where the producer
  returns its values (`sink-consumer`), so a `for` loop's iteration needs
  neither procedure nor a continuation frame.
- `display` of a string, byte string or fixnum goes straight to the port.
  A byte string that isn't UTF-8 used to be changed on the way, and its
  bytes are now written as they are.

- An assertion violation from a host primitive reaches Racket code as an
  `exn:fail:contract` with Racket's words and names (`assertion-exn`,
  `src/racket/native/exn.lisp`).

## Measured

On this 4-core x86-64 Linux container, SBCL 2.6.10. Seconds for the whole
command, start-up included, with its code already compiled:

| Program | Before | After |
|---|---|---|
| `nbody-vec` 200,000 steps | 21.5 | 0.3 |
| `strcat` 10,000,000 | 10.6 | 1.1 |
| `nsievebits` 9 | 3.0 | 1.0 |
| R6RS loop of `fl+`, `fl*`, `fl/` and `flsqrt`, per iteration | 1.4 µs | 9 ns |

`nbody` (structs) took 11.2 s for 100,000 steps and takes 1.4 s for
1,000,000. Racket CS isn't installed here, so the ratio to it wasn't
measured.

Not done: struct operations across modules. An importing module calls
another's accessors, as before.

## Tests

- `tests/run-optimizer-tests.lisp`: the consumer's new place, and each
  inline operation against its procedure for every pair of a set of
  arguments that has the zeros, infinities, NaN, the fixnums' limits and
  wrong types. 19 of 19.
- `tests/racket/programs/inline-operations.rkt`: struct operations on
  subtypes, chaperones, applicable structs and wrong arguments, and the
  rest. Racket isn't installed here, so its expected output is written
  from Racket's documentation, not from a run.
- `tests/racket/programs/foreign.rkt` read a pointer from memory `malloc`
  hadn't cleared, and now clears it.
