# QSM-0.27 — Cheaper continuations

- **Status:** done
- **Branch:** `ticket/QSM-0.27-continuations`
- **Builder:** Claude
- **Date:** 2026-12-23

The human, on 2026-12-23: "seems like continuations, cross library
inlining, and number types are the big easy wins". In r7rs-benchmarks,
`ctak` took 5.4 times Chez's time and `fibc` 3.8 (QSM-0.24).

## What changed

- `src/return-continuations.lisp`: a continuation called as the last
  thing its `call/cc` does, through loops and known procedures, is a
  return, and the `call/cc` goes away. docs/continuations.md, section 3.
- An escape (`escape-call/cc`) looks for its catch itself on x86-64, not
  with a handler, and passes one value without a list: 20% less.
- A re-entry continues the frames one after another (`resume-frames`),
  and re-establishes only those with an extent.
- Racket's `let/ec` is `escape-call/cc`, not two writes to a weak table.

| | before | now | Chez or Racket CS |
|---|---:|---:|---:|
| `ctak` 32 16 8 | 2.9 s | 0.13 s | 0.54 s |
| `fib` with `fibc`'s continuations, 27 | 0.35 s | 0.005 s | 0.1 s |
| 100 threads built on `call/cc`, a switch | 3.0 µs | 0.5 µs | 0.05 µs |
| Racket: `let/ec` around a named `let` | 1.02 µs | 0.02 µs | 0.09 µs |
| Racket: `let/ec` around a `for` | 0.97 µs | 0.28 µs | 0.12 µs |

## Wrong before, fixed

- **A memory fault.** cpdx put `call-with-values`' consumer on the stack
  though the producer could capture a continuation, whose frame holds the
  consumer: re-entered, it called a closure that was gone. `(call-with-values
  (lambda () (dynamic-wind before (lambda () (call/cc ...)) after)) (lambda
  (c d) ...))` with a free variable in the consumer was enough.
- Racket mode: `call-in-continuation` with an escape continuation returned
  `(#:call-in)`; its `continuation-marks` had the marks of the call that
  asked; an escape continuation called late, and a bad argument of
  `call/ec`, raised other exceptions than Racket CS's.
