# QSM-0.18 — Tail calls and continuation marks on x86-64

- **Status:** done
- **Branch:** `ticket/QSM-0.18-tail-calls-and-marks`
- **Builder:** Claude
- **Date:** 2026-12-22

## The faults

1. `call-with-values` didn't call its consumer in tail position when the
   producer may capture a continuation. A loop that goes around through
   the consumer used more stack at each iteration, and ten million
   iterations ended in "Control stack exhausted" or a crash of the
   process. Racket's `for` expands to such a loop:

   ```racket
   (for ([i (in-range n)]) (step))   ; step calls an unknown procedure
   ```

   Plain R7RS code had it too. It was there before the optimizer work of
   today: the commit before it fails the same way.

2. `with-continuation-mark` in tail position added a mark instead of
   replacing the frame's, on x86-64 only (Racket and Chez modes), so a
   loop that sets a mark kept every one.

## The causes

1. `call-with-frame` called K inside the extent of the frame, which is on
   the stack, so SBCL couldn't make it a tail call. The frame's extent now
   ends before the call.
2. `call-with-mark` finds out that it was reached by a tail call by
   comparing its frame pointer with the one the enclosing mark's body was
   given, taken to be the stack pointer at the call. That holds on arm64.
   An x86-64 call first pushes two words, so the two never matched. The
   distance is now measured when the file is loaded.

## Tests

- `tests/run-continuation-tests.lisp`: five million iterations through a
  consumer, and a continuation re-entered in a producer whose consumer
  runs another producer. 47 of 47.
- Racket's `control` linklet test and `handlers` program failed on x86-64
  because of the marks, and pass. `tests/racket/programs/
  inline-operations.rkt` (QSM-0.19) loops three million times each way
  and sets a mark a thousand times in tail position.
