# Deep recursion

A recursion that isn't a loop costs quasischeme more than it costs Chez
Scheme: in December 2026 `ack` took 3.2 times Chez's time on
r7rs-benchmarks, `divrec` 1.9 and `nfa` 2.3. This lists what there is to
do about it, what each would cost, and what was done (QSM-0.33). How
returns avoid the processor's stack of return addresses is in
[optimizations.md](optimizations.md), "Deep recursion and the
return-address stack".

## Where the time goes

SBCL's code for a recursive procedure does four things Chez's doesn't:

1. **It may not know how many values come back.** A caller that doesn't
   looks at the carry flag and may reset the stack pointer, `CMOVB RSP,
   RBX`, and every load from the stack after that waits for it. That's so
   when the procedure ends in a call of another global function, which
   returns straight to the caller.
2. **It keeps a frame pointer**, saved and restored by each call, and a
   frame at least three words larger than what it holds.
3. **A frame is as large as the largest in the same component**, one
   top-level form's procedures.
4. **It comes back to do little.** In `(cons (car l) (f (cdr l)))` all
   that is left is to make the pair, but the frame is written, kept and
   read for it, as it is in Chez.

## The options

| Option | What it gives | What it costs | Status |
|---|---|---|---|
| One value, known to be one: the slow case of inline arithmetic isn't a tail call | `ack` 2.6 to 1.2 s, `fib` 10% | nothing seen: that call takes one more frame, and it calls nothing of the program's | done |
| The same for other runtime procedures in tail position, and for a closure's tail call of a local procedure | within noise on seven small programs | a pass over the Lisp code | tried, left out |
| Recursion that builds a list becomes a loop (`cpmodcons`) | `divrec` 40% less; lists of 100 10% less; short ones the same. No stack at all, so no depth limit | a backtrace shows no frame per element, as for a loop; only where no continuation can be captured | done |
| The same for `(+ 1 (f (cdr l)))` | as much | only right for exact integers: flonum sums would round otherwise, so the result's type must be known | not started |
| Unroll a self-call once, in line | half the calls | twice the code of each recursive procedure, so compile time | not started; cp0 could do it for small ones |
| A frame size for each procedure | less stack for a small procedure beside a big one | a change deep in SBCL's register allocator, for each processor | not started |
| No frame pointer | two memory accesses a call | the debugger, backtraces, conservative stack scanning and stack sites all follow frame pointers | no |
| A stack of our own for Scheme frames | frames of any size, cheap continuations | code no longer calls as Lisp does; it's what "no CPS" rules out | no |

## One value

`(+ n 1)` is a fixnum addition in line, a flonum addition in line, or a
call of `generic+`. In tail position that call was a tail call, and the
whole procedure returned "some number of values". It's `(values (generic+
n 1))` now, as are comparisons, `quotient` and the like
(src/numbers.lisp). With its calls also made as jumps, a call of `ack` in
(ack 3 12) takes 3.4 cycles.

## Recursion modulo cons

`cpmodcons` (src/cpmodcons.lisp; `QUASISCHEME_MODCONS=0` turns it off)
runs on the core forms every mode makes. It rewrites a procedure that
ends in `(cons x (itself ...))`, somewhere among its tail positions, as a
loop that keeps the last pair made and stores the next one in its cdr. The
file's head comment says how, and why it is only right where a
continuation can't be captured in the recursion.
