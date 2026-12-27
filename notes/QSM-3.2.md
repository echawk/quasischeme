# QSM-3.2 — Tail calls on every host

- **Status:** done
- **Branch:** `ticket/QSM-3.2-tail-calls`
- **Builder:** Claude
- **Date:** 2026-12-27

ECL (its C and its bytecode) and ABCL keep a frame for each tail call that isn't
a jump in the Lisp we write. A loop round by procedures not known where they're
called ran out of stack after some 10,000 turns, and recursion 1,000 to 10,000 deep
did too.

**What was considered**

| | cost | why not |
|---|---|---|
| A trampoline: a tail call returns the procedure and arguments to its caller, which calls them | every call that isn't a tail call checks what it got | it slows all the code, for the few loops that need it |
| A trampoline only every so many calls, thrown to from the call | an increment and a comparison for each such call | it works where only tail calls' frames are in between, so the trampoline is set up at each call that isn't one |
| Emptying the stack every so many calls, by a capture | the same, and a capture of the frames pushed since the last | chosen |

**How.** A tail call of a procedure that isn't known counts itself, and so does a
call at a capture site. The 400th since the last time captures the continuation as
`call/cc` does, throws to the base, and is made in the continuation re-entered
(`call-with-empty-stack`, src/continuations.lisp). The frames of tail calls that
are over aren't in it, and those that wait are on the heap, so recursion is no
longer bounded by the stack either where its calls are capture sites. It is Baker's
"Cheney on the M.T.A.", with the capture machinery in place of continuation-passing
style. Nothing changes on SBCL and CCL, whose tail calls are proper:
`tail-calls-counted-p`.

What it needed:

- The analyses that say a call can't capture count such a call as one that does. A
  procedure is unsafe if its own tail calls can lead back to it, unless as labels
  (`find-tail-cycles`); a parameter called in tail position isn't a safe one; and
  a whole program without `call/cc` has sites.
- ECL's bytecode makes jumps only of a `tagbody`, not of a `labels` procedure's
  call of itself. Such a procedure gets a loop inside (`self-call-loops`).
- Lisp code that calls a Scheme procedure and goes on after it has no frame. The
  primitives in `*barrier-primitives*` push one that says so. The others say so with
  `with-stack-kept` (src/core.lisp): the expander's entry points, custom hashtables,
  custom ports, parameters' converters, and a winder's after. **New Lisp code that
  calls a procedure it's given needs one or the other**, for `call/cc` as for this.

**Tests.** `QUASISCHEME_TAIL_CALLS=N` counts to N on any Lisp. With 1, SBCL empties
its stack at every counted call, and passes R5RS, R7RS, R6RS (8,902), the
core-language, library, optimizer and continuation suites; that found the
Lisp callers above, and an older fault: a closure made in a machine that is resumed in
a compiled copy could have its parameter list taken for a call
(`call-through-variables`). tests/run-continuation-tests.lisp has loops and deep
recursion for every host, and runs all its cases again counting to 3; difftest.py
has a configuration, `counted-tail-calls`.

ABCL didn't load any more: a `dolist` with a declared variable and a result form
(`append-any-strings`, since QSM-0.53), where the variable is NIL. ABCL checks the
declaration there, and may. Its loops of three million tail calls (direct,
through `apply`, in continuation-passing style, under `dynamic-wind`) finish in an
8 MB stack; its suites were not all run again.

**Cost.** Eight small programs take as long with the counting as without on ECL
and on ABCL, within what they differ from run to run.
