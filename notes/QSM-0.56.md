# QSM-0.56 — Procedures that calls return, inlined

- **Status:** done
- **Branch:** `ticket/QSM-0.56-returned-procedures`
- **Builder:** Claude
- **Date:** 2026-12-27

`(let ((add2 (adder 2))) (add2 x))`: cp0 inlines a variable's procedure only where
the source binds the variable to a lambda, and here the source is a call. Once cp0
has walked it, the variable is bound to what `adder` returned, a lambda, but the
walk goes on with calls of `add2` as calls of something unknown.

**How.** `cp-bind` notes such a binding: the value is now a lambda of a size that
may be inlined, the source wasn't one, and the body calls the variable. The form is
then walked again (`inline-returned`, src/cp0.lisp), and what the first walk made is
the second's source. Twice at most, for a procedure that returns a procedure that
returns one, and once more after the copies of QSM-0.32. A form without such a
binding isn't walked again.

**Where it came from.** In Racket mode `transducers` had this by accident: a lambda
was named twice, the first walk took one name off, and copies made for the
procedures passed to `transduce` had it walked again. With the names put right
(QSM-6.5) it took 45% longer.

**What it does.** `transducers` takes 0.50 ms in Racket mode, from 0.62 (0.81 of its
time); as an R7RS program 0.38, from 0.57. It is for programs built of closures:
the optimizer's output is the same as before for all 57 of r7rs-benchmarks, and for
82 of the other suites' 85. Of the three it changes, Chicken's `fread` takes 0.96 of
its time, `kanren` 1.01, and `puzzle` the same. Racket mode's 110 take 0.99 of
their time on average, Guile mode's 57 the same.

Two programs took longer with the new executable though their own code is the same:
`hash-iterate` in Racket mode by 10%, `browse` in Guile mode by 8%. Most likely
that's where the image puts the runtime's code, which each build changes; `cpstak`
varied by as much from run to run.

Compiling Racket's libraries takes 5 min 41 s, from 5 min 34 s.

`QUASISCHEME_SPECIALIZE=0` turns it off, with the copies of QSM-0.32; difftest's
`no-specialize` compares the two.

**Tests.** tests/run-optimizer-tests.lisp: a procedure returned once and twice, and
two counters made by one procedure, which must not share their count.

Every suite passes on SBCL, CCL and ECL, with the 167 command-line tests and 74
Racket programs, and Guile's own tests give what they gave. One of them,
`statprof`, crashes now and then on a busy machine, with this and without it: a
sample taken where the stack has no frame of Scheme's (`stack-ref` of 0).
