# QSM-0.52 — Allocation in Racket mode: memory kept between collections

- **Status:** done
- **Branch:** `ticket/QSM-0.52-map-sqrt`
- **Builder:** Claude
- **Date:** 2026-12-26

The 110 Racket programs took 0.86 times Racket CS's time. The ones furthest
behind (`scheme-c2`, `dderiv`, `deriv`, `combinators`) spend it making pairs and
closures.

**Memory given back.** `deriv`'s samples came in runs: about 1.75 ms each for a
nursery or two, then 2.55 ms each for the next, changing at a collection. In the
slow runs every page was a page fault. SBCL's `collect_garbage` gives the heap's
free memory back to the system (`remap_free_pages`) when it collected
generations 0 and 1, which it does every few collections however little is live.
Its `small_generation_limit` says which collections count as big; the command
line sets it to 2, from 1. Memory still goes back after a collection of an older
generation. Only the first nursery is slow now.

With that gone, nursery sizes were timed again on 12 programs: 8 MB is 10 to 60%
slower than 64, 16 MB mixed, 32 the same. 64 stays. `QUASISCHEME_NURSERY` had
no effect in Racket mode after the first collection, because the saved image
already had the hook that sets it back; fixed.

**`map`** made its list backwards and reversed it. It makes it in order now,
adding to the last pair. A continuation captured in the procedure would share
that list, so once one has been captured (its frame was promoted) the loop goes
on from a copy, as a resumed one does.

**`sqrt`** of a positive flonum is the instruction, in every mode, where Guile
mode alone had it.

| Racket mode, ms (best of 3) | before | after | Racket CS |
|---|---|---|---|
| deriv | 2.45 | 1.71 | 1.23 |
| gcbench | 1.78 | 1.22 | |
| cps-fib | 1.95 | 1.53 | |
| peval | 1.19 | 1.13 | 0.68 |

Over all 110 the average is 0.85 times Racket CS's time. R7RS mode's programs
that allocate take 1% less on average (16 programs).

Not done: `nfa` (2.0 times) has two self calls that aren't tail calls, and the
return by jump (`docs/continuations.md`) is for one.
