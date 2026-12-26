# QSM-0.54 — Guardians with many objects, and while other threads collect

- **Status:** done
- **Branch:** `ticket/QSM-0.54-guardian-starvation`
- **Builder:** Claude
- **Date:** 2026-12-26

CI's `sbcl` suite hung twice (2ec661e, 45cd0a9) in QSM-0.51's test: three
threads that allocate, with a collection every 512 kB, and one that asks a
guardian. The second time `scripts/cap` showed where the threads were: one in a
collection, the others stopped for it, and the three that allocate had used
nearly all the time between them. It hasn't hung here, so what follows is what
I measured here, not a diagnosis on CI's machine.

**Sleeping.** A collection's signal interrupts a sleep, which goes on afterwards
with the time that was left. So a sleep lasts as long as asked *between*
collections: with those three threads, one of 2 ms took 113 ms on average, and
a round of the test 1 to 5 s. The more often there is a collection, the longer.
The thread that was to stop the others slept, and so did the one that was to
report a hang. A guardian's search also slept, up to 50 times, to wait for
another thread's collection. It goes by the clock now, for a twentieth of a
second, and yields. In the test the threads that allocate stop by the clock
themselves.

**Many objects.** SBCL's tracer compares each object of the heap with each of
those it is to ignore, one by one, and it was given four conses for each guarded
object. That cost 4 ms an object, with the other threads stopped: 1000 took 4 s,
4000 took 15. A guardian keeps its entries in one vector now, and 4000 take
0.25 s, as 10 do. Left: 1000 objects held only by one long list take 5 s,
since the tracer follows the list again for each. So a search that the program
didn't ask for waits until ten times the last one's time has passed.

**A missed collection.** Whether to search depends on a count of collections that
a hook of SBCL's keeps, in SBCL's finalizer thread. Just after `(collect)`, or
Guile's `(gc)`, it might not have counted yet, and the guardian answered that
nothing had come back. A collection that the program asks for counts itself.
