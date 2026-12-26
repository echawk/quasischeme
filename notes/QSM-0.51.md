# QSM-0.51 — Guardians, while another thread collects

- **Status:** done
- **Branch:** `ticket/QSM-0.51-guardian-search`
- **Builder:** Claude
- **Date:** 2026-12-25

Guile's `ports.test` ended once with SBCL's "No stack pointer for ...", and
passed when run again. `after-gc-hook` runs in SBCL's finalizer thread, just
after a collection, and asks a guardian there. The guardian's search is
`sb-ext:search-roots`, which stops the other threads and reads their stacks. It
can't read one that is itself still in the collector's handler, and then ends
the process. With one thread that allocates and one that searches, it did so
within seconds each time. When it can't stop the threads at all, because a
collection is starting, it signals an error, which the program got.

`trace-roots` (`src/r6rs/guardians.lisp`) does what `search-roots` does, but
looks at the stopped threads first. If one's stack can't be read, it lets them
go on and tries again a millisecond later. After 50 tries the guardian answers
that nothing has come back, and looks again at the next call.

A guardian could also give back an object that was still in use. Whether an
object is a candidate depends on how many collections there have been, and that
was asked twice, before the search and after it. If another thread's collection
came between, an object that hadn't been looked for passed for unreachable. The
count is taken once now. The test failed 5 times in 160 from this, and since
then not in 200.

The test in `tests/run-sbcl-tests.lisp` fails each time with the old code.

`make test` stops a suite that hangs (after 15 minutes; `SUITE_SECONDS`), and
`scripts/cap` says where its threads were.
