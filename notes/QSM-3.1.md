# QSM-3.1, QSM-3.3, QSM-3.4 — ECL and CCL, and what portability still needs

- **Status:** done
- **Branch:** `ticket/QSM-3.1-portability`
- **Builder:** Claude
- **Date:** 2026-12-24

Asked for by the human on 2026-12-23: test on the other Lisps, ECL and CCL
first, and keep Lisp projects portable with fast paths beside.

Before: ECL loaded and passed R5RS and R7RS, its R6RS suite never finished
and its interop suite failed; CCL overflowed its stack on the first
program. Now both pass every suite that isn't of SBCL's own code, R6RS's
8,902 tests among them. The table, what each Lisp gets differently and the
inventory of SBCL's names are in [docs/portability.md](../docs/portability.md).

The largest finds:

- **An endless expansion.** A primitive's inline form ends in a call of
  the primitive, written `(funcall #'f x)` so as not to expand again. CCL
  and ECL turn that into `(f x)` and do. CCL ran out of stack; ECL went
  round until its binding stack was full, then compiled the thing another
  way, so all that showed was that it was slow: 100 seconds for one
  procedure of 5,000 conses.
- **NaNs on CCL.** `=`, `<` and `<=` are true of one. Float traps also came
  back on after a Lisp error that began as a hardware trap.
- **A race in SRFI 18** on every Lisp: a joiner could wake before the dead
  thread's mutexes were abandoned. Seen on ECL.
- **Weak tables shared by threads** weren't locked: ECL crashed.
- **Time on ECL.** Its suites took ten minutes or never ended; they take
  half a minute each once loaded.

ABCL (QSM-3.8) was run too, on its newest source, since Debian's 1.9.0
can't load cl-unicode. It passes 8,899 of R6RS's 8,902 tests and 977 of
R7RS's 978; the table has the rest. Its main thread has 4 MB of stack
whatever Java is told, so its suites run in a thread of their own. Two of
its faults were in float-features, which turns on the traps it's asked to
mask there, and in shifts too large for Java.

What isn't done:

- Proper tail calls on ECL and ABCL (QSM-3.2).
- The command on anything but SBCL (QSM-3.5), and ECL and CCL in CI
  (QSM-3.7).
- CCL 1.14 on ARM64, which had a compiler error in psyntax's image on
  2026-12-02. The endless expansion wasn't in it, so it may still be there.
- Clasp (QSM-3.9): not built.
- `(/ 1. (expt 10 400))` is an overflow error on CCL and ABCL: `/` is
  Lisp's own there.
