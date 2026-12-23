# QSM-0.24 — Compare with Chez, on more suites

- **Status:** done
- **Branch:** `ticket/QSM-0.24-chez-comparison`
- **Builder:** Claude
- **Date:** 2026-12-23

The human asked on 2026-12-23 whether R7RS mode beats Chez on ecraven's
benchmarks, and for other suites. Figures: `bench/RESULTS.md` ("On x86-64,
against Chez's own procedures"). Scripts: `bench/suites.py` and
`bench/r7rs-benchmarks/bench chez-native`.

**Which figure is fair.** Chez with its own procedures: that is how a Chez
program is written. Akku's libraries make R7RS's names from slower
definitions of their own. They weren't timed again: this machine can't
reach the site they come from. The difference can't be read off the older
table, which is also from another processor (`ack` is 1.0 there and 4.0
here).

**What it says about the order of work.** Capturing continuations first
(`ctak`, `fibc`); then calls of unknown procedures (`beval`, `matrix`,
`scheme`, `leval`) and `map` with one (`deriv`, `dderiv`, `browse`); then
deep recursion (`ack`, `divrec`, `nfa`), where a component's functions
share the largest one's frame size: `ack(3, 12)` alone in a program takes
half the time it takes inside the benchmark's harness.
