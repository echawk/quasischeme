# QSM-0.21 — Racket mode timed against Racket CS

- **Status:** done
- **Branch:** `ticket/QSM-0.21-racket-workloads`
- **Builder:** Claude
- **Date:** 2026-12-23

`bench/workloads.py` times the 110 programs of the published QuasiScheme
comparison (webracket's `benchmarks/closures`) in Racket mode and in
Racket CS 9.3, checks both answers and keeps the times in
`bench/workloads/results.json`. `bench/README.md` says how to run it.

- `bench/workloads/emit.rkt` evaluates the definitions of webracket's
  `run.rkt` without its requires, so it needs only `racket/base` and
  friends. Webracket is fetched at commit `1e08b1b` into
  `build/external/`; none of it is copied here.
- A program times 36 batches of its work in one process. A run's time is
  the median of the last twelve, the time kept the median of three runs.

## The clock

SBCL's `get-internal-real-time` reads `CLOCK_MONOTONIC_COARSE` on Linux,
which moves every 4 ms: most of these programs' batches took 0 or 4 ms.
`current-jiffy`, Guile's `get-internal-real-time` and Racket's
`current-inexact-monotonic-milliseconds` read `CLOCK_MONOTONIC` there.
Racket's `current-gc-milliseconds` was in microseconds and is now in
milliseconds.
