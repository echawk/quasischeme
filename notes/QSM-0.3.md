# QSM-0.3 — Portable process-group cap and suite runner

- **Status:** review
- **Branch:** `ticket/QSM-0.3-portable-check`
- **Builder:** Codex
- **Date:** 2026-12-01

## What changed

- `scripts/cap` starts the command in a separate process group, preserves
  a normal exit status, and kills the group on timeout before returning 124.
- `scripts/check.sh` selects suites for SBCL, ECL, or CCL, compares
  machine-readable tallies with `docs/harness/baseline.md`, and reports
  unexpected exits, missing tallies, failures, and capped commands.
- The quick run compiles the API before the remaining core suites share
  its ASDF cache. The full run adds the other Lisp runners and, on SBCL,
  rebuilds the CLI and runs the CLI, SRFI, and differential suites.
- Matching differential errors or timeouts now fail the comparison.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | Portable cap with group cleanup and status 124 | Shell exit and child heartbeat tests. Linux and macOS fixture runs each passed nine tests. |
| 2 | Hermetic, machine-readable suite checks | Fixtures exercise all three host launchers, baseline regressions, missing tallies, and cache redirection. |
| 3 | Quick under three minutes and full suite coverage | Actual SBCL quick run passed all five suites in 166.84 seconds. Full dispatch is covered by fixtures, and the real full run built the CLI and reached the bundled SRFI programs. |
| 4 | Output inside the checkout | Logs and cache paths are under `build/check/`. A test rejects a symlink that would move those outputs outside the checkout. |

## How I tested

```sh
scripts/cap 40 python3 -B tests/test-check.py
/usr/bin/time -p scripts/check.sh --quick
scripts/check.sh --full
```

The [quick tallies](QSM-0.3/quick.txt) were syntax-case 17/17, R7RS 978/978,
R5RS 189/189, continuation 45/45, and interop 116/116. The full run
reported a missing tally from a silent R6RS abort and continued to
independent suites. A capped direct R6RS retry passed 8902 with zero
failures. The CLI phase passed 51 of 51 cases. Bundled SRFI 148 reached
its existing 120-second cap. The already-failing full verification
was stopped after the CLI and SRFI checks had produced evidence. A
[separate differential run](QSM-0.3/difftest.txt) passed all eight seeds
across six configurations.

## Environment notes

SBCL 2.6.10 on arm64 macOS ran the actual suites. The fixtures ran on
macOS and in a Linux Python 3.12 container. The SRFI system suite needed
local socket and process-priority permissions. Each suite run kept logs,
ASDF output, temporary files, and mode caches under its own
`build/check/` directory. The checkout for QSM-0.3 lacked optional
external Racket assets.

## Deviations from the roadmap

The starter baseline uses the recorded SBCL floors and QSM-0.14 host
smoke expectations. A suite without a recorded floor still requires a
positive passing count and zero failures. The full ECL and CCL checks
report the SBCL CLI phases as skipped. Their host-specific suite status
belongs to QSM-0.7 and QSM-0.8.

## North-star hooks

Every invoked suite emits one result with a host, suite, pass count,
total, and status. Baseline updates can add floors without changing the
runner.

## Known gaps / follow-ups

This change verifies the runner and its error reporting. The full run
caught the R6RS abort described above. QSM-0.4 records the comprehensive
per-host and mode results.

## Questions for the reviewer

None.
