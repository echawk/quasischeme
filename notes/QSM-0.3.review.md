# Review: QSM-0.3 — Portable process-group cap and check runner

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-01
- **Commit reviewed:** 1a8b49b, with the cap and CLI lock verification fixes included in the merge.

## Verification

In a fresh scratch clone, merged with current main, the following passed:

```sh
scripts/cap 30 python3 -B tests/test-check.py
scripts/check.sh --quick
```

All 11 harness tests passed. The quick check finished in 36.46 seconds on
macOS/arm64 with SBCL 2.6.10. Syntax-case was 17/17, R7RS 978/978,
R5RS 189/189, continuations 45/45, and interop 116/116. ECL and CCL
accepted the runner's default argument separation in direct launcher
checks.

A symlink at `build/check/cli.lock` originally truncated its target before
the full runner acquired the lock. The fixed runner leaves the target
untouched, emits failure tallies for the affected suites, and exits
nonzero. A termination signal during a locked child wait originally
deadlocked the cap. The fixed cap unwinds from the wait before cleaning
up the process group.

The full runner covered the configured phases and reported underlying
R6RS and SRFI 148 problems through its failure path. The full check is
not green. QSM-0.4 owns the complete baseline run.

## Checklist

- [x] Quick acceptance command passed and full phase coverage checked
- [x] Scope, dependency list, and documented interfaces preserved
- [x] Error paths and adversarial cases exercised
- [x] Harness keeps output in the checkout
- [x] No generated files changed

## Roadmap amendments

None.
