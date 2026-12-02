# QSM-0.6 — Repository hygiene

- **Status:** review
- **Branch:** `ticket/QSM-0.6-repository-hygiene`
- **Builder:** Codex
- **Date:** 2026-12-02

## What changed

Git ignores Python bytecode caches, and the existing differential-test
bytecode is removed from the index. The check runner searches tracked
text for absolute home paths before starting suites. Three upstream
scripts and fixtures have narrowly scoped exceptions for their
pre-existing paths. An exported source tree still runs the suites.

For an external `--keep` destination, difftest places its scratch
programs, child temporary files and QuasiScheme caches outside the
checkout. Successful runs clean up the scratch directory. Failing cases
leave the reproducer and output under `--keep`.

## Verification

| Criterion | Evidence |
|---|---|
| Remove and ignore bytecode | `git ls-files tests/fuzz/__pycache__` was empty. `git check-ignore` reported the removed bytecode path. |
| Reject tracked home paths | The test stages a fixture, edits its working copy to include a home path, and checks the diagnostic and failure status. An untracked home path leaves the suites runnable. |
| Keep differential runs outside the tree | The test points the parent temporary and cache variables into a fixture checkout and verifies that the child uses external paths. It checks cleanup on agreement and the saved reproducer on disagreement. |

```sh
scripts/cap 90 python3 -B tests/test-check.py
scripts/cap 230 scripts/check.sh --quick
```

The 13 harness tests passed. The SBCL quick tallies were syntax-case
17/17, R7RS 978/978, R5RS 189/189, continuations 45/45, and interop
116/116.

## Environment and scope

SBCL 2.6.10 on arm64 macOS. Harness logs and caches live under
`build/check/`. The ticket changes tooling and leaves the compiler,
runtime, and conformance floors as they were.
