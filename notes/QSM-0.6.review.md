# Review: QSM-0.6 — Repository hygiene

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-02
- **Commit reviewed:** `eeb08fa`

## Verification

In a fresh clone, all 13 harness tests passed. The independent SBCL quick
check passed syntax-case 17/17, R7RS 978/978, R5RS 189/189, continuations
45/45 and interop 116/116.

The Git index contains no differential-test bytecode. In a linked
worktree, an untracked macOS path was ignored, the same file was diagnosed
after staging, and a binary working copy was skipped. The three exceptions
refer to existing paths in upstream code and test fixtures.

Using the rebuilt CI-repair CLI, an external destination reached through
a symlink stayed empty after all three generated programs agreed across
default, O0 and no-fast. The harness regression verifies that an actual
disagreement leaves the program and output in the requested directory.
Source archives continue to run the suites without a Git index.

The ticket changes harness tooling. It adds no compiler or runtime changes
and no conformance floors.
