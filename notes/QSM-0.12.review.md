# Review: QSM-0.12 — Differential and generative testing

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-04
- **Commit reviewed:** `62dccd2`

## Verification

The 16 harness tests and five SBCL quick suites passed in a fresh checkout. One fixture forces
an upstream output to differ while O0 and O2 agree. The runner reports
failure and saves the reduced program and all outputs. Other cases
cover an absent oracle, the alternate Debian Chez executable name,
and the Racket program header.

The fixed-eight CI command passed locally. Seeds 42–61 agreed across
five QuasiScheme configurations and four upstream implementations.
Seeds 100–123 agreed with escape continuations. An independent run
used deeper programs with an inherited optimizer setting of 1.
All ten seeds, 700–709, agreed with the explicit O0 and O2 settings.

The workflow YAML parsed and its shell commands passed Bash syntax
checking. The hosted CI run awaits a push. The broader local full
check reported the sandbox's socket and process-priority restrictions
in the SRFI system suite. The differential stage was also run directly
with the same fixed range and arguments as the full check.
