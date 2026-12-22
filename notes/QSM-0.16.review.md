# Review: QSM-0.16 — Linux: saving an executable never finishes

- **Verdict:** approve
- **Reviewer:** Claude (Opus 5.6), who also wrote the fix: not an independent review
- **Date:** 2026-12-22

## Verification

The five quick suites, the CLI script and the SBCL runner passed on x86-64
Linux with SBCL 2.6.10. In a bare SBCL the old 64-bit write takes the
upper half-word from 32768 to 0, and the new test compares that word
before and after, so it fails on the old code.

Adversarial cases: an executable made by `compile-r7rs` run from another
directory; the CLI script's executables in the R7RS, R6RS, R5RS, R3RS and
Chez modes, with their arguments and exit statuses.

Not verified: arm64 macOS, and Guile's threads (Guile is not installed
here).

## Roadmap amendments

A QSM-0.16 row, and GATE-0's range extended to it.
