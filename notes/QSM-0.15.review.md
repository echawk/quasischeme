# Review: QSM-0.15 — Verify the public report APIs on installed Lisp hosts

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-02
- **Commit reviewed:** `17e7bb2`

## Verification

The report API runner passed 3/3 on SBCL 2.6.10, ECL 26.5.5 and
ABCL 1.9.2. The documented Java 25 and JNA launcher passed. In a fresh
review checkout, the initial ASDF loads were `:r5rs` on ECL,
`:r6rs` on ABCL and `:r7rs` on SBCL. Each exposed all three
packages and passed the Unicode identifier, weak table and R6RS
vector probes. ECL's table reported native synchronization.

The independent SBCL quick check passed all five suites. The rebuilt
CLI agreed in four additional cases across seven configurations.
The SBCL runtime runner passed 4/4. ECL directly passed R5RS 189/189,
R7RS 978/978, syntax-case 17/17 and continuations 45/45. The three
malformed `apply` cases no longer overflow ECL's condition converter.

CCL 1.14 darwinarm64 rejects the code for a large closure while
compiling psyntax. The same `:SIMM9` error occurs compiling the
standalone 40-variable closure in the handoff. A 24-variable control
case compiled and ran. Clasp was unavailable.

The cold ECL quick harness hit its compilation cap. The ECL interop
runner also has failures on the original and reviewed revisions.
These gaps stay with the existing ECL portability work. No generated
files, vendor files or SBCL reference allowances changed.

## Roadmap amendment

QSM-0.15 records the public API verification requested after the
runtime-only QSM-0.14 smoke test.
