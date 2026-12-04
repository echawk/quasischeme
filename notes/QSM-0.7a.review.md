# Review: QSM-0.7a — ECL report suites and SBCL-reference guard

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-04
- **Commit reviewed:** `a1d0f73`

All 15 harness tests and the five SBCL quick suites passed in a fresh
checkout. A separate checkout with a guarded circular datum and a
read-time reference available outside SBCL failed at 1,699 references.
The unchanged source tree counted 1,698.

On ECL 26.5.5 the direct report runners passed R5RS 189/189, R7RS
978/978, and the public API smoke test 3/3. The cold serial check
passed the initial syntax-case suite 17/17. The full ECL quick
check still requires the interop repair. In a separate probe
`FUNCALL` of a quoted compiled function failed on ECL, and
the warmed interop runner identified missing
`trivial-cltl2:variable-information` as a distinct failure.

## Roadmap amendment

QSM-0.7a records the verified ECL and guard work. QSM-0.7 still
requires all five ECL quick suites, including interop.
