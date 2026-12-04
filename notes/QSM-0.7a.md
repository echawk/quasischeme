# QSM-0.7a — ECL report suites and SBCL-reference guard

- **Status:** review
- **Branch:** `ticket/QSM-0.7a-ecl-reference-guard`
- **Builder:** Codex
- **Date:** 2026-12-04

## What changed

`scripts/check.sh` counts source references to SBCL packages that
can reach the Lisp reader without `:sbcl`. It stops before running
suites if the count rises above the baseline. The dedicated compiler
and VOP files are excluded. The checker distinguishes feature guards,
quoted forms, character literals and comments. Its standalone report
gives the source location for each reference.

The ECL checker gives the first suite time to compile the native
expander and runs the suites serially. The baseline records the verified
R5RS and R7RS floors. AGENTS.md gives the direct ECL runner invocation.

## Verification

| Check | Outcome |
| --- | --- |
| SBCL quick | syntax-case 17/17, R7RS 978/978, R5RS 189/189, continuations 45/45, interop 116/116 |
| Harness fixtures | 15 passed, including a new unguarded reference that prevents suite execution |
| Reference count | 1,698 on this checkout |
| ECL 26.5.5 | report APIs 3/3, R5RS 189/189 and R7RS 978/978, with zero harness errors |

```sh
scripts/cap 75 python3 -B tests/test-check.py
scripts/cap 35 python3 -B scripts/sbcl_refs.py
scripts/cap 235 scripts/check.sh --quick
scripts/cap 470 ecl --norc --load tests/run-report-api-tests.lisp --eval '(uiop:quit)'
scripts/cap 110 ecl --norc --load tests/run-r5rs-tests.lisp --eval '(uiop:quit)'
scripts/cap 110 ecl --norc --load tests/run-r7rs-tests.lisp --eval '(uiop:quit)'
```

The ECL suites reused the ASDF outputs made by the report API runner.
Library caching was disabled. Logs and temporary files are under
`build/check/qsm-0.7-ecl/`.

## Remaining ECL quick work

The full ECL quick check stays open as QSM-0.7. ECL rejects direct
`FUNCALL` of a quoted compiled function. The installed
`trivial-cltl2` also lacks the lexical environment functions used by
the Scheme macro bridge on ECL. A warmed interop probe reached 88 of
116 passing cases. The quick check retains the interop suite and
reports its failure.
