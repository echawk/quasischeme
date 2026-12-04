# QSM-0.12 — Differential and generative testing

- **Status:** review
- **Branch:** `ticket/QSM-0.12-upstream-differential`
- **Builder:** Codex
- **Date:** 2026-12-04

## What changed

`difftest.py` compares QuasiScheme with Chez Scheme, Chibi Scheme,
Racket and GNU Guile. It reports absent executables and tests the
remaining configurations. Chez and Racket get a native program header.
Their generated forms are identical to the R7RS forms used elsewhere.

The existing Python generator supplies the optimizer property. Each
mutation is local to one operand, so differences in the order of
operand evaluation do not change program results. The standalone
configuration `O2` pins optimizer level 2 even if the caller set
`QUASISCHEME_OPTIMIZE`. There is no new Lisp test dependency.

`scripts/check.sh --full` selects seeds 42 through 49 with optimizer
levels 0 and 2. It requests all three new oracles. GitHub Actions runs
those seeds against Chez and uploads any reduced reproducers.

## Verification

| Check | Outcome |
| --- | --- |
| SBCL quick suites | syntax-case 17/17, R7RS 978/978, R5RS 189/189, continuations 45/45, interop 116/116 |
| Harness fixtures | 16 passed. Missing oracle, native language headers, preserved outputs and fixed harness seed range covered. |
| All four upstream oracles | Seeds 42 through 61, 20/20 agreed across nine runs per seed |
| Hosted job's differential command | Seeds 42 through 49, 8/8 agreed locally with Chez and six QuasiScheme configurations |

The first upstream probe found a seed that printed vectors of differing
lengths on Chez and Chibi. Its mutation could change a sibling operand.
After the generator change that seed and the rest of the checked range
agree. The harness fixture also forces one upstream result to differ
while O0 and O2 agree, and verifies the failing exit and artifact.

## Reproduction

```sh
scripts/cap 75 python3 -B tests/test-check.py
scripts/cap 225 scripts/check.sh --quick
scripts/cap 320 python3 -B tests/fuzz/difftest.py --count 20 --seed 42 \
  --configs O0,O2,no-fast,interpret,gc-stress \
  --oracles chez,chibi,racket,guile --keep build/check/difftest
```

Verification used the native SBCL 2.6.10 image from the public report API
ticket on arm64 macOS. The ticket changes Python, CI and documentation.
No compiler sources, generated artifacts or runtime dependencies changed.
