# QSM-0.5 — Crash-safe Racket and library caches

- **Status:** review
- **Branch:** ticket/QSM-0.5-crash-safe-caches
- **Builder:** Codex
- **Date:** 2026-12-01

## What changed

- Linklet metadata and compiled modules publish completed sibling
  temporary files. Malformed metadata is read as a cache miss.
- A failed read of a cached Racket module falls back to its source.
  A failure while evaluating the module propagates to the caller.
- Saved Racket images with a missing footer or a failed exec are
  rebuilt and published at the exact cache filename.
- The library cache tests registration and dependencies before
  installing an entry. It loads a newly compiled fasl successfully
  before publishing it.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | Publish .zo, .fasl, .meta, and saved images atomically | The metadata test exercises overlapping writers and failure before publication. The CLI tests inspect the published artifacts. |
| 2 | Rebuild entries that fail to load | The library registration and Racket metadata unit tests cover malformed entries. The CLI fixtures truncate .zo, .fasl, and saved images, and test rejected exec. |
| 3 | Kill and rerun a cold Racket program | The runner signals the process-group cap after the first metadata file appears, verifies the cold run produced no output, and reruns with the same cache. |
| 4 | Kill and rerun with the compiled-library cache | The runner signals the cap while a temporary library source is present, reruns with the same cache, and verifies the published fasl is rebuilt after corruption. |

## How I tested

```sh
make -C contrib/cli
python3 -B tests/test-cache-recovery.py --limit 900
scripts/check.sh --quick
scripts/cap 150 sbcl --dynamic-space-size 4GB --control-stack-size 500MB --script tests/run-library-tests.lisp
scripts/cap 90 sbcl --dynamic-space-size 4GB --control-stack-size 500MB --script tests/racket/cache-metadata.lisp
scripts/cap 210 ecl --norc --load tests/run-host-load-tests.lisp --eval '(ext:quit)'
```

The SBCL quick suites passed at 17/17, 978/978, 189/189, 45/45, and
116/116. The library suite passed 74/74. The focused Racket metadata
and load checks passed. The ECL host test printed `HOST-RUNTIME: PASS`.

## Environment notes

SBCL 2.6.10 and ECL 26.5.5 on macOS/arm64, with the existing Racket
9.3 source tree. Caches and CLI fixtures were isolated under build/check.
The final Racket verification image skipped Guile preloading to shorten the
build. The preceding normal build completed with Guile boot enabled.

## Deviations from the roadmap

None.

## North-star hooks

Cache publication stays local to each entry's directory. Recovery uses
the original source and normal loading paths.

## Known gaps / follow-ups

The shared-runtime smoke is the ECL check used before QSM-0.7. Saved
image validation covers truncation and rejection by exec. Damage with
an intact footer can still cause an SBCL startup error after exec.

## Questions for the reviewer

None.

## Recovery evidence

The cold CLI run completed both kill-and-rerun cases and replaced the
damaged library and module cache entries. The saved-image phase passed
separately on a warmed cache after fixing the type-less destination
rename. The saved-image phase covered both truncation and insufficient
execute permissions.
