# Review: QSM-0.5 — Crash-safe Racket and library caches

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-02
- **Commit reviewed:** bbc6b01 and its metadata validation follow-up.

## Verification

Built the CLI in a fresh scratch integration with main, with Guile
preloading disabled for the focused cache check. The two configuration
paragraphs from QSM-0.2 and QSM-0.5 were retained in the merge.

```sh
python3 -B tests/test-cache-recovery.py --limit 900
scripts/check.sh --quick
scripts/cap 180 sbcl --dynamic-space-size 4GB --control-stack-size 500MB --script tests/racket/cache-metadata.lisp
scripts/cap 430 ecl --norc --load tests/run-host-load-tests.lisp --eval '(ext:quit)'
```

The initial metadata reader accepted `(:split 2 -1)`, which could
reach allocation with a negative count. The follow-up checks the field
structures before populating the linklet. Independent adversarial
fixtures cover a negative split count, cyclic imports, and differing
export and internal-name counts. The focused metadata and load tests
passed, including overlapping publication and the error path before
publication.

The five SBCL quick suites passed at 17/17, 978/978, 189/189, 45/45
and 116/116. ECL 26.5.5 printed `HOST-RUNTIME: PASS`.

The CLI recovery runner exited successfully with the library, Racket
module and saved-image recovery tallies. A second run of a cached
module that raises a genuine evaluation error printed its side effect
once, reported the same exception, and left its compiled file intact.

## Checklist

- [x] Cache writers publish complete sibling files by rename.
- [x] Separate-process interruption and restart exercised for both modes.
- [x] Malformed entries and cached module evaluation checked.
- [x] No generated files or vendored sources changed.
- [x] No additional dependencies or public settings.

The saved-image check detects an incomplete footer or a rejected exec.
Internal damage retaining a valid footer can still surface as an SBCL
startup error.

## Roadmap amendments

None.
