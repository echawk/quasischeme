# QSM-0.2 — Relocatable install and stale-binary check

- **Status:** review
- **Branch:** `ticket/QSM-0.2-relocatable-install`
- **Builder:** Codex
- **Date:** 2026-12-01

## What changed

- The CLI resolves its source root from `QUASISCHEME_HOME`, from the executable, or from the build tree. Bundled library, expander, and mode-specific file lookups use that root, including the bundled entry in Guile's saved `%load-path`.
- `-V` reports the resolved `install-dir` and the build's `git-commit`.
- The existing capped CLI driver warns when the executable's modification time predates the checkout's HEAD commit time.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | Resolve shipped sources from override, executable, then build root | CLI suite cases for the copied install, the override, the invalid override, and an isolated executable. |
| 2 | Report the source root and build revision | CLI suite checks `-V` from the copy. The [focused checks](QSM-0.2/relocation.txt) also verify the exact Git revision, relative override, and original executable path on re-exec. |
| 3 | Import SRFI 1 after moving the install | The CLI suite copies the executable and shipped sources into a tree with a space in its name. It imports SRFI 1 alongside a probe library that exists only in the copy and checks the relocated Guile module path. |
| 4 | Warn when the executable predates HEAD | The [driver check](QSM-0.2/stale-runner.txt) warned on a backdated executable fixture and ran it. After refreshing the executable timestamp, the same command ran silently. |
| 5 | Document the override | `docs/configuration.md` and `docs/executables.md`. |

## How I tested

Run from the repository root with the environment in AGENTS.md §7, using `S="$PWD/build/check/qsm-0.2"`. The commands ran with time limits.

```sh
make -C contrib/cli test
QUASISCHEME_RACKET_CORE=0 sh contrib/cli/test.sh "$PWD/bin/quasischeme"
sed 's@/tmp/quasischeme-test-@$(TMPDIR)/quasischeme-test-@g' Makefile > "$S/Makefile"
make -f "$S/Makefile" test
LIMIT=150 sh .claude/skills/run-quasischeme/driver.sh suite optimizer
ecl --norc --load tests/run-host-load-tests.lisp \
  --eval '(assert (probe-file (qs::installed-file "src/srfi/1.sld")))' \
  --eval '(format t "INSTALL-LOOKUP: PASS~%")' --eval '(ext:quit)'
```

The [SBCL suites](QSM-0.2/core-tallies.txt) and [ECL smoke](QSM-0.2/ecl.txt) passed. A scratch copy of the CLI script bypassed only the timed-out optional Racket probe. Its standalone Racket case was consequently skipped. The separate linklet check used `--linklets` and compared each output against its checked-in expectation.

```text
58 of 58 CLI tests passed
7 of 7 Racket linklet tests passed
HOST-RUNTIME: PASS
INSTALL-LOOKUP: PASS
```

## Environment notes

SBCL 2.6.10 and ECL 26.5.5 on arm64 macOS. ASDF, library, Guile, and Racket caches and CLI test fixtures were redirected to scratch. The SRFI system runner was run with local socket and process-priority permissions.

## Deviations from the roadmap

The CLI copy test includes the executable and shipped source directories. A nonempty invalid `QUASISCHEME_HOME` exits with a diagnostic. The core test target uses a scratch copy of the Makefile with redirected log paths. The stale check lives in the driver because `scripts/check.sh` is tracked in QSM-0.3.

## North-star hooks

Bundled runtime source lookup resolves the installed location at startup. The existing saved build signature identifies the compiled image across moves.

## Known gaps / follow-ups

- The default `make -C contrib/cli test` hit the 1,200-second cap during Racket's optional saved-image preload, after the CLI image built. The freshly built CLI also hit the 420-second cap on a cold retry with `QUASISCHEME_RACKET_CORE=0`. A 90-second standalone probe with a warmed copy of the Racket cache also hit its cap. Each capped run exited 124.
- The ticket can enter review once the full CLI script completes the Racket `-e` probe and standalone executable case. The focused relocation check confirms that Racket selects the moved source directory.
- Full ECL conformance is tracked in QSM-0.7 and Milestone 3.
- QSM-0.1 and QSM-0.2 each touch their own adjacent board row. A dry-run Git merge reports a conflict on those lines, where review should keep both status changes.

## Questions for the reviewer

None.

## Round 2 — 2026-12-01

The executable search now skips non-executable files before selecting a
PATH entry. Installation-root and source lookups preserve native
directory names, including literal brackets. The copied fixture verifies
a unique SRFI, the explicit home override, a relaunch with bare
`argv[0]`, and a Guile module that exists only in the new tree.

On SBCL 2.6.10, a fresh CLI build passed all 60 checks with optional
Racket support unavailable. All five quick suites passed. The ECL
26.5.5 smoke printed `HOST-RUNTIME: PASS` and `INSTALL-LOOKUP: PASS`.

```sh
QUASISCHEME_RACKET_SOURCE="$S/no-optional-racket-source" QUASISCHEME_RACKET_CORE=0 \
  scripts/cap 150 sh contrib/cli/test.sh "$PWD/bin/quasischeme"
scripts/check.sh --quick
```

With the Racket sources available and the saved Racket core disabled, the stock CLI test ran against a fresh cache and reached its 360-second cap (exit 124). The standalone Racket case remains unverified.

## Round 3 — 2026-12-01

With a warmed cache, the standalone Racket build failed because the module
preparer ran before the Racket strategy installed its primitives. The CLI
now boots the selected strategy before preparing the module. The optional
Racket test probes the expander without loading `racket/init`. The
standalone case still compiles and runs a `#lang racket/base` module.

The rebuilt standalone executable printed `#("a" "b c" "--help")`
and exited with status 7 after its source was moved aside and it was run
from an empty home. The integrated scratch checkout passed all five SBCL
quick suites. The previous ECL install lookup and the earlier relocation
fixtures remain part of the evidence.

The full CLI suite passed all 61 cases with Racket enabled and the saved core disabled.
