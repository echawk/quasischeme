# QSM-0.1 — Fix CI: SBCL 2.6.10

- **Status:** review
- **Branch:** `ticket/QSM-0.1-fix-ci-sbcl`
- **Builder:** Codex
- **Date:** 2026-12-01

## What changed

- The shared GitHub Actions setup pins the x86-64 Linux SBCL 2.6.10 release, checks its SHA-256 before extraction, and uses a version-specific cache key.
- The ASDF definition checks that `SB-KERNEL:FDEFN-MAKUNBOUND` is exported and fbound before ASDF reads the runtime. The SBCL runner checks the diagnostic with the symbol temporarily unexported, restores the export, and loads the runtime normally.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | Verified 2.6.10 Linux pin | The [SBCL download table](https://www.sbcl.org/platform-table.html) points to the [upstream release archive](https://sourceforge.net/projects/sbcl/files/sbcl/2.6.10/). The downloaded archive hashes to `96e26b0be3aa6ca2a3f03dfd5fc117647fffb96790a9c235e8dcf27df2eba726`. |
| 2 | Clear error at ASDF load | `tests/run-sbcl-tests.lisp` exercises the missing-export path. |
| 3 | Local suites and bootstrap | [Suite tallies](QSM-0.1/tallies.txt) and [bootstrap output](QSM-0.1/bootstrap.txt). |
| 4 | Post-push CI lookup | Run the command below for the commit pushed to `main`. |

## How I tested

Run from the repository root with the cache and temporary-file environment in AGENTS.md §7, using `S="$PWD/build/check/qsm-0.1"`. Each command ran with a time limit.

```sh
shasum -a 256 build/sbcl-2.6.10-x86-64-linux-binary.tar.bz2
sed 's@/tmp/quasischeme-test-@$(TMPDIR)/quasischeme-test-@g' Makefile > "$S/Makefile"
make -f "$S/Makefile" test
boot/bootstrap.sh --all --no-install --check
LIMIT=120 sh .claude/skills/run-quasischeme/driver.sh suite optimizer
```

```text
SRFI 18, 106, 170, 229: 62 of 62 tests passed.
R6RS: 8902 tests passed, 0 failed
SBCL: 3 of 3 tests passed.
Optimizer: 11 of 11 tests passed.
  all 24 files match
```

After pushing `main` to `echawk/quasischeme`:

```sh
gh run list --repo echawk/quasischeme --workflow ci.yml --branch main \
  --commit "$(git rev-parse main)" --limit 5
```

## Environment notes

Local verification used SBCL 2.6.10 on arm64 macOS. The local socket and process-priority cases in the SRFI system runner needed an unrestricted run. The CI binary targets x86-64 Linux.

## Deviations from the roadmap

The ASDF guard tests the capability required by the source. Release-string comparison rejected working development builds with a suffix. The local `make test` invocation uses the same recipe with log destinations redirected to scratch. Bootstrap uses `--no-install` to leave the tracked generated files alone.

## North-star hooks

The guard is specific to SBCL and leaves the portable host paths available.

## Known gaps / follow-ups

GitHub Actions status depends on a human push of the reviewed branch's merge into `main`. The broader host checks are tracked in QSM-0.7 and Milestone 3.

## Questions for the reviewer

None.
