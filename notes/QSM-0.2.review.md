# Review: QSM-0.2 — Relocatable install and stale-binary check

- **Verdict:** changes-requested
- **Reviewer:** Codex
- **Date:** 2026-12-01
- **Commit reviewed:** `6d81687`

## Verification

A fresh image built successfully. The independent SBCL suites and
optimizer passed, including R7RS 978 of 978 and R6RS 8902. ECL passed
the runtime smoke test and found the bundled SRFI source.

The fresh image reported the exact build commit. An empty
`QUASISCHEME_HOME` selected the moved image. The SRFI 1 import returned
`(0 1 2)` on an uncached optimizer-level-0 run in directories containing
spaces, Unicode, or a hash. The same import failed in a directory
containing literal square brackets. An invalid explicit home exited 64.

A simulated cached Racket re-exec used the original bare `argv[0]`.
With a non-executable file named `quasischeme` earlier on PATH, the image
reported that file's installation root as `install-dir`. The shell had
launched the executable from the later PATH entry.

## Checklist

- [ ] Installation discovery verified across the tested paths
- [x] Scope and interface changes match the ticket
- [x] Error path and adversarial cases checked
- [x] Generated files and existing SBCL guard boundaries checked

## Required changes

1. `contrib/cli/cli.lisp:714` The cached-image fallback trusts the first
   file with a matching name on PATH. Carry the original install root
   across the Racket re-exec or select the executable the original
   lookup could run. Add a regression with a non-executable shadow
   before the real executable.
2. `src/psyntax.lisp:1643` The default SRFI path converts a pathname to a
   Common Lisp namestring and later parses it as a native filesystem
   string. On SBCL this preserves the namestring escape as a literal
   backslash. Preserve pathnames through lookup or use a native
   namestring at the filesystem boundary. Add a moved-tree regression
   with literal square brackets in the directory name.
3. `contrib/cli/test.sh:194` The builder's end-to-end Racket check remains
   unverified. Record a passing capped Racket CLI probe and standalone
   executable test on the corrected build.

## Non-blocking suggestions

None.

## Answers to builder questions

None.

## Roadmap amendments

None.

## Round 2

- **Verdict:** approve
- **Date:** 2026-12-01

The bracketed installation path, explicit home override, bare-argv PATH
relaunch, and unique Guile module were exercised in a freshly built CLI
with optional Racket support absent. That run passed 60/60. ECL 26.5.5
passed the host and installation lookup smoke checks.

The next scratch build reproduced the missing Racket runtime primitive
on the command's standalone build path. Booting the strategy before
module preparation fixed it. After moving the source aside, the generated
executable printed `#("a" "b c" "--help")` and exited 7 with an empty
home. The saved Racket core was disabled during the CLI tests. A fresh
scratch integration with main passed all five SBCL quick suites.

The board was the sole merge conflict. The resolution retained the
existing QSM-0.1 and QSM-0.3 results and advanced QSM-0.2.

The full CLI suite passed all 61 cases with Racket enabled and the saved core disabled.
