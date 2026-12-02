# Review: QSM-0.1 — Fix CI: SBCL 2.6.10

- **Verdict:** approve
- **Reviewer:** Codex
- **Date:** 2026-12-01
- **Commit reviewed:** `6175d38`

## Verification

A fresh local clone passed the capped SBCL suites and optimizer runner.
The new guard test brought the arm64 SBCL tally to 3 of 3. R7RS passed
978 of 978, R6RS passed 8902, and the SRFI system suite passed 62 of 62
with local socket and process-priority permissions.

`boot/bootstrap.sh --all --no-install --check` agreed across all seven
installed Scheme hosts and matched all 24 self-translated files. The
x86-64 Linux archive SHA-256 matched the action pin. Its top-level
directory and install script matched the action's extraction commands.

Independent error cases removed the function definition and removed
the symbol entirely. Both reported the SBCL 2.6.10 requirement through
ASDF. ECL accepted the guarded system definition. The handoff gives the
exact GitHub Actions lookup for the pushed commit.

## Checklist

- [x] Acceptance criteria independently verified
- [x] Scope, dependencies, and interfaces checked
- [x] Error paths and three adversarial inputs checked
- [x] Generated files and portability invariants checked

## Required changes

None.

## Non-blocking suggestions

None.

## Answers to builder questions

None.

## Roadmap amendments

The host integration section now gives the SBCL 2.6.10 CI pin. GitHub
Actions status for the merged commit awaits the human push.

## Round 2

- **Verdict:** approve the fix for the reproduced Linux setup failure
- **Commit reviewed:** `d0f1da6`

Both jobs in [GitHub run 46749204238](https://github.com/echawk/quasischeme/actions/runs/46749204238)
installed SBCL 2.6.10 and then failed in the ASDF guard. The exact
pinned x86-64 archive reproduced the failure in Ubuntu 24.04. It lacked
the function-cell export despite having the same release number as
the arm64 macOS build.

QuasiScheme now selects its function-cell operations at macro expansion.
A host with all the fdefn operations keeps the fast path. Other hosts
use Common Lisp function-cell operations. The unexpected missing
export no longer blocks ASDF from loading.

The pinned Linux archive loaded the corrected ASDF definition, exercised
the fallback through procedure replacement, clearing, and rebinding,
and passed 3 of 3 SBCL tests. The native arm64 runner passed 4 of 4,
including an explicit fallback test with the export temporarily hidden.
Native syntax-case 17 of 17, R7RS 978 of 978, and the ECL runtime smoke
also passed. The cold emulated full Quicklisp API load reached its
300-second cap. The hosted rerun remains the end-to-end CI check.

## Round 3

- **Verdict:** approve the closure GC repair
- **Date:** 2026-12-02

[GitHub run 46827122882](https://github.com/echawk/quasischeme/actions/runs/46827122882)
passed setup and bootstrap. The final `make test` runner crashed while
walking sibling closures after GC. The same runner crashed with the
pinned Linux x86-64 SBCL 2.6.10 archive in Ubuntu 24.04.

The x86-64 CLOSURE-INIT generator now marks the GC card for heap closure
stores from descriptor registers. A collection can promote a closure
before an allocation creates a sibling, so the delayed store may give
the older closure a younger reference. The fix uses SBCL's card barrier.

On the pinned Linux binary, the stock closure group emitted zero
byte card stores. The patched group emitted 40. The complete SBCL
runner, including the new disassembly check and the 400,000-group GC
stress test, passed 4/4 three times. On macOS arm64 the SBCL runner
passed 4/4. The five quick suites passed using a direct R7RS retry
after the initial R7RS runner exited without a tally. The rebuilt
native CLI passed all seven Racket linklet fixtures.
