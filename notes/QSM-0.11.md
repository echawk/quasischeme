# QSM-0.11 — Ratchet counters: warnings, lint, coverage

- **Status:** review
- **Branch:** ticket/QSM-0.11-ratchet-counters
- **Builder:** Claude (Opus 5.6)
- **Date:** 2026-12-22

## What changed
- `scripts/warnings.lisp`: recompiles the project's own systems and lists
  each warning with its file, line and definition, then totals.
- `scripts/check.py`: runs it before the suites, prints a `RATCHET` line,
  and fails if either total is above the recorded one.
- `scripts/coverage.lisp`: runs one test runner on instrumented code and
  writes an `sb-cover` report.
- `docs/harness/baseline.md`: the counts for x86-64 Linux, and both
  commands.
- `tests/test-check.py`: five new cases.

## Acceptance criteria
| # | Criterion (from roadmap) | Met? | Evidence |
|---|---|---|---|
| 1 | `check.sh` records the number of compiler warnings and style-warnings in a full load and fails when it rises | yes on x86-64 Linux; arm64 macOS has no entry yet | `RATCHET` line below; `test_warning_count_rise_fails_ratchet` |
| 2 | sblint and/or Mallet tried, and their counts recorded or the tool rejected | **no, open** | Neither is installed, and installing one was not approved for this session |
| 3 | A documented `sb-cover` command produces a coverage report for one runner | yes | `baseline.md`, "Coverage" |

## How the count works
- **What is compiled:** all 187 source files of `bin/quasischeme`'s
  systems (Guile, libguile, Racket, REPL and command included),
  `quasischeme/asdf` and `quasischeme/bootstrap`, each once. They are
  forced, so a warm cache gives the same count. Libraries are loaded
  first and not counted.
- **What counts:** each warning SBCL would report while compiling or
  loading, except those the sources muffle themselves. Every use of an
  undefined name counts, where SBCL by default stops at three.
- **The key** is the SBCL release, processor and system, such as
  `sbcl-2.6.10-x86-64-linux`. A build's suffix is dropped. A platform with
  no entry reports `unrecorded` and passes.
- **By file:** the entry holds `[warnings, style-warnings]` for each file,
  and the limit is their sum. On a rise `check.sh` names the files that
  rose and lists their warnings. Moving code between files does not fail.
- **`cli.lisp` is compiled but not loaded.** Loading it boots Guile where
  Guile is installed, which would make the run slow and dependent on the
  machine.

**Counts on x86-64 Linux, SBCL 2.6.10 built from the release tag:** 65
WARNINGs and 355 STYLE-WARNINGs. A cold and a warm build gave identical
lists. With nothing muffled, SBCL's own summary agreed: 63 and 323 while
compiling, plus 2 and 32 while loading.

**Cost to `--quick`:** 59 s in all, against about 45 s before (the
earlier figure is from the ticket's brief, not measured here). The count
takes 42 s, but it fills the cache the suites use, so the first suite
fell to 4 s. The cap is 480 s. ECL and CCL skip the count.

## How I tested
```sh
export S=<scratch>; . <hermetic environment of AGENTS.md section 7>
scripts/cap 120 python3 -B tests/test-check.py
QUASISCHEME_LIBRARY_CACHE=0 scripts/cap 580 sbcl --dynamic-space-size 4GB \
  --control-stack-size 500MB --script scripts/warnings.lisp   # cold, then warm
QUASISCHEME_LIBRARY_CACHE=0 scripts/cap 600 sbcl --dynamic-space-size 4GB \
  --control-stack-size 500MB --script scripts/coverage.lisp \
  tests/run-continuation-tests.lisp "$S/coverage"
scripts/cap 900 scripts/check.sh --quick
```

```text
Ran 21 tests in 6.563s
OK
RATCHET {"host": "sbcl", "limit": [65, 355], "platform": "sbcl-2.6.10-x86-64-linux", "ratchet": "compiler-warnings", "status": "pass", "style-warnings": 355, "warnings": 65}
TALLY {"host": "sbcl", "passed": 17, "status": "pass", "suite": "syntax-case", "total": 17}
TALLY {"host": "sbcl", "passed": 978, "status": "pass", "suite": "r7rs", "total": 978}
TALLY {"host": "sbcl", "passed": 189, "status": "pass", "suite": "r5rs", "total": 189}
TALLY {"host": "sbcl", "passed": 45, "status": "pass", "suite": "continuation", "total": 45}
TALLY {"host": "sbcl", "passed": 116, "status": "pass", "suite": "interop", "total": 116}
```

A function with one unused variable and one type error, added to
`src/repl/terminal.lisp` and then removed, raised the script's count by
one of each and was listed with its line.

**Coverage.** The table's totals match the HTML index's. Loading alone
covers 7.7% of branches, the continuation runner 34.4% and the R7RS
runner 39.5%. The differences fall where expected: `src/cp0.lisp` goes
from 0 to 381 and 408 of 536 branches, `src/r7rs/rts.lisp` from 7 to 54 of
156 between the two runners, and `src/chez/host.lisp` stays under 1%.
From an empty directory it takes 30 s, then about 6 s.

## Warnings that look like bugs
All 65 WARNINGs are in [`QSM-0.11/warnings.txt`](QSM-0.11/warnings.txt).
None of these was fixed.

**Full WARNINGs**
- `src/guile/primitives.lisp:2446` (`setsid`): a type conflict. Known, and
  handled in another branch.
- `src/repl/repl.lisp:395`: `(defun command-p ...)` replaces the predicate
  of `(defstruct command ...)` at line 348. It works today, since nothing
  asks whether an object is a `command`, but the name should change. It
  accounts for 4 of the 65.
- `src/pack.lisp:16`: `INTERN` is exported from `QS` at line 406, outside
  the `defpackage`. Harmless.
- The other 59 are undefined variables. All but three names have a
  `defvar`, `defparameter` or `defconstant` later in the build, so they
  are read as specials and work. `pending-sets` (`src/cp0.lisp:184`),
  `known-lambdas` (`src/cptypes.lisp:677`) and `cl-readtable`
  (`src/p-utils.qso:37`) are declared special only locally, and also work.

**STYLE-WARNINGs, more serious than most of the above**
- `src/chez/host.lisp:1766` (`run-engine`): `*fstack*` and `*winders*` are
  bound before `src/continuations.lisp` declares them special, so the
  `let` binds unused lexical variables. A Chez engine's thread runs
  without its own bindings of either. The effect on programs was not
  tested.
- `src/sbcl-compiler.lisp:169` and `:176`: calls
  `sb-c::tagged-template-arg-p` with two arguments where 2.6.10 wants
  three. It never runs, because 2.6.10 also changed `map-all-dests`'s
  lambda list and the file's guard then skips its replacements. So the fix
  for slow compiles of very large functions is off on 2.6.10. I confirmed
  that `select-tagging` is still SBCL's own after loading.
- `src/classify.scm:90`: calls `warn`, which becomes
  `scheme-translator::.warn`. No such function exists after loading, so
  `(define-syntax foo <not a procedure>)` there would signal an undefined
  function instead of warning. `src/reify.qso:112` has the same call.
- `src/rts.lisp:298` and `:311`: `(error "invalid scheme report" n)` has no
  directive for `n`, so the message omits it.
- `src/racket/native/data.lisp:22` and `:37` redefine `contract-error` and
  `check-range` from `port-ops.lisp`, `src/racket/native/foreign.lisp:59`
  redefines `unsupported` from `more.lisp`, and
  `src/guile/primitives.lisp:1175` redefines `proper-list-p` from
  `boot.lisp`. The later definition serves the earlier file's callers too.
  The two `check-range`s differ in what they return, and the two
  `proper-list-p`s in whether Emacs Lisp's nil ends a list.

## Environment notes
- `sbcl --script` hides STYLE-WARNINGs, so SBCL's own summary shows them
  only with `--load`. The script's count is unaffected.
- `:force` on the system `quasischeme`, which has no files, makes ASDF
  reload `quasischeme.asd` and compile the core twice. The script leaves
  that system out.

## Deviations from the roadmap
- "Fails when it rises" applies to the totals, not to each file.
- CI does not run `check.sh`, so the ratchet does not run there.

## North-star hooks
None affected.

## Known gaps / follow-ups
- **sblint and Mallet.** Needed: approval to add each one and its
  dependencies (AGENTS.md rule 8), then a run over `src/`.
- **An arm64 macOS entry.** Run `scripts/check.sh --quick` there and paste
  the `compiler-warnings.json` it names.
- Tickets for the engine bindings and the inactive compiler patch above.

## Questions for the reviewer
- Should CI run the warning count?
