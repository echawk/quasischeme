# QuasiScheme: every Scheme, compiled to Common Lisp

Ticket prefix `QSM`. Repository: this one
(pushes go to `git@github.com:echawk/quasischeme.git`, remote `echawk`).

This file is the plan of record for agent work. Status lives in
[`TICKETS.md`](TICKETS.md); the ticket lifecycle is in
[`agent-protocol.md`](agent-protocol.md); the rules are in
[`../../AGENTS.md`](../../AGENTS.md). Design detail lives in the mode
documents under `docs/`, which this roadmap links to rather than restates.

## 1. One-paragraph summary

QuasiScheme grew from Jonathan Rees' Pseudoscheme (1991–1994) into a
system that runs every Revised Report from R1RS to R7RS, all final SRFIs
through 279 except 272, and three other Schemes' own code: Chez Scheme
(`--chez`), GNU Guile with its own boot-9, a bytecode VM and a
C-ABI-compatible `libguile` (`--guile`), and Racket through Racket's own
expander (`--racket`). Every front end lowers its source to one small
core language, essentially R4RS plus a few additions, and a shared back
end optimizes it, makes continuations capturable, translates it to Common
Lisp and lets the host Lisp (SBCL today) compile it. Scheme procedures
are Lisp functions, so Scheme and Lisp call each other freely. The work
ahead is portability to other Common Lisps, faster continuations,
smaller and faster-starting executables, and closing the remaining gaps
in each of the four subprojects. **The governing design principle:
Scheme code compiles to ordinary direct-style Lisp. Nothing is CPS
converted, because that would break calling between Scheme and Lisp.**

## 2. Decisions already made

| Topic | Decision |
|---|---|
| Duration | Open-ended. Milestones are ordered by the tracks below, not by dates. |
| Language / stack | Common Lisp (ASDF) for the runtime, the optimizer and the mode layers; Scheme for the self-hosted translator (`src/*.scm`, pre-translated to `.qso`) and the libraries; C for `src/libguile/`. Python 3 and POSIX sh for tooling. |
| Development host | SBCL 2.6.10 on arm64 macOS. CI runs on x86-64 Ubuntu 24.04. |
| North stars | All three: (1) all four ecosystems run real programs unmodified, diffed against upstream; (2) portable QuasiScheme (the same suites on SBCL, CCL, ECL and Clasp); (3) small, fast deliverables (executables within 2× of `raco exe`, continuations at Chez speed). The Scheme-to-C backend is not a north star; it is a spike in Milestone 8. (Human decision, 2026-11-12.) |
| First wave after Milestone 0 | Three parallel tracks, one builder each: size and start-up (Milestone 1), continuation speed (Milestone 2), CL portability (Milestone 3). (Human decision, 2026-11-12.) |
| Later tracks | Guile and libguile (Milestone 4), the Racket ecosystem (Milestone 5), RnRS/SRFI/R7RS-Large (Milestone 6), Chez (Milestone 7), cross-cutting work and spikes (Milestone 8). (Human decision, 2026-11-12.) |
| Chez | A spike report only (go/no-go on representing Chez's internals; no code), plus ordinary bug fixes such as the possible `hash` mats regression. (Human decision, 2026-11-12.) |
| Common Lisp hosts | SBCL on every ticket. SBCL, ECL and CCL at every gate, locally and in a CI matrix. ABCL and Clasp get spikes only. (Human decision, 2026-11-12.) Until GATE-3, "ECL and CCL at a gate" means: their per-host baseline in `docs/harness/baseline.md` does not regress. From GATE-3 on, the full standard suites must pass on them. (Agent interpretation, 2026-11-12; confirm in §10, item 5.) |
| Continuations | Keep the current design: generalized stack inspection (portable frames on `*fstack*`) plus SBCL-internal stack work where it exists (the arm64 stack sites in `src/sbcl-vops.lisp`). Work through `docs/continuations.md` "Further work" and spike deeper SBCL stack work. **No CPS of general code; it preserves CL interop.** Every SBCL-internal mechanism needs a portable fallback for the other hosts. (Human decision, 2026-11-12: "we do no CPS to any code presently, since it would greatly inhibit normal interop with common lisp.") |
| Executable size | zstd core compression as an option; a base core plus per-mode layers loaded on demand; tree-shaking and dropping debug information only when explicitly requested, under a flag, using the user's `tree-shaker` library. (Human decision, 2026-11-12.) |
| Gate evidence | Per-mode suite tallies against the recorded baseline, plus green CI on the host matrix; benchmark tables (r7rs-benchmarks including `ctak` and `fibc`, start-up time, executable size per mode). Real-program transcripts and fuzz reports are ticket evidence, not gate evidence. (Human decision, 2026-11-12.) |
| Correctness level | Two tiers now: cheap ratchets (compiler-warning counts, SBCL-specific-code counts, lint counts, coverage reports) and differential and generative testing (oracles, optimizer-level agreement, random programs). libguile ABI checks and formal methods are future rungs. Each gate considers whether a module should move up a rung. (Human decision, 2026-11-12.) |
| Docs location | `docs/harness/` (`roadmap.md`, `TICKETS.md`, `agent-protocol.md`) is the plan of record. Superseded `ROADMAP.md` sections get dated markers with their text kept. The mode documents stay as linked design references. (Human decision, 2026-11-12.) |
| Untracked notes | Left untracked and in place, read-only history. Every open item became a ticket that cites the note's path and quotes the item (§3.9). (Human decision, 2026-11-12.) |
| Git and merges | The setup was committed on `harness/setup` from `main`; the human merges it. Afterwards the reviewer merges approved tickets into `main` locally and automatically, with `--no-ff`. Agents never push. The human pushes `main`, and its CI result is gate evidence. (Human decision, 2026-11-12.) |
| Commit style | The repository's own: `Area: what changed`, sentence case, with the ticket ID in parentheses at the end of the subject, a prose body, and a `Co-Authored-By:` trailer for agent commits. Not Conventional Commits. |
| Agent workflow | Ticketed milestones with reviewer gates (see `agent-protocol.md` and `AGENTS.md`). |

**Execution order:** 0 → {1, 2, 3 in parallel} → {4, 5, 6, 7 in parallel}
→ 8. The first tickets of Milestones 4–7 depend on GATE-1, GATE-2 and
GATE-3; Milestone 8 depends on GATE-4 to GATE-7. To start a later track
early, the human records a decision in §2 and a reviewer changes those
dependencies on the board.

**The human's order, 2026-12-23**, for the work between tracks:

1. Close Racket mode's largest gaps to Racket CS (QSM-0.23).
2. Compare with Chez on r7rs-benchmarks, and on the other Scheme
   benchmark suites there are.
3. Memory: "it is a tad strange that quasischeme needs as big of a heap as
   it does". Measure what each job needs, fix what holds memory, and lower
   the heap and stack that the build, the tests and executables ask for.
4. "Continuations, cross library inlining, and number types", in the order
   the comparison gives: "staying in common lisp and doing the traditional
   optimization passes". Deep recursion waits; it needs more design first.
5. Portability (Milestone 3): ECL and CCL first, then Clasp and ABCL.
   Miricl, Evergreen, Miser and emacs-cl only get a try at loading.
6. Specialization on procedure arguments (QSM-0.32): "Yes, specialization
   next" (2026-12-24).
7. Speed (2026-12-24): "implement all of the optimizations that we can, for
   quasischeme; my hope is that we can have an extremely performant scheme
   impl that beats chez. the next scheme to look at beating is
   https://github.com/djwatson/hawk". So all of the table below, in the
   order timings give, with what Hawk shows is worth having. One that
   doesn't pay is off by default or left out, and its note says so.
   "By focusing on core language optimizations, our racket & guile code
   will also get significantly faster": so each goes in the core passes
   (src/cp0.lisp and after), which every mode's code goes through, where
   there's a choice, and is timed in those modes too. Deep recursion is
   back: "Yes, bring it back". Then strings: "strings are kindof bad in a
   lot of iur different benchmark areas (guile for example)". Then floats:
   "wrt to fft, can we get closer?" The way there is static analysis, not a
   tracing JIT, which "is missing the mark in some sense"; the aim is "to
   sit at least closer to hawk than we do chez". Our own working target for
   that, a proposal, is 0.75 times Chez's time on r7rs-benchmarks, about
   halfway. Tail calls on ECL and ABCL (QSM-3.2) come after this.

**What's left to improve** ("ensure all of these are on the roadmap",
2026-12-24). The ratios are times Chez's time on x86-64, December 2026;
what each would help is a guess from profiles until it's measured. On the
same machine Hawk, a tracing JIT, takes 0.57 times Chez's time on
r7rs-benchmarks and quasischeme took 0.90 when this was written, 0.67 since
the tickets marked done here (2026-12-26; bench/RESULTS.md, "Against Hawk").

| Work | Ticket | Expected to help |
|---|---|---|
| Specialize a procedure on the procedures passed to it | QSM-0.32, done | Chicken's `integ` takes a twentieth of its time, Bigloo's `sieve` 20% less, `matrix` 17%, `dfa` and Chicken's `graphs` 8 to 10%. `cpstak` makes a new procedure for each call, so nothing is known there, and `queens` spends its time in a loop that calls none |
| Deep recursion | QSM-0.33 (docs/deep-recursion.md), done | `ack` is at 1.5, from 3.1, and `divrec` at 1.0, from 1.8. SBCL's frames are large, and a component's procedures share one size |
| Allocation: pairs, vectors and records on the stack when they don't outlive a call | QSM-0.34 | short-lived data in any program; cpdx has closures and rest lists only |
| Allocation: the cost of making and collecting what must be on the heap | QSM-0.35 | `deriv` (2.2), `dderiv` (2.3), `binarytrees` (2.0), `browse` (1.8). Mostly SBCL's own cost |
| Inline by the size a call has after it's optimized, as Chez's cp0 does | QSM-0.36 | tried and left out: nothing gained for sure (notes/QSM-0.36.md) |
| Unboxed complex numbers in loops | QSM-0.37, done | `mbrotZ` takes a third of its time |
| Read numbers from ports faster | QSM-0.38, done | `sum1` takes 40% less time, and in Racket mode an eighth of it; `read1` hasn't changed (2.0) |
| Common subexpressions | QSM-0.39, left out | tried by hand and left out: nothing on `fft`, 1 to 2% on `simplex` (notes/QSM-0.47.md) |
| Loop-invariant motion | QSM-0.40, left out | tried by hand and left out, as the line above |
| Copies of a procedure for flonum arguments, results included | QSM-0.42, done | `ray` takes 1.8 times Hawk's time, from 4.1, `nucleic` 1.2, from 2.4, and `fibfp` 0.55, from 2.2 |
| Vectors of flonums, unboxed while a nest of loops runs | QSM-0.43 (docs/flonum-vectors.md), done | `fft` takes 1.8 times Hawk's time, from 4.9 |
| What range an integer is in; vectors of numbers open-coded | QSM-0.47, done | `fft` written with an f64vector: 0.21 s from 0.76. Nothing on ordinary vectors |
| Strings: copying, appending, comparing | QSM-0.44, done | `bv2string` takes half its time; `string` doesn't change (9 times Hawk's time): a character is four bytes, one since QSM-0.53 |
| Ports: characters and lines | QSM-0.45, done | `cat` takes 2.7 times Hawk's time, from 3.1, `sum1` 1.9, from 3.6 |
| Slow calls and repeated checks, found by profiling all 57 programs | QSM-0.49, done | 5% on average: `puzzle` 38%, `parsing` 32%, `maze` 28%, `simplex` 24%; Chez mode's `ctak` 30% |
| Memory that SBCL gave back to the system and faulted in again | QSM-0.52, done | Racket mode: `gcbench` 33%, `deriv` and `cps-fib` 25%; about 1% on programs that hardly allocate |
| Strings of one byte a character | QSM-0.53, done | `string` 77% in R7RS and Guile mode, Racket's `string-grow` 68%, `bv2string` 14 to 24%; other programs as they were |
| Tail calls that take no stack on ECL and ABCL | QSM-3.2, done | loops through unknown procedures, and recursion through them, of any length; no program got slower |
| The `quasischeme` command on ECL and CCL | QSM-3.5 | today it's a saved SBCL image |
| Guile and Racket modes on ECL and CCL | QSM-3.6 | today they need SBCL |
| ECL and CCL in CI | QSM-3.7 | what passes there now stays passing |

**Portable first.** "As a general rule for my lisp projects, we should aim
to support portable common lisp (with fast paths for specific
implementations)" (2026-12-23). A fast path that needs one
implementation's internals keeps a portable fallback, and tests run both.

## North-star goal (not in current scope)

**Dream: one portable Common Lisp image that runs real programs from all
four Scheme ecosystems unmodified, ships them as small, fast-starting
executables, and checks itself against each ecosystem's own
implementation.**

1. **Real programs, diffed against upstream.** A Racket package
   (brag, scribble, slideshow, rhombus), a Guix build of `hello`, Idris 2,
   and LilyPond all run unmodified, and their output matches the upstream
   implementation's.
2. **Portable.** The same suites pass on SBCL, CCL, ECL and Clasp.
3. **Small and fast.** Executables are within 2× of `raco exe`'s size,
   and continuations run at Chez's speed.

4. **An ultra-optimizing mode, "*much much* later"** (2026-12-23): a
   whole-program compiler in the manner of Stalin, behind a flag, which
   could emit assembly, C or Swift. QSM-8.3 is the nearest ticket.

No ticket implements this. **Do not build it now.** Do make the design
choices below so it stays feasible. Reviewers reject changes that close
these doors.

| Design hook | Applies to | Why it matters for the dream |
|---|---|---|
| Every SBCL-only mechanism sits behind `#+sbcl` (or a host feature) with a working portable fallback, and the count of unguarded `sb-` references only goes down | every ticket; enforced from QSM-0.7 | Portability to CCL, ECL and Clasp |
| No CPS of general code; Scheme procedures stay ordinary Lisp functions with ordinary returns | Milestone 2, Milestone 8 | Interop with Lisp, and the C backend spike's C API |
| A mode's runtime is a separately loadable layer; nothing in the base core refers to a mode's internals by name | QSM-1.3, QSM-1.4, Milestones 4–5 | Small executables per mode |
| Every runner prints a machine-readable tally line, and every result can be compared with an upstream implementation's | QSM-0.3, QSM-0.4, QSM-0.12, QSM-6.4 | "Diffed against upstream" for real programs |
| Caches (library, Guile module, Racket module, saved Racket core) are written atomically and keyed by content, never by absolute install path | QSM-0.2, QSM-0.5 | Relocatable, shippable executables |
| Benchmarks are measured by instructions retired as well as time, against Chez, Guile and Racket on the same machine | QSM-1.1, QSM-2.1 | "Chez speed" and "2× of `raco exe`" are checkable claims |
| The core language has a written specification and a validator | QSM-0.10 | A second back end (C) and other hosts can target the same core |

## 3. Current state: facts the agents must know

### 3.1 Pipeline and entry points

The [compiler pipeline](../pipeline.md) documents the front ends, their
intermediate representations and the shared back end.

- **Shared back end.**
  1. Core Scheme (s-expressions) enters `qsx:host-eval` (`src/psyntax.lisp:875`).
  2. `open-top-level` runs `open-primitives` and `definitions-as-letrec`.
  3. `optimize-core` (`src/cp0.lisp:782`) runs cpletrec, cp0, dead-binding removal, cptypes, cpcommonize and cpdx.
  4. `cc-transform` (`src/continuations.lisp:3008`) runs when continuations are full, the default. It is a source-to-source pass that adds the `%machine` and `%site` macros.
  5. The Pseudoscheme translator runs `alpha-top`, producing a node tree (`src/node.scm`), then `generate-top`, producing CL.
  6. CL post-passes (`src/psyntax.lisp:1080-1086`).
  7. SBCL `compile` or `compile-file`.
- **Front ends.**
  - R1RS–R7RS and Chez: psyntax (`vendor/psyntax/psyntax-quasischeme.pp`) produces core Scheme.
  - Guile: Guile's psyntax produces Tree-IL; `src/guile/compile.lisp:427` turns it into core Scheme. A separate VM path (`src/guile/vm*.lisp`) runs `.go` bytecode and never reaches the back end.
  - Racket: Racket's extracted expander produces linklets; `src/racket/linklet/compiler.lisp:1206` turns them into a core lambda.
- **Entry points.**
  - `bin/quasischeme`, built by `make -C contrib/cli` from `contrib/cli/`.
  - The Lisp packages `R5RS`, `R6RS` and `R7RS` (`src/api.lisp`).
  - The test runners `tests/run-*-tests.lisp`.

### 3.2 Baseline verified on 2026-11-12

SBCL 2.6.10 on arm64 macOS (Darwin 27), on a `git archive HEAD` snapshot
of `159409b` with caches redirected to a scratch directory. Wall times
are from 6 to 10 jobs running at once on 10 cores.

| Runner | Result | Wall |
|---|---|---|
| `tests/run-syntax-case-tests.lisp` (includes the cold ASDF compile) | 17 of 17 | 11.9 s |
| `tests/run-r7rs-tests.lisp` | 978 of 978 | 10.6 s |
| `tests/run-r5rs-tests.lisp` | 189 of 189 | 13.7 s |
| `tests/run-r6rs-tests.lisp` | 8902 passed, 0 failed | 30.5 s |
| `tests/run-reports-tests.lisp` | 993 of 993 | 13.4 s |
| `tests/run-continuation-tests.lisp` | 45 of 45 | 10.9 s |
| `tests/run-interop-tests.lisp` | 116 of 116 | 18.0 s |
| `tests/run-library-tests.lisp` | 73 of 73 | 21.9 s |
| `tests/run-srfi-system-tests.lisp` | 62 of 62 | 20.0 s |
| `tests/run-sbcl-tests.lisp` | 2 of 2 | 17.2 s |
| `tests/run-optimizer-tests.lisp` | 11 of 11 | 9.4 s |
| `make -C contrib/cli` (build) | 160,063,264-byte binary | 151 s |
| `contrib/cli/test.sh` | 51 of 51 | 285 s |
| `tests/run-srfi-tests.sh BIN 166 226` | both pass (SRFI 166: 352 passed, 0 failed) | — |
| `tests/fuzz/difftest.py --count 8 --seed 42` | 0 of 8 programs differ (6 configurations) | 115 s |
| `tests/run-chez-mats.sh 5_1 5_3 hash fx record io` | 4003 pass, 389 fail, 164 error, 1 crash | 128 s |
| `tests/run-guile-tests.sh hash alist strings srfi-1 numbers syntax` | 31,386 pass, 0 fail | 313 s |
| `tests/run-guile-tests.sh hooks coverage sandbox ecmascript` (LIMIT=300, cold module cache) | hooks: 14 pass, 1 fail; coverage, sandbox, ecmascript: killed at the limit | — |
| `tests/racket/run.sh linklet` | 7 of 7 linklets; the expander step and 44 programs were blocked by a corrupt cache (§3.3) | — |
| `#lang racket/base` hello, fresh cache | cold 428 s; warm 0.18 s | — |

Not run in the baseline:
- the full Chez mats, the full Guile suite and the full SRFI run (QSM-0.4 records them);
- `make test-escape`, `run-library-corpus.lisp`, `make test-programs`, `bench/`, `make bootstrap-check`;
- libguile, LilyPond and Guix, which need the podman container;
- Racket's own suite.

**Executables, measured 2026-11-12.** A whole image is dumped with
`uiop:dump-image`, with no compression; every mode's runtime is in one
image.

| Program | Size | zstd -9 | Start-up |
|---|---|---|---|
| R7RS hello (`--compile`) | 159,866,624 B | 32,197,180 B | 1.34 s |
| Chez hello | 160,063,264 B | — | 1.31 s |
| Guile hello | 159,932,168 B | — | 1.77 s |
| `#lang racket/base` hello | 476,650,440 B | 77,471,091 B | 2.21 s |
| The same Racket program via Racket 9.3 `raco exe` | 56,304,949 B | — | 0.43 s |

The SBCL here has `:sb-core-compression`.

### 3.3 Known defects found by the baseline (all are Milestone 0 tickets)

1. **CI has been red since 2026-10-26.** The last green run was
   2026-10-26T04:42Z. Every run since fails in `.github/actions/setup-lisp`
   with `Symbol "FDEFN-MAKUNBOUND" not found in the SB-KERNEL package` at
   `src/core.lisp:553`. CI pins SBCL 2.6.9; the code now needs 2.6.10
   (commit d8607ec). Ticket QSM-0.1.
2. **`bin/quasischeme` bakes in its install directory.** `-V` printed
   `install-dir "<home>/schemes/pseudoscheme/"` (the old checkout) after the repository
   moved. Every `(import (srfi N))` then failed with
   `cannot find library (SCHEME::SRFI SCHEME::|:1|)`, and `--racket -e`
   hung. The SRFI path comes from `asdf:system-relative-pathname` at image
   save time (`src/psyntax.lisp:1631`). Ticket QSM-0.2.
3. **A killed Racket run corrupts the module cache.** Later runs fail with
   `open-input-file: cannot open module file … base_rkt.zo` until the
   cache directory is changed. Ticket QSM-0.5.
4. **ECL no longer loads.** `src/numbers.lisp:290` (commit a9a9e09,
   2026-11-01) uses `sb-ext:` without `#+sbcl`, so the load fails with
   `There is no package with the name SB-EXT`. Commit 91aa594 had made
   R5RS, R6RS and R7RS pass on ECL. How to run the runners on ECL is
   undocumented. Ticket QSM-0.7.
5. **A tracked junk file:** `tests/fuzz/__pycache__/difftest.cpython-315.pyc`
   embeds an absolute home-directory path. Ticket QSM-0.6.
6. **Stale numbers in the docs.** QSM-0.4 corrects them.
   - README says "about 17,500" Chez mat clauses pass; `build/mats-latest.txt` (2026-10-25) says 20,528.
   - ROADMAP says the Guile suite has 43,190 passes; `docs/guile.md` says 43,278.
   - The docs say 44 CLI tests; there are 51.
   - `docs/executables.md` says a `racket/base` executable is 200 MB; it is 477 MB.
7. **A possible Chez regression.** `hash` mats went from 982 pass / 77 fail
   (2026-10-25) to 940 pass / 135 fail, on both the stale and a fresh
   binary. Ticket QSM-7.1.

### 3.4 Conventions

- **Lisp style.** Packages and nicknames `qs`, `qsx`, `qsr`, `qsg`, `qsl`,
  `qs-r7rs`. SBCL-specific code goes under `#+sbcl`, with a portable
  version after `#-sbcl`. File headers are `;;;;` prose that states what
  and why.
- **Scheme symbols** are CL symbols in the `SCHEME` package, named by
  inverted case (README "Symbols and case").
- **Prose docs** are plain and measured, with numbers and dates, citing
  `docs/…` paths and `file:line`.
- **ID schemes already in use; do not collide with them:**
  - "idea N" (`docs/optimizations.md`);
  - "Stage N" (`docs/guile.md`);
  - "milestone N" and "strategy A/B/C" (`docs/racket.md`);
  - `ROADMAP.md` sections 1–7;
  - SRFI numbers;
  - the string `M4` already appears.

  Harness IDs are `QSM-N.n`, milestones are written "Milestone N", and gates are `GATE-N`.
- **Environment variables** are documented in `docs/configuration.md`.
  Every new one must be added there.

### 3.5 Generated artifacts (never hand-edit)

- `src/*.qso` and `src/spack.lisp`: regenerated by `make bootstrap-pso`, or
  `(quasischeme-bootstrap:regenerate-pso-files)` (README "Bootstrap
  artifacts").
- `vendor/psyntax/psyntax-quasischeme.pp`: regenerated by
  `make bootstrap-psyntax` (`(qsx:rebuild)`).
- `make bootstrap-check` rebuilds both from two unrelated seeds and
  compares them with what is checked in. CI does the same.
- README's benchmark numbers between `<!-- bench … -->` markers:
  `python3 bench/summarize.py --update bench/RESULTS.md README.md`.

### 3.6 Upstream or vendored code (do not edit)

- `vendor/guile-test-suite/` (LGPL, unmodified)
- `vendor/chez-mats/`
- `vendor/chez-examples/`
- `tests/r6rs/` (Racket's R6RS suite)
- `tests/chibi/`
- `bench/r7rs-benchmarks/` (local changes only where marked `QUASISCHEME:`)

`vendor/psyntax/` is patched upstream code: patches are recorded in
`vendor/psyntax/README-quasischeme.md`, and a change there needs a
reviewer.

### 3.7 Tools

- **On PATH:**
  - Lisps: sbcl 2.6.10 (`:sb-core-compression`), ecl 26.5.5, abcl 1.9.2, ccl 1.14 darwinarm64;
  - qlot;
  - Schemes: chez and petite 10.4.1, racket/raco 9.3 CS, guile 3.0.11, chibi-scheme, gosh, csi, scheme48, idris2, snow-chibi;
  - podman, gh, python3 3.15, expect, clang, zstd.
- **Missing:**
  - `timeout`/`gtimeout`: use the driver's or `scripts/cap`'s process-group kill;
  - clasp, LispWorks, Allegro, clisp, roswell, akku, gsi, lilypond and guix: lilypond and guix run inside the container;
  - valgrind, hyperfine, abidiff.
- Tests that need a missing tool must skip with a message.

### 3.8 Git

- `main` tracks `echawk/main`. The second remote, `origin`, is upstream
  Pseudoscheme. There is no `.gitmodules`.
- **Nested repositories:**
  - `tmp/hawk/` is a reference clone of github.com/djwatson/hawk (now ignored);
  - `build/external/*` holds setup-script downloads (ignored). They are not submodules.
- **Left to the human (§10):** a stash (`stash@{0}`), two prunable
  worktrees, and the branches `worktree-agent-aa6a4caca0a6696f1` and
  `2.13-asdf`.
- **Ignored:** `bin/`, `/build/`, `boot/build/`, `*.fasl`, the session-ID
  files, `166-error.out`, `tmp/`, `.claude/settings.local.json`.
- **Caches outside the repository:**
  - ASDF fasls in `~/.cache/common-lisp/`;
  - the library cache in `~/.cache/quasischeme/`, with the Racket cache beside it;
  - the Makefile's logs in `/tmp/quasischeme-test-*.log`.

  Hermetic runs redirect them (AGENTS.md §7).

### 3.9 Untracked notes: inventory and owning tickets

The untracked files at the repository root are the user's notes. They
are read-only history and stay untracked and in place. Each open item
has a ticket that quotes it.

| Note | Open item (quoted or summarized) | Ticket |
|---|---|---|
| `todo` | "fix boostrap & test CI" | QSM-0.1 |
| `todo` | "should see if there are easy ways to make the scheme impl portable across all modern common lisp implementations. - abcl, ecl, clasp, dotcl, claminga, LCL, evergreen, ..." | Milestone 3 (QSM-3.1–3.10); other implementations: §10 item 7 |
| `todo` | "Bring in usocket for networking support across schemes which expect it" (done for SRFI 106 only) | QSM-4.9 |
| `todo` | "for guile, we should offer two systems perhpas? - :guile which binds directly to the C API/interface from common lisp - :pseudoscheme/guile which is our implementation" | QSM-4.7 |
| `todo` | "maybe `qsc` is the compiler (to common lisp) with qs as the repl/interactive?" | QSM-8.6 |
| `todo` | "also change version to 1.0 when the change occurs. - likely once guile and chez are complete & all srfi's are implemented." | §10 item 1 |
| `todo` | "there should be an interpreter for linklets in the source tree written in chez-scheme" | QSM-8.5 |
| `todo` | "additionally we should test and see how if the emitted code from schemify will run here" | QSM-8.4 |
| `todo` | "Guile test suite regressions (2026-10-24 …): ecmascript.test crashes … sandbox.test crashes … hooks.test: 'run-hook: destructive procs' fails … coverage.test: 1 fail, 1 error" | QSM-4.1 |
| `todo` | "libguile tests that run on any machine (no podman, no LilyPond, no real Guile)" | QSM-4.3 |
| `ideas.md` | "Allow for compiling scheme into C (using current frontend; ie will be a new emit for our core scheme)" | QSM-8.3 (spike) |
| `ideas.md` | "we should add a document which actually describes its behavior ; ie IIRC it is *essentially* r4rs" | QSM-0.10 |
| `future-directions-idea.md` | "We have to write our own `libguile.h` regardless. It must be written clean-room from the manual" | QSM-4.4 |
| `future-directions-idea.md` | "Real builds through `guix-daemon`." (Guix stage 3) | QSM-4.6 |
| `future-directions-idea.md` | "Keep schemify for cross-checking. Running both backends and comparing results is a cheap differential test." | QSM-8.4 |
| `future-directions-idea.md` | "the existing `contrib/racket-linklets` work would move to something like `src/racket/` with tests under `tests/`" | QSM-8.2 |
| `future-directions-idea.md` | "Chez's optimize level 3 would map to a `(safety 0)` mode." | QSM-8.1 |
| `future-directions-idea.md` | "Fewer boolean tests. Recognise procedures that return booleans and use CL tests directly, avoiding the `ps:truep` wrapper." | QSM-8.8 (verify) |
| `future-directions-idea.md` | "The Racket shim and the nanopass test both need converting." (no nanopass test is in the tree) | QSM-8.2 checks it |
| `next-steps.txt` | "Next is let-bound locals instead of pre-binding them to `'qs:false` and assigning them with `SETQ`." | QSM-2.6 |
| `next-steps.txt` | "After that comes the optimization-level switch, then the named-primitive, `defknown` and arm64 VOP layers" | QSM-8.1, QSM-8.7 |
| `next-steps.txt` | Items 1–7 (lazy resume) | none: tried and not kept (`docs/optimizations.md:677`, commit 2232bd6) |
| `tmp/sbcl-arm64-closure-init-bug.txt` (and the repro `.lisp`) | the upstream report for arm64 `CLOSURE-INIT` without a card mark | QSM-0.13 |
| `166-error.out` | SRFI 166: 7 failures, 1 error | none: fixed (352 passed, 0 failed on 2026-11-12) |
| `version.sexp` | contains `"3.0"`; nothing reads it | §10 item 1 |
| `tmp/hawk/` | a clone of a C tracing JIT | §10 item 2 |
| `old-revided-reports`, `paper.pdf`, `rnrs-pdfs/` | reference material | none |
| `claude-current`, `claude-session` | Claude session resume IDs | none (ignored) |

### 3.10 Existing plans and how they relate

- **`ROADMAP.md`** (2026-10-23). These sections are marked "Superseded by
  docs/harness/roadmap.md" with their text kept:
  - "Where things stand";
  - "3. Continuations";
  - "6. The other Schemes' modes";
  - the Portability bullet of "7. Directions queued".

  Sections 1 (Speed), 2 (The library cache), 4 (The Lisp bridge) and 5
  (Real-world libraries) remain the user's backlog and are not yet
  ticketed (§10 item 6).
- **Mode design documents:** `docs/continuations.md`,
  `docs/optimizations.md`, `docs/guile.md`, `docs/guile-vm.md`,
  `docs/libguile.md`, `docs/racket.md`, `docs/racket-linklet-compiler.md`,
  `docs/chez.md` and `docs/executables.md`. These are design references;
  if one conflicts with this roadmap, escalate.
- **Historical, read-only:**
  - `docs/rename-quasischeme.md` (done 2026-10-18);
  - the untracked notes (§3.9);
  - `build/agents/*.txt` (ignored notes from earlier agent sessions).

## 4. Architecture

```text
 R1RS..R7RS, Chez        Guile source              Racket source (.rkt)
       |                      |                           |
   psyntax (vendor/)    Guile's psyntax           Racket's expander (extracted linklet)
       |                      |                           |
       |                   Tree-IL ------.             linklets
       |                      |          |                |
       |              compile-tree-il   Guile compiler   compile-linklet-form
       |                      |          -> CPS -> bytecode -> VM / JIT (src/guile/vm*.lisp)
       v                      v                           v
                     core Scheme (s-expressions; spec: QSM-0.10)
                                   |
        open-top-level: open-primitives, definitions-as-letrec   (src/psyntax.lisp)
                                   |
        optimize-core: cpletrec, cp0, cptypes, cpcommonize, cpdx (src/cp*.lisp)
                                   |
        cc-transform (full continuations; src/continuations.lisp)  -- no CPS
                                   |
        Pseudoscheme translator: alpha -> node tree -> generate (src/*.scm, .qso)
                                   |
        Common Lisp + post-passes -> SBCL compile / compile-file (+ src/sbcl-vops.lisp)
                                   |
   runtimes: src/r6rs, src/r7rs, src/numbers.lisp, src/chez, src/guile,
             src/racket/native, src/libguile (C), src/interop.lisp
                                   |
   bin/quasischeme = one saved SBCL image with every mode   (contrib/cli)
```

### 4.1 Recommended libraries and tools

| Concern | Choice | Why |
|---|---|---|
| Portability shims | float-features, trivial-garbage, bordeaux-threads (v2 API), trivial-gray-streams, trivial-cltl2, CFFI, babel, cl-unicode, UIOP (already used; ROADMAP §7) | Already the project's choice; keeps SBCL internals behind `#+sbcl` |
| Sockets | usocket (already used for SRFI 106) | Portable across Lisps |
| Image compression | SBCL `:compression` with zstd (`:sb-core-compression`, SBCL ≥ 2.2.6; https://bugs.launchpad.net/bugs/1881089) | 160 MB to 32 MB measured; costs start-up time |
| Tree-shaking | The user's `tree-shaker` (ASDF system `tree-shaker` 0.1.0, unpublished, commit `ce22e9d`, found through Quicklisp's local projects; SBCL only, tested on 2.6.9 arm64), behind a flag | 8–14% off a small program per its README; must keep the runtime's packages |
| Lint (ratchet only) | sblint (https://github.com/fukamachi/sblint) and/or Mallet (https://github.com/fukamachi/mallet): **verify in QSM-0.11** | Counts as a ratchet, not a gate on today's backlog |
| Coverage | `sb-cover` (an SBCL contrib): **verify in QSM-0.11** | Reports only |
| Property tests | check-it (https://github.com/yurrriq/check-it): **verify in QSM-0.12** | For optimizer passes |
| Differential testing | `tests/fuzz/difftest.py` (exists), with oracles Guile (exists), Chez, Racket and Chibi (all installed) | Checks against independent implementations |
| CI with several Lisps | 40ants/setup-lisp (https://github.com/40ants/ci): **verify in QSM-0.8**; one report says only SBCL and ECL work | The matrix for ECL and CCL |

### 4.2 Repository layout (harness files marked "new")

```text
AGENTS.md                      new: rules for every agent
CLAUDE.md                      new: @AGENTS.md
docs/harness/roadmap.md        new: this plan
docs/harness/TICKETS.md        new: status board
docs/harness/agent-protocol.md new: lifecycle, reviewer checklist, gates
docs/                          existing mode design documents (references)
notes/                         new: handoff, review and gate notes; templates/
.claude/skills/                start-ticket, finish-ticket, review-ticket, milestone-gate (new);
                               quasischeme-dev, pipeline-change, measure-perf, correctness (new);
                               run-quasischeme (existing)
scripts/                       planned in QSM-0.3: cap, check.sh
src/  vendor/  tests/  boot/  contrib/  utils/  bench/  examples/   as in README "Repository layout"
```

## 5. Domain model / core data structures

The hub is the **core Scheme form**: the s-expression language every front
end produces and the back end consumes (specified by QSM-0.10). The
others:
- **psyntax core output:** `(primitive x)` and `G$n` gensyms.
- **Tree-IL:** 18 struct types.
- **Linklet:** an s-expression with correlated objects.
- **Optimizer side tables:** `*vi*`, plus marks `%cp-the-T`,
  `%cp-assume-T` and `%cp-dx`.
- **Continuation frames:** `#(machine promoted site n live …)` on
  `*fstack*`, or SBCL arm64 stack-site marks.
- **The Pseudoscheme node tree:** tagged vectors.
- **Library cache entries:** fasls keyed by a build signature.

**Invariants**
- **No CPS of general code.** Scheme procedures are ordinary Lisp
  functions with ordinary calls and returns, so Lisp code (`sort`,
  `mapcar`, CLOS) calls them directly. (Human decision, 2026-11-12.)
- **SBCL-specific code is guarded.** It sits under `#+sbcl` (or
  `#+(and sbcl arm64)`), with a portable fallback that the other hosts
  run, and the fallback is tested (QSM-0.7 counts unguarded uses).
- **Every front end's output is valid core Scheme,** accepted by the
  QSM-0.10 validator.
- **Optimizer levels agree.** `QUASISCHEME_OPTIMIZE=0`, `1` and `2`, full
  and escape-only continuations, and `QUASISCHEME_FAST=0` all produce the
  same observable behavior (difftest's configurations).
- **Generated files come from their generator.** The bootstrap fixpoint
  holds (`make bootstrap-check`).
- **Caches never change behavior.** A cold cache, a warm cache and
  `QUASISCHEME_LIBRARY_CACHE=0` give the same results, and a killed run
  never leaves a cache that later runs fail on.
- **No absolute developer paths** in tracked files or in saved images'
  behavior.
- **Conformance never regresses** below the recorded baseline
  (`docs/harness/baseline.md`, from QSM-0.4) on any host.
- **Size and debugging flags are opt-in.** Tree-shaking and stripping
  debug information happen only when explicitly requested.

## 6. External integrations: facts and pain points

### 6.1 Host Common Lisps
- **SBCL** 2.6.10 was released 2026-10-29 (https://sbcl.org/news.html).
  - The CI pin is 2.6.10 (QSM-0.1).
  - `src/sbcl-vops.lisp` and `src/sbcl-compiler.lisp` patch SBCL internals, written against `sbcl-2.6.9`; they switch on when the internals they use exist.
- **ECL.** 26.5.5 is installed locally. 26.3.27 was released 2026-03-27
  (https://ecl.common-lisp.dev/posts/ECL-26327-release.html).
  - It compiles through C, so it is slow to compile.
  - Its compiled code eliminates only self tail calls (verify in QSM-3.2).
- **CCL.** 1.14 darwinarm64 is installed and runs. The 1.13 release notes
  excluded arm64, and the Homebrew formula is deprecated
  (https://lists.clozure.com/pipermail/openmcl-devel/2024-August/012910.html,
  https://formulae.brew.sh/formula/clozure-cl). Verify the arm64 build's
  status in QSM-3.4.
- **ABCL** 1.9.2 (2023). It cannot save images (unverified; QSM-3.8) and
  has no TCO.
- **Clasp** 2.7.0 (2025-01, https://clasp-developers.github.io/news.html).
  Not installed (QSM-3.9).
- **Tail calls.** The CL standard does not require tail-call elimination;
  SBCL and CCL do it, the others only partly (https://quickdocs.org/ptc).
  A host without it needs a trampoline strategy (QSM-3.2).
- **SBCL arm64 bug.** `CLOSURE-INIT` stores without a GC card mark. A local
  fix is in `src/sbcl-compiler.lisp:259`. No upstream fix was found by
  2026-11-07 (https://planet.sbcl.org/); verify in QSM-0.13.

### 6.2 Reference implementations
- **Racket** 9.3 (2026-08-13, https://blog.racket-lang.org/2026/08/racket-v9-3.html).
  - The source is fetched by `utils/racket/setup.sh` into `build/external/racket` (tag v9.3).
  - Packages are fetched by `utils/racket/packages.sh` into `build/external/racket-pkgs`.
  - Racket disclosed a compromised macOS snapshot build host: snapshots built on or before 2026-08-10 are suspect. Use release tags only.
- **Guile** 3.0.11 (2025-12-01). Guile mode loads the installed Guile's
  Scheme sources.
- **Chez** 10.4.1: `chez`/`petite` on PATH; source in
  `build/external/chezscheme`.
- **Racket CS sizes.** The floor is the Chez boot files; `raco exe` keeps
  only reachable modules; boot files can be LZ4-compressed, at about a 25%
  start-up cost
  (https://racket.discourse.group/t/how-to-make-small-executables/2244,
  https://racket.discourse.group/t/code-compression-options/908).
  Measured locally: 56.3 MB for a `racket/base` hello, starting in 0.43 s.

### 6.3 Container (podman)
`utils/container/` builds a Linux container with Guile, Guix and
LilyPond. libguile, LilyPond and Guix tests run only there.
**Pain point:** podman needs `podman machine` running on macOS. Tests
that need it skip with a message when it is absent.

### 6.4 Quicklisp
The runners load `~/quicklisp/setup.lisp` when it exists and fetch any
missing dependencies on first use.
**Pain point:** the first run needs network access. CI caches
`~/quicklisp`.

### 6.5 GitHub Actions
- `.github/workflows/ci.yml` has a `test` job and a `bootstrap` job;
  `bench.yml` runs by hand.
- The runners are x86-64, so the arm64-only VOP layer is off there and CI
  exercises the portable continuation frames. Good for portability; bad
  for catching arm64-only bugs. Local gate runs cover arm64.

### 6.6 SRFIs and R7RS-Large
- **SRFIs** (https://srfi.schemers.org/, fetched 2026-11-12):
  - the newest final SRFI is 279;
  - SRFI 272 (Pretty Printing, final 2026-11-01) is not in `-V`'s `scheme.srfi` list (QSM-6.1);
  - drafts to watch: 266, 268, 276 and 280–288.
- **R7RS-Large.** Only the Red edition (data structures) and the Tangerine
  edition (numerics, generators, regex, mapping, bitwise, format) were
  finalized (https://small.r7rs.org/wiki/RedEdition,
  https://groups.google.com/g/scheme-reports-wg1/c/Vk8oqyUoLHg).
  - The work has since split into Foundations and Batteries, published as fascicles, with a 2028 target (https://scheme-reports.simplelists.com/scheme-reports/msg/26443044/).
  - The Batteries work is reported as stalled.
  - So the plan is an audit of Red and Tangerine (QSM-6.3) and tracking Foundations (QSM-6.6).

## 7. Core algorithms

### 7.1 The pipeline
See §3.1 and §4. QSM-0.9 writes the complete pipeline document: every
front end, every IR, each with its producer and consumer at
`file:line`, and one program traced through every stage using the real
tools (`QUASISCHEME_OPTIMIZE_TRACE=1`, `--emit-lisp`, `,lisp`).

### 7.2 Continuations (Milestone 2)
The current design is described in `docs/continuations.md`.
- **Capture.** Machines (state-machine procedures) record frames: on
  `*fstack*` (portable), or as code marks read from SBCL's stack (arm64
  stack sites). Capture copies only new frames.
- **Re-entry.** Throw to the base, then rebuild every frame recursively,
  outermost first. This is O(depth) per re-entry.
- **v1 work, ordered for measurable wins:**
  1. benchmarks (QSM-2.1);
  2. lazy rebuild of the innermost K frames over an underflow frame
     (QSM-2.2): O(K) per re-entry, and iterative;
  3. cross-library safety, so fewer sites (QSM-2.3);
  4. frame-aware primitives, so fewer barriers (QSM-2.4);
  5. one dynamic environment, so capturing it is O(1) (QSM-2.5);
  6. let-bound locals (QSM-2.6).
- **Host-specific work, each with a portable fallback:**
  - stack sites and the other VOPs on x86-64 (QSM-2.7a to d);
  - a cheaper portable frame stack (QSM-2.8);
  - a spike on copying SBCL's stack directly (QSM-2.9).
- **Properties every change keeps:**
  - the continuation suite passes;
  - the R5RS, R6RS and R7RS suites pass with full continuations;
  - difftest agrees across `default`, `escape`, `no-stack-sites`, `site-closures` and `parametric`;
  - re-entry through a frame-aware primitive gives the same result as escape-only where both are defined.

### 7.3 Executable layering (Milestone 1)
- **v1, exact and simple:**
  - measure each ASDF system's share of the image (QSM-1.3);
  - save a base image (core, R5RS/R6RS/R7RS, Chez, CLI);
  - load the Guile, libguile and Racket layers from fasl bundles on demand when their flag is given (QSM-1.4);
  - build a Racket executable from the base image plus the Racket layer plus only the compiled linklets the program reaches (QSM-1.5).
- **Stretch:**
  - a shared installed runtime plus per-program fasls, Racket's SharedCollects model (§10 item 10);
  - tree-shaking under a flag (QSM-1.6).
- **Pain points:**
  - a saved image's state that lives in specials must be re-established when a layer loads;
  - the Racket saved core preloads `racket/base`, which is why it is large;
  - SBCL's compiler stays reachable, so even a shaken image keeps it (tree-shaker README).

## 7b. Correctness strategy

| Module / area | Rung now | Tools | Evidence required per ticket |
|---|---|---|---|
| Optimizer (`src/cp*.lisp`), continuation transform (`src/continuations.lisp`), translator (`src/*.scm`) | Differential and generative, plus suites | `difftest.py` configurations; check-it properties (verify in QSM-0.12); the QSM-0.10 core validator | New transformation: a difftest configuration or a property showing O0 and O2 (or full and escape) agree, plus a regression test |
| Mode runtimes (`src/r6rs`, `src/r7rs`, `src/chez`, `src/guile`, `src/racket/native`) | Conformance suites plus oracle diffs | Upstream suites (chibi, Racket R6RS, Chez mats, Guile suite, racket-test-core); oracle runs against chez, guile, racket, chibi | Per-mode tally at least the baseline; a failing upstream test fixed gets its runner count updated |
| SBCL-specific code (`src/sbcl-*.lisp`, `#+sbcl` blocks) | Cheap ratchets | Count of unguarded `sb-` references (QSM-0.7), SBCL warning counts (QSM-0.11) | Counts do not rise; the portable fallback is exercised by a test with the SBCL path off (`QUASISCHEME_FAST=0`, `QUASISCHEME_STACK_SITES=0`) |
| libguile C layer (`src/libguile/*.c`) | Example tests (container) | `tests/libguile/run.sh`; **future rungs:** `abidiff` against real libguile on Linux (ELF only, https://man7.org/linux/man-pages/man1/abidiff.1.html), ASan/UBSan | Program tests in the container |
| Generated files | Fixpoint | `make bootstrap-check` | Regenerated, never hand-edited |
| Everything else | Example tests plus ratchets | Runners, `contrib/cli/test.sh`, the QSM-0.11 counts | Tests for the change, including an error path |

- **Commands:** `scripts/check.sh` (planned in QSM-0.3), with the ratchet
  counters from QSM-0.7 and QSM-0.11, and `--full` adds the difftest run
  from QSM-0.12.
- **Ratchet:** strictness only increases. Counts are recorded in
  `docs/harness/baseline.md` and may only go down. A suppression needs a
  justification comment, a ticket ID and reviewer approval recorded in the
  review note.
- **Future rungs** (not adopted yet): libguile ABI checks with `abidiff`
  in the container; formal methods (the PLT Redex R6RS model,
  https://users.cs.northwestern.edu/~robby/an-operational-semantics-for-scheme,
  as an oracle for core forms; Coalton for new pure passes).
- **Standing gate prompt:** at every gate the reviewer considers, and
  records in the gate note, whether any module should move up a rung.

## 8. Milestones and tickets

Tickets are sized for one builder session. Each milestone ends at a
reviewer gate. **Parallel tracks:**
- after GATE-0: Track S (Milestone 1), Track C (Milestone 2) and Track P
  (Milestone 3), one builder each;
- later: Track G (4), Track R (5), Track N (6) and Track Z (7);
- Milestone 8 last.

The default test for every ticket is `scripts/check.sh` (until QSM-0.3
merges: the runners in AGENTS.md §7). "Tally ≥ baseline" means the
counts in `docs/harness/baseline.md`.

### Milestone 0: Baseline and hygiene

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-0.1 | Fix CI: SBCL 2.6.10 | (1) `.github/actions/setup-lisp/action.yml` installs SBCL 2.6.10 x86-64 Linux with a verified sha256 (fact checked against sbcl.org: verify); (2) `quasischeme.asd` fails at load with a message naming the minimum SBCL version when an internal it needs is absent, instead of a READ error; (3) `make test` and `boot/bootstrap.sh --all --check` pass locally; (4) the handoff note gives the exact `gh run` command for the human to check after pushing. Quotes `todo`: "fix boostrap & test CI". | `make test`; `SBCL=sbcl boot/bootstrap.sh --no-install --check` |
| QSM-0.2 | Relocatable install and stale-binary check | (1) The image finds `src/srfi/` and other source directories from `QUASISCHEME_HOME`, else from the executable's own location, else from the build root, never only from a path baked in at save time; (2) `-V` prints the build's git commit and the resolved install directory; (3) a CLI test copies the tree to a new directory, runs the binary there, and `(import (srfi 1))` works; (4) `scripts/check.sh` (or the runner) warns when `bin/quasischeme` is older than `HEAD`; (5) `docs/configuration.md` documents `QUASISCHEME_HOME`. | `make -C contrib/cli test` |
| QSM-0.3 | Portable process-group cap and `scripts/check.sh` | (1) `scripts/cap SECS CMD…` runs a command in its own process group, kills the whole group after SECS, and exits 124 with a message; works in sh, bash and zsh on macOS and Linux; (2) `scripts/check.sh [--quick\|--full] [--lisp sbcl\|ecl\|ccl]` runs the suites with every cache redirected under `build/check/`, prints one tally line per suite, compares them with `docs/harness/baseline.md`, and exits non-zero on any regression or cap; (3) `--quick` covers syntax-case, r7rs, r5rs, continuation and interop in under 3 minutes on the reference machine; `--full` covers every `tests/run-*-tests.lisp`, the CLI tests, the SRFI programs and difftest; (4) no output goes outside the repository. | `scripts/check.sh --quick` |
| QSM-0.4 | Record the baseline | (1) `docs/harness/baseline.md` holds every suite's tally per host (SBCL now; ECL and CCL as far as they get), including the full Chez mats, the full Guile suite with cold and warm module caches, all SRFI programs, `make test-escape`, the library corpus, `tests/racket/run.sh linklet`, bench geomeans, and the executable-size table, with versions and the date; (2) a machine-readable section that `check.sh` reads; (3) stale numbers corrected in README.md, `docs/executables.md` and `docs/chez.md` (see roadmap §3.3 item 6), with the old `ROADMAP.md` table left as it is under its superseded marker. | `scripts/check.sh --full` |
| QSM-0.5 | Crash-safe Racket and library caches | (1) Every cache file (`.zo`, `.fasl`, `.meta`, saved cores) is written to a temporary name and renamed into place; (2) an entry that fails to load is discarded and rebuilt rather than signaling; (3) a test kills a cold `#lang racket/base` run partway (`scripts/cap`) and a rerun then succeeds; (4) the same for the library cache. | the new kill-and-rerun test |
| QSM-0.6 | Repository hygiene | (1) `tests/fuzz/__pycache__/` is removed from the index (`git rm --cached`) and `__pycache__/` is ignored; (2) `check.sh` fails when a tracked text file contains an absolute home-directory path (`/Users/<name>/`, `/home/<name>/`); (3) `difftest.py` writes nothing in the tree when `--keep` names another directory. | `scripts/check.sh --quick` |
| QSM-0.7 | ECL loads again, with a guard | (1) `src/numbers.lisp:290` and any other unguarded SBCL reference is fixed so `quasischeme/r7rs` loads on ECL 26.5.5; (2) R5RS 189/189 and R7RS 978/978 on ECL; (3) a lint (`scripts/sbcl-refs` or in `check.sh`) counts `sb-` package references outside `#+sbcl` and the allowed files, records the count in the baseline, and fails when it rises; (4) the command for running a runner on ECL is documented in AGENTS.md §7. | `scripts/check.sh --quick --lisp ecl` |
| QSM-0.7a | ECL report suites and SBCL-reference guard | Deliver the source reference check, baseline and documented ECL report commands from QSM-0.7. Record R5RS and R7RS results on ECL. QSM-0.7 retains the full quick check. | `tests/test-check.py`, the ECL report runners and `scripts/check.sh --quick` on SBCL |
| QSM-0.8 | CI host matrix (smoke) | (1) CI gains ECL and CCL jobs that load the system and run the runners that pass today on that host; (2) CCL's state is established (does `quasischeme/r7rs` load on CCL 1.14?) and recorded in the baseline; failures become follow-up rows in Milestone 3; (3) the per-host baselines are what the jobs compare against. | the workflow, run locally with `scripts/check.sh --lisp ccl` |
| QSM-0.9 | Pipeline and IR document | `docs/pipeline.md`: (1) every front end (R1RS–R7RS, Chez, Guile native, the Guile VM path, Racket) to CL; (2) a table of each IR with its representation, producer and consumer (`file:line`); (3) one small program traced through every stage with real output from `QUASISCHEME_OPTIMIZE_TRACE=1`, `--emit-lisp` and `,lisp`; (4) linked from README.md and AGENTS.md. The reviewer checks every `file:line`. | reviewer spot-check |
| QSM-0.10 | Core-language specification and validator | (1) `docs/core-language.md`: every core form, its semantics, and how it differs from R4RS and R5RS (`values`, `letrec*`, `case-lambda`, `(primitive x)`, letrec checks, continuation marks as calls), quoting `ideas.md`: "it is *essentially* r4rs - should note this somewhere explicitly"; (2) a validator (`QUASISCHEME_CHECK_CORE=1`) that checks each form entering `host-eval`; (3) it accepts everything the R5RS, R6RS and R7RS suites and the Guile and Racket smoke tests produce, and rejects at least 10 malformed forms in a test. | `QUASISCHEME_CHECK_CORE=1 scripts/check.sh --quick` |
| QSM-0.11 | Ratchet counters: warnings, lint, coverage | (1) `check.sh` records the number of compiler warnings and style-warnings in a full load and fails when it rises; (2) sblint and/or Mallet are tried, and their counts recorded or the tool rejected with reasons (verify); (3) a documented `sb-cover` command produces a coverage report for one runner (report only, not gated). | `scripts/check.sh --quick` |
| QSM-0.12 | Differential and generative testing | (1) `difftest.py` gains oracles Chez (via `chez-akku`'s R7RS libraries or a prelude), Racket (`#lang r7rs` or a prelude: verify) and Chibi, each skipped with a message when absent; (2) a fixed seed range runs in `check.sh --full`; (3) at least one check-it property (or a generator in Python if check-it is rejected) asserts that `QUASISCHEME_OPTIMIZE=0` and `2` agree on random core forms; (4) the counts are recorded. | `scripts/check.sh --full` |
| QSM-0.13 | SBCL arm64 CLOSURE-INIT: prepare the upstream report | (1) The repro from `tmp/sbcl-arm64-closure-init-repro.lisp` is copied (not moved) into `tests/sbcl/closure-init-repro.lisp`; (2) it is run on stock SBCL 2.6.10 arm64 and on SBCL master (fetched into `build/external/`), with results recorded; (3) `docs/harness/sbcl-closure-init-report.md` is ready for the human to file at bugs.launchpad.net/sbcl; (4) the local fix in `src/sbcl-compiler.lisp` is switched off automatically once upstream has the barrier. Agents do not file it; filing is the human's. | `sbcl --non-interactive --no-userinit --load tests/sbcl/closure-init-repro.lisp` |
| QSM-0.14 | Portable runtime load on installed hosts | (1) `quasischeme/rts` and a basic Scheme expression load and run on SBCL, ECL, ABCL, and CCL; (2) remove the unguarded SBCL infinity reference and nonportable hash-table keywords exposed by host smoke; (3) focused regression tests cover gensym identity and integer division overflow; (4) record remaining host blockers without running Chez, Guile, or Racket suites. | capped host smoke and plain Scheme runners |
| QSM-0.15 | Verify the public report APIs on installed Lisp hosts | Load the `:r5rs`, `:r6rs` and `:r7rs` ASDF shorthands, evaluate through their exported packages and verify an error path. Fix shared loading and error conversion issues. Record remaining host compiler failures and the launcher requirements. | `tests/run-report-api-tests.lisp` |
| QSM-0.16 | Linux: saving an executable never finishes | (1) `--compile` and SRFI 138's `compile-r7rs` finish on x86-64 Linux; (2) Lisp code reads and writes `thread_control_stack_size` with its C type; (3) a test shows that setting the size leaves the variable after it alone; (4) the full CLI script passes on Linux, so CI's "Command line" step ends. | `tests/run-sbcl-tests.lisp`; `make -C contrib/cli test` |
| QSM-0.17 | A program's variable that starts as `#f` | (1) A variable a program binds to `#f`, reads and then sets reads as `#f`, in every mode that uses psyntax and at every optimizer level; (2) a definition read before it is made is still an error (R6RS 11.4.6); (3) the psyntax image is regenerated and reproduces itself; (4) code that reads no such variable early compiles as before. | `tests/run-library-tests.lisp`; `boot/psyntax.sh` |
| QSM-0.18 | Tail calls and continuation marks on x86-64 | (1) `call-with-values` calls its consumer in tail position, whatever the producer captures; (2) `with-continuation-mark` in tail position replaces the frame's mark on x86-64 as on arm64; (3) loops of millions of iterations through each run in constant stack. | `tests/run-continuation-tests.lisp`; `sh tests/racket/run.sh linklet` |
| QSM-0.19 | Inline flonum, fixnum, bitwise and struct operations | (1) the two- and three-argument flonum operations, flonum vectors, fixnum and bitwise operations have an inline case in every mode; (2) in Racket mode, so do the procedures of a `struct` the linklet defines; (3) each agrees with its procedure on wrong types, zeros, NaN and the limits; (4) before and after times of the slow programs of the published comparison are recorded. | `tests/run-optimizer-tests.lisp`; `sh tests/racket/run.sh linklet` |
| QSM-0.20 | SBCL 2.6.10's compile time, and small Linux faults | (1) SBCL 2.6.10 gets the replacements for its quadratic and cubic compiler passes; (2) a test fails when an SBCL that needs them doesn't get them; (3) the machine code is the same with and without. | `tests/run-sbcl-tests.lisp` |
| QSM-0.21 | Racket mode timed against Racket CS | (1) A script times the published comparison's 110 programs in Racket mode and in Racket CS on one machine, checks their answers and records the times in the repository; (2) it fetches the programs at a fixed commit, copying none; (3) `current-jiffy`, Guile's and Racket's clocks tell a tenth of a millisecond on Linux. | `python3 bench/workloads.py run`; `tests/run-optimizer-tests.lisp` |
| QSM-0.22 | Racket mode's largest gaps to Racket CS | (1) The programs of QSM-0.21 furthest behind Racket CS are profiled in order and the causes fixed in the compiler, the optimizer or the runtime, for every program; (2) before and after are measured on one machine; (3) each change has a test whose expected output Racket CS gave; (4) what is left is described. | `python3 bench/workloads.py table`; `tests/run-optimizer-tests.lisp`; `tests/racket/programs/` |
| QSM-0.23 | Racket mode's largest gaps, again | As QSM-0.22, from the programs furthest behind after stack sites on x86-64, `lazy-sieve` first (asked for on 2026-12-23): (1) a closure made by a procedure that can be captured allocates one object; (2) arithmetic procedures passed as values take two arguments without a list; (3) before and after on one machine; (4) tests. | `python3 bench/workloads.py table`; `tests/run-continuation-tests.lisp`; `tests/run-fast-layer-tests.lisp` |
| QSM-0.24 | Compare with Chez, on more suites | (1) r7rs-benchmarks timed side by side on one machine against Chez with its own procedures; (2) other Scheme benchmark suites found, and run where they can be; (3) scripts, results and which figure is the fair one in `bench/`. | `python3 bench/suites.py table` |
| QSM-0.25 | Smaller heap and stack | (1) The smallest heap and stack each main job works in are measured, and what holds the memory is found (docs/memory.md); (2) whether anything leaks is said plainly; (3) the largest needs are cut; (4) the tests, CI and the command ask for less. | every suite in 1 GB and a 64 MB stack |
| QSM-0.26 | Library bodies that grow | (1) The 412 SRFI libraries load in one uncached session in 1 GB, with a margin, as CI runs them; (2) a body whose variables are all saved at each of many calls compiles as many forms; (3) no benchmark program gets slower. | `tests/run-library-corpus.lisp src/srfi --skip reference` with `QUASISCHEME_LIBRARY_CACHE=0` |
| QSM-0.27 | Cheaper continuations | From QSM-0.24's comparison with Chez: (1) a continuation called only as the last thing its `call/cc` does costs nothing, through loops and procedures too; (2) other escapes cost less; (3) re-entering a continuation costs the frames it goes on to, not all it has; (4) every answer is Chez's or Racket CS's. | `tests/run-continuation-tests.lisp`; `tests/racket/programs/escapes.rkt` |
| QSM-0.28 | The programs furthest behind Chez | From QSM-0.24's comparison: (1) the programs over 1.7 times Chez's time after QSM-0.27 are profiled, and what holds each up is fixed or described; (2) a program that can't capture a continuation pays nothing for them; (3) tests; (4) both suites timed again. | `python3 bench/suites.py table`; the CLI tests |
| QSM-0.29 | A frame pointer lost above a list's head | (1) Lisp compiled by the command is right where a list is built from calls of the procedure itself; (2) every SBCL VOP that moves the stack pointer is known to the fast layer; (3) a test that fails without the fix. | `tests/run-fast-layer-tests.lisp` |
| QSM-0.30 | Number types | (1) A loop or recursion that steps an integer by a constant tests nothing it needn't, when it starts from a number nothing is known of; (2) flonum loops likewise; (3) the same values as Chez's at the ends of the fixnums and for other numbers; (4) no benchmark program gets slower. | `tests/run-optimizer-tests.lisp`; `tests/fuzz/difftest.py`, configuration `no-fixnum-versions` |
| QSM-0.31 | Inlining across libraries | (1) A library's small procedures and constants are in line in what imports it, from the library cache too; (2) R6RS records' accessors, mutators, predicates and constructors are in line for a record of exactly the type; (3) a library that changes is never used with what was inlined from its old version; (4) the same values and errors as Chez. | the CLI tests, "library inlining"; `tests/library-inlines/` |
| QSM-0.32 | Specialize on procedure arguments | (1) A known procedure called with a known procedure as an argument, which it passes on unchanged to itself, gets a copy in which calls of that argument are direct; (2) copies are limited in number and size, and procedures keep their identity; (3) `matrix`, `cpstak` and `queens` are timed before and after; (4) no benchmark program gets slower, on any Lisp the same code runs. | tests/run-optimizer-tests.lisp; `python3 bench/suites.py` |
| QSM-0.33 | Deep recursion | (1) The ways to make it cheaper and what each costs are written down (docs/deep-recursion.md); (2) the most promising are tried; (3) `ack`, `divrec`, `nfa` and `bague` before and after; (4) no other program gets slower. | bench; `tests/run-fast-layer-tests.lisp` |
| QSM-0.34 | Pairs, vectors and records on the stack | cpdx finds those that don't outlive the call that makes them, where no continuation can be captured, and marks them. | tests/run-optimizer-tests.lisp |
| QSM-0.35 | Cheaper allocation | Profile `deriv`, `dderiv`, `binarytrees` and `browse`; cut what isn't SBCL's own cost, and say what is. | bench |
| QSM-0.36 | Inline by the size after optimizing | cp0 tries a call's inlining and keeps it by the result's size, with a limit on the effort. | tests/run-optimizer-tests.lisp; compile times |
| QSM-0.37 | Unboxed complex numbers | A loop's inexact complex variables are two floats. | `mbrotZ` |
| QSM-0.38 | Reading numbers from ports | `read` of a number from a port doesn't go through a string. | `read1`, `sum1` |
| QSM-0.39 | Common subexpressions | Only once a program is found that it helps. | bench |
| QSM-0.40 | Loop-invariant motion | Only once a program is found that it helps. | bench |
| QSM-0.41 | Compare with Hawk | (1) Hawk built and timed beside Chez and quasischeme on one machine, on every suite in `bench/`; (2) what its design suggests is on the roadmap; (3) the scripts run it. | `bench ... hawk`; `python3 bench/suites.py run --system hawk` |
| QSM-0.42 | Flonum copies of procedures | A procedure that isn't a loop, called with flonums, has a copy whose parameters and result are unboxed. | tests/run-optimizer-tests.lisp; `fibfp`, `ray`, `nucleic` |
| QSM-0.43 | Vectors of flonums, unboxed | Done: a vector's representation can't change in place in Common Lisp, so loops work on copies. | docs/flonum-vectors.md; `fft` |
| QSM-0.44 | String operations | `string-append`, `substring` and the like cost what the copy costs. | `string` |
| QSM-0.45 | Port operations | Reading and writing characters costs less per character. | `cat`, `wc`, `sum1`, `read1` |
| QSM-0.46 | Guile mode's arithmetic through the optimizer | The types and versions of src/cptypes.lisp fire on Guile code. | tests/guile-numbers; `mbrot`, `nucleic`, `pnpoly` in Guile mode |
| QSM-0.47 | Integer ranges, and cheaper vectors of numbers | An index is known to be one through arithmetic and comparisons; an access of SRFI 4's vectors tests the vector once. | tests/run-optimizer-tests.lisp; `fft` on an f64vector |
| QSM-0.48 | The optimizer knows R6RS's primitives in every mode | `fl*`, `fx+`, `f64vector-ref` and the rest have types, are folded and dropped where unused, and don't keep a library's procedure from being inlined. | tests/run-optimizer-tests.lisp |
| QSM-0.49 | Slow calls found by profiling every benchmark | No program of r7rs-benchmarks spends much of its time in a procedure of ours that could be open-coded or do less. | tests/run-optimizer-tests.lisp; `puzzle`, `maze`, `simplex` |
| QSM-0.50 | Guile mode: a file's definitions compiled together | A module's or a script's definitions are one body to the optimizer, as Guile's letrectify makes them. | tests/guile-units; r7rs-benchmarks in Guile mode |
| QSM-0.51 | Guardians, while another thread collects | A guardian's search for unreachable objects never ends the process; it looks again when the other threads' stacks can be read. | tests/run-sbcl-tests.lisp |
| QSM-0.52 | Allocation in Racket mode: memory kept between collections | A program that allocates steadily has no page faults after its first nursery; `map` makes its list once, in order; `sqrt` of a positive flonum is open-coded in every mode. | tests/run-continuation-tests.lisp, tests/run-optimizer-tests.lisp; `deriv`, `gcbench`, `cps-fib` |
| QSM-0.53 | Compact strings | A long string of ASCII takes one byte a character on SBCL, in every mode, and stays the same object when another character is stored in it; no program is slower for it. | tests/run-library-tests.lisp; difftest `compact-strings`; `string`, `bv2string` |
| QSM-0.54 | Guardians with many objects, and while others collect | A search costs what the heap costs, not that times the objects guarded; it doesn't sleep while other threads collect; after a collection the program asked for, a guardian always looks. | tests/run-sbcl-tests.lisp |
| QSM-0.55 | Reading, characters, strings and flonums in Guile mode; symbols' names | A program takes at most three times as long in Guile mode as in R7RS mode, where some took twenty: plain data is read from the port's buffer, flonums stay unboxed in what a file exports. | tests/guile-read, tests/guile-units/kinds.scm; r7rs-benchmarks in Guile mode |
| QSM-0.56 | Procedures that calls return, inlined | `(let ((add2 (adder 2))) (add2 x))` has no call in it: cp0 walks a form again when it binds a procedure that a call returned. | tests/run-optimizer-tests.lisp; `transducers` in Racket mode |

**Gate 0 demo:** a clean clone of `main` with `scripts/check.sh --full`
passes on SBCL, matching `baseline.md`. `scripts/check.sh --quick --lisp
ecl` passes. The CCL result matches its recorded baseline. After the
human pushes, the GitHub Actions run of that commit is green on the SBCL,
ECL and CCL jobs. A copied tree runs `(import (srfi 1))`. The executable
size table and the benchmark geomeans are recorded.

**Pain point:** CI runs x86-64 and develops on arm64. The VOP layer is
arm64-only, so CI tests the portable continuation frames; local runs test
the stack sites.

### Milestone 1: Size and start-up (Track S)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-1.1 | Size and start-up measurement | `scripts/measure-exe` builds hello in every mode (r7rs, r6rs, r5rs, chez, guile, `racket/base`, `#lang racket`) and the `raco exe` equivalent, and records size, zstd size, and start-up (median of 5 runs, wall time and instructions retired) in `bench/SIZES.md`. | `scripts/measure-exe` |
| QSM-1.2 | Compressed executables (option) | `--compile … --compress[=LEVEL]` and `make -C contrib/cli COMPRESS=1` save with zstd compression when `:sb-core-compression` is present, else stop with a clear message; on other hosts the flag says it is unsupported; size and start-up measured; documented in `docs/executables.md` and `docs/configuration.md`. | `make -C contrib/cli test` with a compressed-build test |
| QSM-1.3 | Spike: image layering | `docs/harness/image-layers-spike.md`: each system's share of the image (`room`, heap walk), which state each mode keeps in the image, the Racket saved core's contents, how a layer loads on demand, and a go/no-go with size targets for QSM-1.4 and QSM-1.5. A negative result is acceptable. | report |
| QSM-1.4 | Base core plus mode layers | (Only on a "go" from QSM-1.3.) The base image leaves out the Guile, libguile and Racket systems; `--guile` and `--racket` load their layer from a fasl bundle; an R7RS hello executable contains no mode layer; every suite matches the baseline; sizes and start-up meet QSM-1.3's targets. | `scripts/check.sh --full`; `scripts/measure-exe` |
| QSM-1.5 | Smaller Racket executables | A `--compile` Racket executable holds the base, the Racket layer and only the compiled linklets the program reaches, not the 477 MB preloaded core; size and start-up meet QSM-1.3's targets; tests/racket programs still pass. | `sh tests/racket/run.sh linklet`; `scripts/measure-exe` |
| QSM-1.6 | Tree-shaking behind a flag | `--compile … --tree-shake` (and `QUASISCHEME_TREE_SHAKE=1`) uses the `tree-shaker` system when it can be loaded (Quicklisp local projects), with `:keep-packages` covering every package the runtime resolves by name (`SCHEME`, `QS`, `QSX`, the mode packages); unavailable means a clear message and an unshaken build; off by default; a CLI test per mode compares shaken and unshaken output; sizes measured. | `make -C contrib/cli test` (skips when tree-shaker is absent) |
| QSM-1.7 | Stripping under a flag | `--strip=docstrings,source-forms` (tree-shaker options) and a per-mode safe set; a test shows backtraces and procedure arities still behave as documented (Racket needs arities; `docs/racket.md`); off by default. | CLI tests |
| QSM-1.8 | Start-up time | A start-up profile of the R7RS hello executable (1.34 s on 2026-11-12) in the handoff note; the largest init-time cost is removed or deferred; median start-up improves by at least 30% over QSM-1.1's measurement. | `scripts/measure-exe` |

**Gate 1 demo:** the `bench/SIZES.md` table before and after, for every
mode, with compression and layering; r7rs-benchmarks geomeans
(including `ctak` and `fibc`) within noise of the baseline; suites at the
baseline on SBCL, ECL and CCL; CI green.

### Milestone 2: Continuation speed (Track C)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-2.1 | Continuation benchmarks | `bench/cont/` adds re-entry microbenchmarks (a generator's yield; re-entry at depths 10, 100, 1,000, 10,000; `amb`) alongside `ctak` and `fibc`; a runner records instructions retired for QuasiScheme (full, escape-only, `QUASISCHEME_STACK_SITES=0`) and for Chez, Guile and Racket; the table goes in `docs/continuations.md`. | the runner |
| QSM-2.2 | Lazy rebuild over an underflow frame | Re-entry rebuilds only the innermost K frames on top of an underflow frame that rebuilds more when returned to (`docs/continuations.md` "Lazy rebuilding"); re-entry at depth 100,000 does not overflow the stack; QSM-2.1's deep re-entry gets faster; the continuation, R5RS, R6RS and R7RS suites pass; difftest agrees. | `scripts/check.sh --full` |
| QSM-2.3 | Safety across libraries | Each exported procedure's safety is recorded in the library cache and trusted for unassignable imports (`docs/continuations.md` "Safety across libraries"); `lattice`, `matrix`, `conform` and `quicksort` retire fewer instructions; suites pass. | bench subset and `scripts/check.sh --full` |
| QSM-2.4 | Frame-aware primitives | R6RS `fold-left`, `fold-right`, `find`, `filter`, `partition`, `exists`, `for-all`, `remp`, `memp` and `assp`, the sorts, `force` and `call-with-port` become frame-aware, so re-entry through them works; one test per primitive re-enters through it. | `run-continuation-tests.lisp` |
| QSM-2.5 | One dynamic environment | Winders, handlers, parameterization and marks are one captured value (O(1) to capture); suites and difftest pass; QSM-2.1 numbers recorded. May split into 2.5a/2.5b. | `scripts/check.sh --full` |
| QSM-2.6 | Let-bound locals in machines | Only variables live across a label are hoisted; others stay let-bound (quoting `next-steps.txt`: "let-bound locals instead of pre-binding them to `'qs:false` and assigning them with `SETQ`"); benchmark table shows the change; suites pass. | bench subset and `scripts/check.sh --full` |
| QSM-2.7a | Spike: stack sites on x86-64 | Report on porting the arm64 site marks (`src/sbcl-vops.lisp`, `docs/continuations.md` "Stack sites") to SBCL x86-64, the CI architecture: go/no-go with an estimate. | report |
| QSM-2.7b | Stack sites on x86-64 | (Only on a "go".) x86-64 sites with the same marks and `QUASISCHEME_STACK_SITES=0` fallback; suites pass on x86-64 in CI. | CI, `scripts/check.sh --full` |
| QSM-2.7c | The fast layer's other VOPs on x86-64 | Fixnum addition and subtraction on tagged words, self-recursion without the return-address stack and the frame pointer after a local call have x86-64 versions with the same switches, in the baseline instruction set (anything newer only behind a run-time check); `tests/run-fast-layer-tests.lisp` runs them and the continuation suite in CI; arm64's code is unchanged. | CI, `tests/run-fast-layer-tests.lisp`, `bench/workloads.py` |
| QSM-2.7d | Guile's VM: VOPs on x86-64 | `src/guile/vm-vops.lisp`'s VOPs have x86-64 versions and `vop` is the default backend there; `tests/run-guile-vops-tests.lisp` compares each with Lisp's arithmetic in CI; `tests/guile-vm/bench.sh` before and after. | CI, `tests/guile-vm/bench.sh` |
| QSM-2.8 | Cheaper portable frame pushes | A per-thread frame stack (vector plus fill pointer) replaces the special binding per site on the portable path (`docs/continuations.md` "Cheaper portable frame pushes"); faster on ECL and CCL and with `QUASISCHEME_STACK_SITES=0` on SBCL; suites pass on all three hosts. | `scripts/check.sh --full --lisp ecl` |
| QSM-2.9 | Spike: copying SBCL's control stack | Report on capturing and reinstating SBCL control-stack segments directly (arm64), within the no-CPS invariant and with the portable fallback intact; go/no-go with measurements from a prototype kept out of `main`. | report |

**Gate 2 demo:** the continuation benchmark table (QSM-2.1) before and
after, against Chez, Guile and Racket, with `ctak` and `fibc` from
r7rs-benchmarks; suites at the baseline on SBCL, ECL and CCL; CI green.

### Milestone 3: CL portability (Track P)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-3.1 | Portability inventory | `docs/portability.md`: every SBCL-specific use (1,711 `sb-` references counted on 2026-11-12) classified by subsystem and by its portable replacement, with the ratchet count from QSM-0.7. | report plus the counter |
| QSM-3.2 | Tail calls on every host | Tests of deep mutual tail recursion (10⁷ calls) in each host's compiled and interpreted code; a strategy for hosts without full TCO (a trampoline for non-self tail calls under a host feature); ECL passes. | the new tests on SBCL, ECL, CCL |
| QSM-3.3 | ECL: the full standard suites | R6RS (8902; only 1,614 were reached on 2026-10-27), reports, continuations and interop pass on ECL. May split by suite. | `scripts/check.sh --full --lisp ecl` |
| QSM-3.4 | CCL: the standard suites | R5RS, R7RS, R6RS, reports and continuations pass on CCL 1.14 (arm64 macOS) and on CCL x86-64 Linux in CI. | `scripts/check.sh --full --lisp ccl` |
| QSM-3.5 | The command on ECL and CCL | `make -C contrib/cli LISP=ecl` and `LISP=ccl` build a working `bin/quasischeme`; `contrib/cli/test.sh` passes, with mode tests that need SBCL skipped with a message. | `make -C contrib/cli test LISP=ecl` |
| QSM-3.6 | Spike: Chez, Guile and Racket modes on ECL and CCL | Report: what blocks each mode (VOPs, `sb-alien`, FFI through CFFI, threads), with go/no-go per mode and host. | report |
| QSM-3.7 | CI matrix with full suites | The ECL and CCL CI jobs run the full standard suites (after QSM-3.3 and QSM-3.4). | CI |
| QSM-3.8 | Spike: ABCL | Report: does it load, what of the image model fails (no saved images: verify), TCO. | report |
| QSM-3.9 | Spike: Clasp | Install Clasp 2.7 (or later) in the container or locally (verify how), try loading, and report. | report |
| QSM-3.10 | Remaining host-specific pieces | `disable-float-traps`, listing the environment, the standard binary ports, and the CLI's interrupts work on ECL and CCL (ROADMAP §7 "Portability"). | tests per piece |
| QSM-3.11 | Try four more Lisps | Say of Miser, Miricl, Evergreen and emacs-cl how far quasischeme loads and what passes; portable fixes are kept. | docs/portability.md |
| QSM-3.12 | Try Evergreen | The same for Evergreen, whose three Rust crates the human approved. | docs/portability.md |

**Gate 3 demo:** R5RS, R6RS, R7RS, reports and continuation suites pass
on SBCL, ECL and CCL locally and in the CI matrix; the portability
inventory's counter is below its Gate 0 value.

### Milestone 4: Guile and libguile (Track G)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-4.1 | Guile suite regressions | Quoting `todo`: "ecmascript.test crashes … sandbox.test crashes … hooks.test: 'run-hook: destructive procs' fails … coverage.test: 1 fail, 1 error". Each is fixed or explained, with cold and warm module caches (sandbox hung at `call-with-allocation-limit 0` per ROADMAP). | `OUT=… sh tests/run-guile-tests.sh hooks coverage sandbox ecmascript` |
| QSM-4.2 | libguile speed, re-measured | A benchmark of C programs calling `scm_*` functions and of LilyPond's small score, on our libguile and on real Guile in the container, with a table in `docs/libguile.md`. | container |
| QSM-4.3 | libguile tests without the container | Quoting `todo`: "libguile tests that run on any machine (no podman, no LilyPond, no real Guile)". `tests/libguile/run.sh` runs on macOS with our own headers (after QSM-4.4), and compares with recorded expected output. | `sh tests/libguile/run.sh` |
| QSM-4.4 | Our own `libguile.h` | A clean-room header written from the Guile manual (Guile's headers are LGPL; quoting `future-directions-idea.md`: "It must be written clean-room from the manual"); the existing extension tests compile against it. | container |
| QSM-4.5 | Stubs Guix's TLS needs | `scm_c_hook_add`, array handles, weak vectors (`docs/libguile.md` "What's next" item 1); guile-gnutls loads in the container. | container |
| QSM-4.6 | Spike: Guix stage 3 | Report on building `hello` through `guix-daemon` with our Guile as the client (quoting `future-directions-idea.md`: "Real builds through `guix-daemon`"). | report |
| QSM-4.7 | Spike: two Guile systems | Quoting `todo`: "`:guile` which binds directly to the C API/interface from common lisp; `:pseudoscheme/guile` which is our implementation". A report with a go/no-go. | report |
| QSM-4.8 | The Guile suite's tail | The full suite's remaining failures (exact error keys, sockets, source properties) fixed or explained per file; tally recorded. | `make test-guile` |
| QSM-4.9 | Sockets on usocket | Quoting `todo`: "Bring in usocket for networking support across schemes which expect it". Guile's socket procedures (and Chez's where they exist) on usocket; tests. | the mode's tests |

**Gate 4 demo:** the full Guile suite tally against the baseline, with no
crashes on a cold module cache; the libguile speed table; CI green on the
host matrix.

### Milestone 5: Racket ecosystem (Track R)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-5.1 | Racket's suite, re-measured | `tests/racket/run-suite.sh` run in full, with a per-file table in `docs/racket.md` against real Racket's counts. | `sh tests/racket/run-suite.sh` |
| QSM-5.2 | Spike: what stops `typed/racket` | Report on `quasischeme --racket -I typed/racket`: the first blockers, time and memory, a plan. | report |
| QSM-5.3 | `typed/racket` boots | A typed `#lang typed/racket` program runs and prints what Racket prints; cold and warm times recorded. May split. | a new program in `tests/racket/programs/` |
| QSM-5.4 | Loading packages | Packages fetched by `utils/racket/packages.sh` load through collection links; a package's module is required from a program. | a new program |
| QSM-5.5 | brag | A sample brag grammar parses its input, with output equal to Racket's. | a new program |
| QSM-5.6 | scribble | A small Scribble document renders to text, with output equal to Racket's. | a new program |
| QSM-5.7 | Spike: slideshow | Report on slideshow's dependencies (`racket/gui`, `racket/draw`): go/no-go. | report |
| QSM-5.8 | rhombus | A Rhombus hello world runs, with output equal to Racket's. | a new program |
| QSM-5.9 | Faster cold start | The cold `#lang racket/base` time (428 s with parallel load on 2026-11-12; "a minute" in `docs/racket.md`) measured alone, profiled, and reduced. | measurement |
| QSM-5.10 | Guile: `(ice-9 documentation)`, scripts from pipes | The module loads, and what needs it (`(ice-9 session)`, many of Guile's tests); `guile /dev/stdin` runs what's piped in. | contrib/cli/test.sh; Guile's test suite |

**Gate 5 demo:** `tests/racket/run.sh linklet` and the suite table
against the baseline; typed/racket, brag and scribble programs in the
program tests; CI green on the host matrix.

### Milestone 6: RnRS, SRFI and R7RS-Large (Track N)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-6.1 | SRFI 272 | SRFI 272 (Pretty Printing, final 2026-11-01) in `src/srfi/`, with its test program, listed in `-V` and `src/srfi/README.md`. | `sh tests/run-srfi-tests.sh bin/quasischeme 272` |
| QSM-6.2 | SRFI status check | A script compares `-V`'s `scheme.srfi` list with a dated snapshot of srfi.schemers.org's final list and reports what is missing. | the script |
| QSM-6.3 | R7RS-Large Red and Tangerine audit | Every library name of both editions resolves and has a smoke test; a table in `docs/libraries.md` maps each to its SRFI. | the smoke tests |
| QSM-6.4 | Real-program corpus | Akku (228/387) and snow-fort (91/130) re-run; the three biggest causes of failure fixed; numbers recorded. | `tests/run-library-corpus.lisp` |
| QSM-6.5 | More real programs | At least 10 real R7RS or R6RS programs added to `tests/programs/` with expected output taken from Chibi or Chez. Larger Chez, Guile and Racket programs measured against their own system (`docs/real-world.md`). | `make test-programs`; `bench/real-world/run.py run` |
| QSM-6.6 | R7RS-Large Foundations tracking | `docs/r7rs-large.md`: the fascicles published so far, what each requires, and gaps. | report |
| QSM-6.7 | Resumption code compiled when first resumed | With full continuations a procedure's resuming version (`compile-lifted`, `src/continuations.lisp`) is compiled the first time a continuation holding it is resumed, not as its file loads. Minlog's load goes from 65.9 s to 22.7 (10.6 with `--continuations=escape`; QSM-6.8 goes on); the continuation tests pass. | `tests/run-continuation-tests.lisp`; `bench/real-world/run.py run minlog` |
| QSM-6.8 | An evaluator for code that runs once | A top-level procedure is compiled when it's first called (`pending-procedure`, `src/core.lisp`), and constants are assigned without compiling. Nanopass's tests take 20.2 s, from 58.2 before QSM-6.7, miniKanren's 7.9, from 16.4, and Minlog's load 10.1, from 65.9 (5.4 with `--continuations=escape`); no benchmark slows. | `bench/real-world/run.py run nanopass minikanren minlog` |
| QSM-6.9 | Compiled code of files Chez programs `load` is kept | The machine code of a file `load`ed from source in Chez mode is kept, found by the core forms the file is expanded to; what changed is compiled again. Minlog takes 2.2 s from the second run on, from 10.8 (Chez 2.4). Libraries with `define-property`, or with a constant `(void)`, are kept like others, so Nanopass's tests take 2.9 s from the second run on, from 58.2. | `contrib/cli/test.sh`; `run.py run minlog` |
| QSM-6.10 | Racket's collections come compiled | An installation holds the compiled code of `racket`, `typed/racket` and `math/base`, so that a program's first run compiles only itself. | `bench/real-world/run.py run racket-chess` |
| QSM-6.11 | Typed Racket's checker faster | Profile the compiling of `math/base` (Racket: 24 s; here 22 min) and fix its three largest costs. | `bench/real-world/run.py run pie` |
| QSM-6.12 | Every NaN `eqv?` to every other | `(eqv? (/ 0. 0.) +nan.0)` is `#t`, as in Guile and Racket; also in `equal?`, `memv`, `case` and hash tables. | `tests/run-library-tests.lisp`; `tests/racket/programs/nan-eqv.rkt` |
| QSM-6.13 | A library's first compilation, cheaper | `compile-file` is given the library's code from memory, and debug information isn't compressed. Nanopass and its tests: 46 s into an empty cache, from 53. The half asked for would need less code: its largest library is 23 MB of Lisp. | `bench/real-world/run.py run nanopass`, with an empty cache |
| QSM-6.14 | Guile 3.0.9's srfi-1, and `simplex`'s slowdown | `(srfi srfi-1)`'s C half (`length+`, `concatenate`, `count` ...) is there for Guile 3.0.9 and before; `simplex` in Guile mode takes what it did before QSM-0.48. | `contrib/cli/test.sh`; `bench/r7rs-benchmarks` |
| QSM-6.15 | Compiled code of whole programs is kept | A second run of an unchanged R7RS or R6RS program takes the compiled code of the first, as Chez mode's loaded files do (QSM-6.9). | `contrib/cli/test.sh`; `dynamic` starts in under 0.5 s the second time |
| QSM-6.16 | Files with any name | A file whose name has `*`, `?`, `[` or a backslash in it can be made, read, loaded, run and deleted in every mode, and asking whether a file exists is one system call. | `contrib/cli/test.sh` |
| QSM-6.17 | Racket: a failed check names its procedure | `(car x)` of an empty list raises "car: contract violation...", as rackunit's `check-exn` patterns expect, not "contract violation...". Left for later: `(vector-ref v 5)`'s "index is out of range" names none in any mode; a literal vector can't be changed in Racket | none |
| QSM-6.18 | `case-lambda` without a rest list | A `case-lambda`, `lambda*` or generic function whose clauses' arguments are positional is entered with its arguments in registers and tests their number, instead of making and walking a list of them (docs/core-language.md, `case-lambda`). GOOPS's dispatchers are such; a method call takes 48 ns, Guile's 17. `procedure-arity-mask` and the inspector then know its clauses (now -1), and it keeps its name when printed. | `bench/real-world/run.py run guile-png` |
| QSM-6.19 | Compiled Racket code loads faster | With everything kept, a Racket program loaded for one to six seconds, five to eight times Racket's own; half of that was reading again, at each start, the linklets that quote a gensym, for which a `.zo` had no key. `docs/real-world.md`'s load column is under four times Racket's. Left for later: one file for each module's linklets. | `bench/real-world/run.py run racket-chess pie` |
| QSM-6.20 | Racket: big modules and keyword calls compiled as small ones | A linklet of over 10,000 conses, compiled form by form, uses its variables and struct operations in line; `(variable-reference-constant? (#%variable-reference f))` is settled as it's compiled, so that a call with keywords calls the procedure; a variable used before its definition is an error that names it. | tests/racket/programs: keyword-calls, before-definition |
| QSM-6.21 | Guile's `compile-file`, natively | `(compile-file f #:to 'bytecode)` and `guild compile` write a file that `load-compiled` loads as native code, for any language that compiles to Tree-IL, without running Guile's compiler back end. Lokke needs it. | Lokke's `run -e '(+ 1 2)'` |
| QSM-6.22 | Chez: exact zeros, `copy-environment` | `(* 0 2.5)`, `(/ 0 2.5)`, `(expt 1 3/2)` and `(expt 9/4 1/2)` are exact, as Chez's; `(interaction-environment env)` and `copy-environment` work. | chez-scmutils's transcripts; chez-stats's tests |
| QSM-6.23 | Racket: marks and module prompts when a continuation is entered again | after `(parameterize ([p 1]) (call/cc save) ...)` is entered again and left, `(p)` is its outer value (now it stays 1: the marks are bound around all the rebuilt frames, src/racket/native/more.lisp, not by a frame of `with-continuation-mark`'s own, `call-with-mark` in src/chez/host.lisp); each expression in a module's body has a prompt of its own, so entering a continuation of an earlier one doesn't run those between again (`use-prompt`, ignored in src/racket/linklet/api.lisp); a `with-handlers` costs what it does now | none |
| QSM-6.24 | Chez: `pretty-print` breaks lines | `pretty-print` lays a datum out as Chez's does: `pretty-line-length`, `pretty-one-line-limit`, `pretty-initial-indent`, `pretty-standard-indent`, `pretty-maximum-lines` and `pretty-format`'s formats (`let`'s bindings and `cond`'s clauses in brackets); now it writes one line (src/chez/). The compilers in bench/real-world print their passes with it. | Chez's mats for `pretty-print`; chez-scmutils's transcripts |
| QSM-6.25 | `list-ref` and `list-tail` past a list's end are errors | `(list-ref '(1 2) 2)`, `(list-ref '(1 2) 5)` and `(list-tail '(1 2) 3)` raise, in every mode, as R6RS, R7RS's systems, Chez and Guile have it; now they return `()`, being Lisp's `nth` and `nthcdr` (src/builtin.scm). A list walked by index costs no more than it does now. | tests for each mode; the suites' times |
| QSM-6.26 | Chez: conditions carry their continuation, and the inspector walks it | an error of a primitive or of `error` is `continuation-condition?`, and `(inspect/object (condition-continuation c))` has `type`, `link`, `length`, `ref`, `code` and `source-path`, so that a debugger written in Scheme shows a backtrace. r7rs-swank's needs it. | r7rs-swank's session, `(car 5)` in it (bench/real-world) |
| QSM-6.27 | Racket: primitives' error messages, word for word | the message names the primitive and its contract as Racket's does, for a list of calls with wrong arguments: now `vector-ref`'s range error, `symbol->string`, `substring`, `apply`, `caar`, `max`, `quotient` by 0 and others have the host's name or words, or none; "argument position" is left out; a procedure without a name isn't called by its file and line. | tests/racket/programs: a file of such calls, `expected` made by Racket |
| QSM-6.28 | A frame of 13 or more saved values doesn't compile | the VOPs `qs-stack-copy-13` and up take all their values in registers, of which there are 12 ("unable to pack a Load-TN"): the linklet falls back to a slower way. Values past the eighth or so could be read from the stack. Rhombus's tests have a dozen such procedures. | Rhombus's class test compiles with no "SBCL failing to compile" |
| QSM-6.29 | A machine with over 2,047 jump table entries is compiled, in vain, at every start | `COMPILE-LIFTED` compiles a big body's resuming version when it's needed, and neither try works: SBCL keeps the entries of a code object's jump tables in 11 bits (`N-ENTRIES` 4,341, a type error), so after 21 s and 9 s the body is interpreted, and all of it again at the next start, as what `FORCE-MACHINE` compiles isn't kept. A try with `(sb-c:jump-table 0)`, and keeping forced machines beside the fasl | `racket/snip` (class contracts of 100 methods) loads in under a second from the second start on; it takes 40 s, and with it DSSL2 and whatever draws |
| QSM-6.30 | An assignment to a boxed variable gives back its box | `BOX-ASSIGNED` (src/continuations.lisp) makes `(set! x v)` a `RPLACA`, whose value is the cons: `(display (set! x 3))` shows `(3)` in Chez mode where Chez shows `#<void>`. Racket mode follows it with a `#<void>` of its own (`:SET!` in linklet/compiler.lisp) | the value is the unspecified one in every mode, and Racket mode's extra form goes |
| QSM-6.31 | Racket's `equal-always?` hash tables as a kind of their own | `make-hashalw` and the like (src/racket/native/hash.lisp) make `equal?` tables: `hash-equal-always?` is always `#f`, `hash-equal?` `#t`, and mutable keys are compared by what they hold. Rhombus's maps are of that kind: a map prints as `Map.by(is_now){}` for `{}` | a fourth kind (`equal-always?` and its hash code are there, handlers.lisp), kept by copies, `hash-map/copy`, printing and `.zo` files; Rhombus's `map.rhm` passes |

**Gate 6 demo:** SRFI 272's test passes, the audit table is complete,
corpus numbers are against the baseline; CI green on the host matrix.

### Milestone 7: Chez (Track Z)

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-7.1 | The `hash` mats regression | Bisect `hash` (982 pass on 2026-10-25, 940 on 2026-11-12) and fix it, or show that the counting changed. | `sh tests/run-chez-mats.sh hash` |
| QSM-7.2 | Spike: Chez internals | Report only, no code: what representing `$` primitives, the inspector and `compile-file` object code would need, and a go/no-go. | report |
| QSM-7.3 | The full mats and `5_2` | A full mats run recorded; why `5_2` does not finish. | `make test-chez` |

**Gate 7 demo:** the full mats tally against the baseline; the spike
report; CI green on the host matrix.

### Milestone 8: Cross-cutting work and spikes

| ID | Title | Deliverable / acceptance | Test |
|---|---|---|---|
| QSM-8.1 | Optimize level 3 | `--optimize-level=3` (and the importable declaration) compiles with `(speed 3) (safety 0)` as Chez's level 3 (`docs/optimizations.md` idea 1), quoting `future-directions-idea.md`: "Chez's optimize level 3 would map to a `(safety 0)` mode."; benchmarks recorded; level-3 programs that are correct give the same results. | difftest with a level-3 configuration |
| QSM-8.2 | Move `contrib/racket-linklets` | Quoting `future-directions-idea.md`: "the existing `contrib/racket-linklets` work would move to something like `src/racket/` with tests under `tests/`". Also confirms the "nanopass test" mentioned there is gone or converted. | its tests |
| QSM-8.3 | Spike: a Scheme-to-C backend | Quoting `ideas.md`: "Allow for compiling scheme into C (using current frontend; ie will be a new emit for our core scheme)". A report from the QSM-0.10 core language: go/no-go. | report |
| QSM-8.4 | Spike: schemify as a differential test | Quoting `todo`: "test and see how if the emitted code from schemify will run here", and `future-directions-idea.md`: "Keep schemify for cross-checking". A report and, on a go, a difftest configuration. | report |
| QSM-8.5 | Spike: a linklet interpreter in Chez Scheme | Quoting `todo`: "there should be an interpreter for linklets in the source tree written in chez-scheme". A report with a go/no-go. | report |
| QSM-8.6 | `qsc` and `qs` command names | Quoting `todo`: "maybe `qsc` is the compiler (to common lisp) with qs as the repl/interactive?". Links built by `contrib/cli/Makefile`, behavior by name, CLI tests. | `make -C contrib/cli test` |
| QSM-8.7 | Named primitives and `defknown` | Quoting `next-steps.txt`: "the named-primitive, `defknown` and arm64 VOP layers for run-time speed". Benchmark table. | bench subset |
| QSM-8.8 | Verify: fewer `ps:truep` tests | Determine whether boolean-returning procedures still go through `ps:truep` (`future-directions-idea.md` §4 item 5); if so, implement; else record "done". | bench subset |

**Gate 8 demo:** the level-3 benchmark table; the spike reports; suites at
the baseline on SBCL, ECL and CCL; CI green.

## 9. Risk register

| Risk | Likelihood | Impact | Mitigation |
|---|---|---|---|
| CI stays red because SBCL internals move between releases | High | High | QSM-0.1 adds a version check with a clear message; the setup action pins version and checksum |
| Gate numbers are noisy (wall times vary 30% on this machine; ROADMAP §1) | High | Medium | Measure instructions retired (`/usr/bin/time -l`) alongside time; record the machine |
| Image layering breaks a mode's saved state | Medium | High | QSM-1.3 spike first, with a go/no-go; every suite on every mode before merge |
| Tree-shaking drops names the runtime finds at run time (the `SCHEME` package, `intern`) | High | Medium | Off by default; keep-packages; a shaken-versus-unshaken test per mode |
| Portability work slows SBCL (portable code paths) | Medium | Medium | Host-specific fast paths stay under features; benchmark tables at each gate |
| ECL's slow compiles make gate runs long | High | Low | `--quick` per ticket on SBCL only; ECL and CCL at gates |
| Continuation changes break re-entry in rare paths | Medium | High | difftest configurations, re-entry tests per primitive, full suites with both continuation modes |
| typed/racket needs far more of Racket than the natives provide | High | Medium | QSM-5.2 spike before work; package tickets ordered by size |
| Cold Racket cache takes minutes, so Racket tickets are slow | High | Medium | Keep a warm cache per worktree; QSM-5.9 |
| The tree-shaker library is unpublished, so CI cannot load it | High | Low | QSM-1.6 skips cleanly; §10 item 4 |
| Container-dependent tests (libguile, LilyPond, Guix) cannot run on CI | Medium | Medium | Skip with message; run at gates locally with podman |

## 10. Open decisions (human)

1. **Version numbers.** What does `version.sexp` (`"3.0"`) mean? Nothing
   reads it, and `src/version.scm` says 1.0. `todo` also says "change version
   to 1.0 when … guile and chez are complete & all srfi's are implemented".
   When does the version change next?
2. **`tmp/hawk/`.** It is a clone of github.com/djwatson/hawk, a C tracing
   JIT. Is it reference material for the C-backend spike (QSM-8.3) or for
   the Guile JIT, or can it go?
3. **Git leftovers.** These are left to you:
   - the stash `stash@{0}` ("WIP on main: abfc764 …");
   - the prunable worktrees under the old `pseudoscheme` path and an old scratchpad (`git worktree prune`);
   - the branches `worktree-agent-aa6a4caca0a6696f1` and `2.13-asdf`.
4. **`tree-shaker`.** Should it be published, or made portable across
   Lisps, or both? Until it is published, QSM-1.6 loads it from Quicklisp's
   local projects and skips when it is absent, so CI does not exercise it.
5. **Gate meaning for ECL and CCL before GATE-3.** Confirm the
   interpretation in §2: before Gate 3, "no regression from each host's
   recorded baseline"; from Gate 3, full suites.
6. **`ROADMAP.md` sections 1, 2, 4 and 5** (speed, library cache, Lisp
   bridge, real-world libraries) are not ticketed. Should a reviewer turn
   them into milestones later?
7. **Other Common Lisps** named in `todo` (dotcl, "claminga", LCL,
   evergreen): in scope for spikes, or out?
8. **Filing upstream.** QSM-0.13 prepares the SBCL bug report; you file it
   (an outward action).
9. **Reference machine** for gate numbers: this Apple M-series Mac, with
   instructions retired as the primary measure. Confirm.
10. **A shared installed runtime** (Racket's SharedCollects model) as a
    later size step after QSM-1.5: yes or no?

## 11. Context for agents

- **Read before coding:** AGENTS.md, this roadmap's §2, §3, §5 and the
  North-star hooks, then the mode document for the area you touch.
- **Rebuild after changes.** `bin/quasischeme` is a saved image; it does
  not see source changes until rebuilt (`make -C contrib/cli`).
- **Hermetic runs.** Redirect `XDG_CACHE_HOME`, `TMPDIR` and the
  QuasiScheme cache variables (AGENTS.md §7). Cap every run.
- **Verify-first.** "Verify" facts in this roadmap are owned by the first
  ticket that touches them. That ticket checks the fact at its source and
  records the result in its handoff note.
- **Generated files** are regenerated with their tools, never edited
  (§3.5).
- **Tests that need a missing tool or the container** skip with a message.
- **Notes are history.** The untracked notes (§3.9) are never edited,
  moved or committed. Cite them by path.
- **Gate evidence** is per-mode suite tallies against the baseline, green
  CI on the host matrix, and benchmark tables. Transcripts and fuzz
  reports belong in ticket notes.
