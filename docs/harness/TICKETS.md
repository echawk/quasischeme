# Ticket board

The live status of every ticket. Full specs are in [`roadmap.md`](roadmap.md) §8.

**Status values:** `todo` · `in-progress` · `review` · `changes-requested` · `done` · `blocked`

**Who edits what:**
- Builders change only their own ticket's row: `todo → in-progress → review`, or
  `blocked`.
- Reviewers set `done` or `changes-requested`, and update `GATE-N` rows.
- A ticket is **eligible** when its status is `todo` and every ticket it depends on is
  `done`. Builders take the lowest-numbered eligible ticket unless told otherwise.

**Tracks.** After GATE-0, Track S (Milestone 1), Track C (Milestone 2) and
Track P (Milestone 3) are independent; run one builder per track ("start
track S"). After GATE-1, GATE-2 and GATE-3: Track G (4), Track R (5),
Track N (6) and Track Z (7). Milestone 8 comes last.

**Setup notes.**
- The harness files (AGENTS.md, CLAUDE.md, `docs/harness/`, `notes/`, the
  skills in `.claude/skills/`) already exist. Tickets extend them and never
  recreate them. README.md and `.gitignore` already existed and were appended to.
- Baseline (2026-11-12, SBCL 2.6.10 arm64): every `tests/run-*-tests.lisp`
  runner passes (roadmap §3.2). CI has been red since 2026-10-26 (QSM-0.1).
  The installed `bin/quasischeme` is stale and cannot find `src/srfi/` after
  the repository moved. Rebuild with `make -C contrib/cli` before using it
  (QSM-0.2).
- There are no submodules. The nested clones in `tmp/hawk` and
  `build/external/` are ignored.
- The untracked notes at the repository root are read-only history
  (roadmap §3.9).

## Milestone 0 — Baseline and hygiene

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-0.1 | Fix CI: SBCL 2.6.10 | — | done | Linux fallback verified with the pinned archive. Hosted CI rerun pending |
| QSM-0.2 | Relocatable install and stale-binary check | — | done | Merged; 61 CLI tests passed including the standalone Racket case |
| QSM-0.3 | Portable process-group cap and `scripts/check.sh` | — | done | Merged; 11 harness tests and the SBCL quick check passed |
| QSM-0.4 | Record the baseline | QSM-0.2, QSM-0.3 | todo | Long runs; use `scripts/cap`. Corrects stale doc numbers |
| QSM-0.5 | Crash-safe Racket and library caches | — | done | Merged; independent cold reruns and cache recovery verified |
| QSM-0.6 | Repository hygiene | QSM-0.3 | done | 13 harness tests and independent SBCL quick check passed |
| QSM-0.7 | ECL loads again, with a guard | QSM-0.3, QSM-0.7a | done | Interop, what was left, passes since QSM-3.1 |
| QSM-0.7a | ECL report suites and SBCL-reference guard | QSM-0.3 | done | ECL R5RS 189/189, R7RS 978/978 and the SBCL reference check are verified. |
| QSM-0.8 | CI host matrix (smoke) | QSM-0.1, QSM-0.7 | todo | Verify 40ants/setup-lisp or install ECL and CCL directly |
| QSM-0.9 | Pipeline and IR document | — | done | Compiler trace and source references verified. |
| QSM-0.10 | Core-language specification and validator | QSM-0.9 | done | Merged; 223 validator tests. Guile and Racket checked without their installations |
| QSM-0.11 | Ratchet counters: warnings, lint, coverage | QSM-0.3 | in-progress | Merged in part: warning count and `sb-cover` report. sblint and Mallet not tried: installing them needs approval |
| QSM-0.12 | Differential and generative testing | QSM-0.3 | done | O0 and O2 checked with upstream oracles. Fixed Chez run in CI. |
| QSM-0.13 | SBCL arm64 CLOSURE-INIT: prepare the upstream report | — | todo | Can start at once. Copy, never move, the note in `tmp/`. The human files it |
| QSM-0.14 | Portable runtime load on installed hosts | — | done | Merged; four-host smoke passed |
| QSM-0.15 | Verify the public report APIs on installed Lisp hosts | QSM-0.14 | done | SBCL, ECL and ABCL passed. CCL compiler limitation recorded. |
| QSM-0.16 | Linux: saving an executable never finishes | QSM-0.1 | done | Merged; CLI 54/54 on x86-64 Linux. This is what used up CI's 60 minutes |
| QSM-0.17 | A program's variable that starts as `#f` | QSM-0.10 | done | Merged; `(let ((x #f)) (display x) (set! x 1) x)` raised an error at every optimizer level |
| QSM-0.18 | Tail calls and continuation marks on x86-64 | QSM-0.1 | done | Merged; a 10-million-turn `for` loop ran out of stack. Marks were wrong on x86-64 only |
| QSM-0.19 | Inline flonum, fixnum, bitwise and struct operations | QSM-0.18 | done | Merged; Racket's `nbody-flvector` from 21.5 s to 0.3 s. Struct operations across modules are still calls |
| QSM-0.20 | SBCL 2.6.10's compile time, and small Linux faults | QSM-0.1 | done | Merged; the compiler patches did nothing on 2.6.10. `takr2.rkt` compiles |
| QSM-0.21 | Racket mode timed against Racket CS | QSM-0.19 | done | Merged; 110 programs, `bench/workloads.py`. The clock moved only every 4 ms on Linux |
| QSM-0.22 | Racket mode's largest gaps to Racket CS | QSM-0.21 | done | Merged; figures in `notes/QSM-0.22.md`. Next: stack sites on x86-64 (QSM-2.7a) |
| QSM-0.23 | Racket mode's largest gaps, again: closures and arithmetic values | QSM-2.7b | done | Merged; `notes/QSM-0.23.md`. Fixes a lost frame (a wrong answer) with stack sites |
| QSM-0.24 | Compare with Chez, on more suites | QSM-0.23 | done | Merged; `bench/RESULTS.md`. 1.14 times Chez's time on r7rs-benchmarks |
| QSM-0.25 | Smaller heap and stack | QSM-0.24 | done | Merged; `docs/memory.md`. No leak: SBCL's compiler on big components. Tests run in 1 GB, not 4 |
| QSM-0.26 | Library bodies that grow | QSM-0.25 | done | Merged. CI's run of the SRFI libraries needed over 1 GB for SRFI 226's body, one function |
| QSM-0.27 | Cheaper continuations | QSM-0.26 | done | Merged. Asked for by the human on 2026-12-23. `ctak` and `fibc` were 5.4 and 3.8 times Chez's time, now 0.24 and 0.52 |
| QSM-0.28 | The programs furthest behind Chez | QSM-0.27 | done | Merged. Programs that can't capture have no sites; `set!` of globals, `equal?`, `symbol->string` |
| QSM-0.29 | A frame pointer lost above a list's head | QSM-0.28 | done | Merged. The fast layer: `loop collect` and `mapcar` around a self-call, in Lisp compiled at run time, corrupted memory |
| QSM-0.30 | Number types | QSM-0.28 | done | Merged. Fixnum versions of loops; the flonum versions' test. `sum` 3 times faster, `sumfp` 7, `fib` 1.4 |
| QSM-0.31 | Inlining across libraries | QSM-0.30 | done | Merged. Small procedures, constants and R6RS record operations. Library and record test 4 times faster, 1.3 times Chez's time |
| QSM-0.32 | Specialize on procedure arguments | QSM-0.31 | done | src/cpspecialize.lisp: `integ` 20 times faster, `sieve` 20%, `matrix` 17%; `cpstak` can't gain by it |
| QSM-0.33 | Deep recursion | — | done | Brought back by the human on 2026-12-24 |
| QSM-0.34 | Pairs, vectors and records on the stack | QSM-0.32 | todo | |
| QSM-0.35 | Cheaper allocation | — | todo | |
| QSM-0.36 | Inline by the size after optimizing | QSM-0.32 | done | Tried, left out: notes/QSM-0.36.md |
| QSM-0.37 | Unboxed complex numbers | QSM-0.42 | done | |
| QSM-0.38 | Reading numbers from ports | — | done | With QSM-0.45; more was tried and left out: notes/QSM-0.47.md |
| QSM-0.39 | Common subexpressions | — | done | Tried by hand, left out: notes/QSM-0.47.md |
| QSM-0.40 | Loop-invariant motion | — | done | Tried by hand, left out: notes/QSM-0.47.md |
| QSM-0.41 | Compare with Hawk | QSM-0.24 | done | |
| QSM-0.42 | Flonum copies of procedures | QSM-0.30 | done | From QSM-0.41 |
| QSM-0.43 | Vectors of flonums, unboxed | — | done | From QSM-0.41. src/cpunpack.lisp: loops work on unboxed copies; `fft` takes 0.23 s, from 0.62 |
| QSM-0.44 | String operations | — | done | From QSM-0.41 |
| QSM-0.45 | Port operations | — | done | From QSM-0.41 |
| QSM-0.46 | Guile mode's arithmetic through the optimizer | QSM-0.42 | done | Its own `-` and comparisons hid the types |
| QSM-0.47 | Integer ranges, and cheaper vectors of numbers | QSM-0.42 | done | From docs/flonum-vectors.md |
| QSM-0.48 | The optimizer knows R6RS's primitives in every mode | QSM-0.42 | done | It knew only R7RS's |
| QSM-0.49 | Slow calls found by profiling every benchmark | QSM-0.48 | done | `puzzle` takes 0.62 of its time, `parsing` 0.68, the 57 r7rs-benchmarks 0.95 on average |
| QSM-0.52 | Allocation in Racket mode: memory kept between collections | QSM-0.23 | done | Racket mode: `deriv` takes 0.70 of its time, `gcbench` 0.68, `cps-fib` 0.77 |
| QSM-0.53 | Compact strings | QSM-0.44 | done | `string` takes 0.23 of its time in R7RS and Guile mode, `bv2string` 0.76 and 0.86, Racket mode's `string-grow` 0.32 |
| QSM-0.54 | Guardians with many objects, and while others collect | QSM-0.51 | done | A search with 4000 objects takes 0.25 s, from 15; CI's hang |
| QSM-0.55 | Reading, characters, strings and flonums in Guile mode; symbols' names | QSM-0.53, QSM-0.50 | done | `sum1` takes 0.08 of its time in Guile mode, `read1` 0.09, `fibfp` 0.26, `mbrotZ` 0.26, `cat` 0.44, `puzzle` 0.58; `browse` 0.7 in R7RS mode |
| QSM-0.56 | Procedures that calls return, inlined | QSM-0.55 | done | `transducers` takes 0.81 of its time in Racket mode, 0.67 as an R7RS program; the 57 r7rs-benchmarks compile as before |
| GATE-0 | Milestone 0 gate | QSM-0.1–QSM-0.31 | todo | Needs the human's push for CI evidence |

## Milestone 1 — Size and start-up (Track S)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-1.1 | Size and start-up measurement | GATE-0 | todo | |
| QSM-1.2 | Compressed executables (option) | QSM-1.1 | todo | `:sb-core-compression` |
| QSM-1.3 | Spike: image layering | QSM-1.1 | todo | A negative result is acceptable |
| QSM-1.4 | Base core plus mode layers | QSM-1.3 | todo | Only on a "go" from QSM-1.3 |
| QSM-1.5 | Smaller Racket executables | QSM-1.4 | todo | |
| QSM-1.6 | Tree-shaking behind a flag | QSM-1.1 | todo | Off by default; skips when `tree-shaker` is absent (open decision 4) |
| QSM-1.7 | Stripping under a flag | QSM-1.6 | todo | Off by default; Racket needs arities |
| QSM-1.8 | Start-up time | QSM-1.1 | todo | |
| GATE-1 | Milestone 1 gate | QSM-1.1–QSM-1.8 | todo | |

## Milestone 2 — Continuation speed (Track C)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-2.1 | Continuation benchmarks | GATE-0 | todo | |
| QSM-2.2 | Lazy rebuild over an underflow frame | QSM-2.1 | todo | Invariant: no CPS |
| QSM-2.3 | Safety across libraries | QSM-2.1 | todo | |
| QSM-2.4 | Frame-aware primitives | QSM-2.1 | todo | |
| QSM-2.5 | One dynamic environment | QSM-2.2 | todo | May split into 2.5a/2.5b |
| QSM-2.6 | Let-bound locals in machines | QSM-2.1 | todo | Quotes `next-steps.txt` |
| QSM-2.7a | Spike: stack sites on x86-64 | GATE-0 | done | Go. The human put it next on 2026-12-23, ahead of GATE-0; the report is the design in `notes/QSM-2.7b.md` |
| QSM-2.7b | Stack sites on x86-64 | QSM-2.7a | done | Merged; figures in `notes/QSM-2.7b.md`. A call's mark is a NOP after it |
| QSM-2.7c | The fast layer's other VOPs on x86-64 | QSM-2.7b | done | Merged; fixnum `+` and `-`, self-recursion, the frame pointer. `ack` takes half the time |
| QSM-2.7d | Guile's VM: VOPs on x86-64 | QSM-2.7a | done | Merged; `vop` is the default backend there too, 3 to 4 times as fast as `jit` |
| QSM-2.8 | Cheaper portable frame pushes | QSM-2.1 | todo | Measure on ECL as well |
| QSM-2.9 | Spike: copying SBCL's control stack | QSM-2.1 | todo | Prototype stays off `main` |
| GATE-2 | Milestone 2 gate | QSM-2.1–QSM-2.9 | todo | |

## Milestone 3 — CL portability (Track P)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-3.1 | Portability inventory | GATE-0 | done | `ticket/QSM-3.1-portability`; docs/portability.md |
| QSM-3.2 | Tail calls on every host | QSM-3.1 | done | ECL and ABCL empty the stack every 400 such calls, through a capture: tail calls and recursion of any length; docs/portability.md |
| QSM-3.3 | ECL: the full standard suites | QSM-3.1 | done | With QSM-3.1: all pass on 26.5.5 |
| QSM-3.4 | CCL: the standard suites | QSM-3.1 | done | With QSM-3.1: all pass on 1.13 x86-64. 1.14 on ARM64 untested since 2026-12-02 |
| QSM-3.5 | The command on ECL and CCL | QSM-3.3, QSM-3.4 | todo | |
| QSM-3.6 | Spike: Chez, Guile and Racket modes on ECL and CCL | QSM-3.3, QSM-3.4 | todo | |
| QSM-3.7 | CI matrix with full suites | QSM-3.3, QSM-3.4 | todo | |
| QSM-3.8 | Spike: ABCL | QSM-3.1 | done | With QSM-3.1: docs/portability.md has the results |
| QSM-3.9 | Spike: Clasp | QSM-3.1 | todo | Skipped for now by the human's word of 2026-12-24: LLVM and some seventy projects to install |
| QSM-3.10 | Remaining host-specific pieces | QSM-3.1 | todo | |
| QSM-3.11 | Try four more Lisps | QSM-3.1 | done | Miser, Miricl and emacs-cl run it: docs/portability.md. Evergreen: QSM-3.12 |
| QSM-3.12 | Try Evergreen | QSM-3.11 | done | Runs, with its own `loop` mended: docs/portability.md. The human's yes to its three crates, 2026-12-24 |
| QSM-3.13 | ABCL: the suites again, and what fails | QSM-3.8, QSM-3.2 | todo | The human's, for later (2026-12-27: not worth more time now). It loads again since QSM-3.2, and 3,000,000 tail calls finish in an 8 MB stack; the suites were last run in full before QSM-3.2 (docs/portability.md); the continuation suite was stopped after 40 minutes with no result |
| GATE-3 | Milestone 3 gate | QSM-3.1–QSM-3.10 | todo | From this gate on, full suites on ECL and CCL |

## Milestone 4 — Guile and libguile (Track G)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-4.1 | Guile suite regressions | GATE-1, GATE-2, GATE-3 | todo | Quotes `todo` |
| QSM-4.2 | libguile speed, re-measured | GATE-1, GATE-2, GATE-3 | todo | Needs podman |
| QSM-4.3 | libguile tests without the container | QSM-4.4 | todo | Quotes `todo` |
| QSM-4.4 | Our own `libguile.h` | GATE-1, GATE-2, GATE-3 | todo | Clean-room from the manual; LGPL headers must not be copied |
| QSM-4.5 | Stubs Guix's TLS needs | GATE-1, GATE-2, GATE-3 | todo | Needs podman |
| QSM-4.6 | Spike: Guix stage 3 | GATE-1, GATE-2, GATE-3 | todo | Needs podman |
| QSM-4.7 | Spike: two Guile systems | GATE-1, GATE-2, GATE-3 | todo | Quotes `todo` |
| QSM-4.8 | The Guile suite's tail | QSM-4.1 | todo | |
| QSM-4.9 | Sockets on usocket | GATE-1, GATE-2, GATE-3 | todo | Quotes `todo` |
| GATE-4 | Milestone 4 gate | QSM-4.1–QSM-4.9 | todo | |

## Milestone 5 — Racket ecosystem (Track R)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-5.1 | Racket's suite, re-measured | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-5.2 | Spike: what stops `typed/racket` | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-5.3 | `typed/racket` boots | QSM-5.2 | todo | May split |
| QSM-5.4 | Loading packages | GATE-1, GATE-2, GATE-3 | todo | `utils/racket/packages.sh` |
| QSM-5.5 | brag | QSM-5.4 | todo | |
| QSM-5.6 | scribble | QSM-5.4 | todo | |
| QSM-5.7 | Spike: slideshow | QSM-5.4 | todo | GUI dependencies |
| QSM-5.8 | rhombus | QSM-5.4 | todo | |
| QSM-5.9 | Faster cold start | GATE-1, GATE-2, GATE-3 | todo | |
| GATE-5 | Milestone 5 gate | QSM-5.1–QSM-5.9 | todo | |

## Milestone 6 — RnRS, SRFI and R7RS-Large (Track N)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-6.1 | SRFI 272 | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-6.2 | SRFI status check | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-6.3 | R7RS-Large Red and Tangerine audit | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-6.4 | Real-program corpus | GATE-1, GATE-2, GATE-3 | todo | Needs Akku and snow trees |
| QSM-6.5 | More real programs | GATE-1, GATE-2, GATE-3 | in progress | First batch measured: `docs/real-world.md`, `bench/real-world/` |
| QSM-6.6 | R7RS-Large Foundations tracking | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-6.7 | Resumption code compiled when first resumed | | done | Found by QSM-6.5 |
| QSM-6.8 | An evaluator for code that runs once | | done | Found by QSM-6.5 |
| QSM-6.9 | Compiled code of files Chez programs `load` is kept | | done | Found by QSM-6.5 |
| QSM-6.10 | Racket's collections come compiled | Claude | in-progress | `utils/racket/compile.sh` compiles them ahead; not yet part of an installation |
| QSM-6.11 | Typed Racket's checker faster | | todo | Found by QSM-6.5 |
| QSM-6.12 | Every NaN `eqv?` to every other | | done | Found by QSM-6.5 |
| QSM-6.13 | A library's first compilation, cheaper | | done | Found by QSM-6.9 |
| QSM-6.14 | Guile 3.0.9's srfi-1, and `simplex`'s slowdown | | done | Found by QSM-0.41 |
| QSM-6.15 | Compiled code of whole programs is kept | | done | Found by QSM-6.9. `dynamic` takes 2.9 s in all from its second run on, from 4.8 |
| QSM-6.16 | Files with any name | | done | Found by QSM-0.49. A `*`, `?` or `[` in a name was Lisp's wildcard |
| QSM-6.17 | Racket: a failed check names its procedure | Claude | done | Found by QSM-6.5; an index out of range still names none |
| QSM-6.18 | `case-lambda` without a rest list | | todo | Found by QSM-6.5 |
| QSM-6.19 | Compiled Racket code loads faster | Claude | done | Found by QSM-6.5; a .zo kept no key for linklets that quote a gensym |
| QSM-6.20 | Racket: big modules and keyword calls compiled as small ones | Claude | done | Found by QSM-6.5 |
| QSM-6.21 | Guile's `compile-file`, natively | | todo | Found by QSM-6.5 |
| QSM-6.22 | Chez: exact zeros, `copy-environment` | | todo | Found by QSM-6.5. Empty pattern tails, and seven more faults scmutils found, are fixed |
| QSM-6.23 | Racket: marks and module prompts when a continuation is entered again | | todo | Found by QSM-6.5 |
| QSM-6.24 | Chez: `pretty-print` breaks lines | Claude | done | Found by QSM-6.5. Chez's own, src/chez/pretty.scm |
| QSM-6.25 | `list-ref` and `list-tail` past a list's end are errors | | todo | Found by QSM-6.5 |
| QSM-6.26 | Chez: conditions carry their continuation, and the inspector walks it | | todo | Found by QSM-6.5 |
| QSM-6.27 | Racket: primitives' error messages, word for word | | todo | Found by QSM-6.5 |
| QSM-6.28 | A frame of 13 or more saved values doesn't compile | | todo | Found by QSM-6.5 |
| QSM-6.29 | A machine with over 2,047 jump table entries is compiled, in vain, at every start | | todo | Found by QSM-6.5 |
| QSM-6.30 | An assignment to a boxed variable gives back its box | | todo | Found by QSM-6.5 |
| QSM-6.31 | Racket's `equal-always?` hash tables as a kind of their own | Claude | done | Found by QSM-6.5 |
| GATE-6 | Milestone 6 gate | QSM-6.1–QSM-6.6 | todo | |

## Milestone 7 — Chez (Track Z)

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-7.1 | The `hash` mats regression | GATE-1, GATE-2, GATE-3 | todo | |
| QSM-7.2 | Spike: Chez internals | GATE-1, GATE-2, GATE-3 | todo | Report only, no code (human decision) |
| QSM-7.3 | The full mats and `5_2` | GATE-1, GATE-2, GATE-3 | todo | |
| GATE-7 | Milestone 7 gate | QSM-7.1–QSM-7.3 | todo | |

## Milestone 8 — Cross-cutting work and spikes

| ID | Title | Depends on | Status | Branch / notes |
|---|---|---|---|---|
| QSM-8.1 | Optimize level 3 | GATE-4, GATE-5, GATE-6, GATE-7 | todo | Touches every mode |
| QSM-8.2 | Move `contrib/racket-linklets` | GATE-4, GATE-5, GATE-6, GATE-7 | todo | |
| QSM-8.3 | Spike: a Scheme-to-C backend | GATE-4, GATE-5, GATE-6, GATE-7 | todo | Not a north star (human decision) |
| QSM-8.4 | Spike: schemify as a differential test | GATE-4, GATE-5, GATE-6, GATE-7 | todo | |
| QSM-8.5 | Spike: a linklet interpreter in Chez Scheme | GATE-4, GATE-5, GATE-6, GATE-7 | todo | |
| QSM-8.6 | `qsc` and `qs` command names | GATE-4, GATE-5, GATE-6, GATE-7 | todo | |
| QSM-8.7 | Named primitives and `defknown` | GATE-4, GATE-5, GATE-6, GATE-7 | todo | |
| QSM-8.8 | Verify: fewer `ps:truep` tests | GATE-4, GATE-5, GATE-6, GATE-7 | todo | |
| GATE-8 | Milestone 8 gate | QSM-8.1–QSM-8.8 | todo | |
