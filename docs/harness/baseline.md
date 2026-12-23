# Conformance baseline

The SBCL floors below come from the [Milestone 0 baseline](roadmap.md#32-baseline-verified-on-2026-11-12)
and the QSM-0.14 host smoke test. The SRFI programs floor is the number
of bundled test programs. QSM-0.4 records the full per-host baseline.

`scripts/check.sh` reports one `TALLY` JSON object per suite. It requires
a successful runner, a complete tally with no failures, and at least the
recorded number of passes. A suite without a floor for its host still
has to report at least one passing case and zero failures.

## Report API host checks

`tests/run-report-api-tests.lisp` loads the public ASDF shorthands
`:r5rs`, `:r6rs` and `:r7rs`, calls each package's exported `EVAL`,
and checks invalid arguments. Results on macOS arm64, 2026-12-02:

| Lisp | Report API smoke |
| --- | --- |
| SBCL 2.6.10 | 3/3 |
| ECL 26.5.5 | 3/3 |
| ABCL 1.9.2, Java 25, JNA 5.13.0 | 3/3 |
| CCL 1.13 linuxx8664 (2026-12-24) | 3/3 |
| CCL 1.14 darwinarm64 | ARM64 compiler error in the psyntax image, reproduced with a standalone closure |
| Clasp | Unavailable on the test machine |

The runner uses the installed ASDF dependencies. With Quicklisp and
the hermetic environment from [AGENTS.md](../../AGENTS.md), run it as follows:

```sh
scripts/cap 180 sbcl --script tests/run-report-api-tests.lisp
scripts/cap 500 ecl --norc --load tests/run-report-api-tests.lisp --eval '(uiop:quit)'
scripts/cap 300 ccl --no-init --batch --load tests/run-report-api-tests.lisp --eval '(uiop:quit)'
scripts/cap 360 java --enable-native-access=ALL-UNNAMED \
  --add-opens=java.base/java.lang=ALL-UNNAMED -Djava.io.tmpdir="$TMPDIR" \
  -cp "$ABCL_JAR:$JNA_JAR" org.armedbear.lisp.Main --noinit --batch \
  --load tests/run-report-api-tests.lisp --eval '(uiop:quit)'
```

For the Java command, set `ABCL_JAR` to the ABCL jar and `JNA_JAR`
to the JNA jar used by CFFI. A passing run prints
`Report API: 3 of 3 tests passed.`

## Differential checks

The full check uses seeds 42 through 49 and explicitly compares
optimizer levels 0 and 2. It adds Chez Scheme, Chibi Scheme and Racket
when installed. The Linux CI job installs Chez Scheme and runs the
same seed range. It uploads reproducers if a comparison fails.

On 2026-12-04, seeds 42 through 61 agreed across five QuasiScheme
configurations and all four upstream oracles, including GNU Guile.

## Coverage

`scripts/coverage.lisp` runs one test runner on `quasischeme/api`
compiled with SBCL's `sb-cover`, and reports the expressions and
branches of `src/` executed while loading and testing. It is a report,
not a gate. In the hermetic environment:

```sh
QUASISCHEME_LIBRARY_CACHE=0 scripts/cap 600 \
  sbcl --dynamic-space-size 4GB --control-stack-size 500MB \
  --script scripts/coverage.lisp tests/run-continuation-tests.lisp "$S/coverage"
```

It prints a table by file and writes annotated sources to
`$S/coverage/cover-index.html`. The instrumented fasls stay in that
directory, away from the usual cache, so another runner given the same
directory starts at once. Code compiled at run time, such as the Scheme
programs, has no marks. The Guile, Racket and REPL systems are not
instrumented. A first run in a new directory counts about 1% more,
because compiling a file also runs the macros of those before it. On
2026-12-22, on x86-64 Linux with SBCL 2.6.10, from compiled files:

| Run | Expressions | Branches |
| --- | --- | --- |
| Loading only | 12,696 of 63,096 (20.1%) | 754 of 9,804 (7.7%) |
| Continuation runner, 45/45 | 21,054 (33.4%) | 3,372 (34.4%) |
| R7RS runner, 978/978 | 23,778 (37.7%) | 3,869 (39.5%) |

## Harness limits

`scripts/check.sh` reads the tally floors below.

The SBCL reference limit counts package references in `src/**/*.lisp`
that can be read when the `sbcl` feature is absent. The three dedicated
SBCL compiler and VOP files are excluded. The count was 1,698 on
2026-12-04, was 1,694 on 2026-12-22 and is 1,539 on 2026-12-23. See `python3 -B scripts/sbcl_refs.py` for file and line
locations. Decrease the limit when references are removed.

The compiler-warning limits are the full WARNINGs and the STYLE-WARNINGs
that SBCL reports when it recompiles every one of the project's systems:
those in `bin/quasischeme`, `quasischeme/asdf` and
`quasischeme/bootstrap`. `scripts/warnings.lisp` counts them and lists
each with its file, line and definition. Its libraries are not counted,
nor are warnings the sources muffle themselves. The diagnostics depend
on the SBCL release, the processor and the system, so
`compiler-warnings` has one entry for each, such as
`sbcl-2.6.10-x86-64-linux`, with `[warnings, style-warnings]` by file.
`scripts/check.sh` prints a `RATCHET` line and fails if either total
rises above its entry's. It then lists the files that rose and their
warnings. On a platform without an entry it reports the count and
passes. The log directory's `compiler-warnings.json` holds the entry to
paste here, for a new platform or after a count falls.

On 2026-12-22 x86-64 Linux had 64 WARNINGs and 347 STYLE-WARNINGs, 107
of them in code generated while building and the rest in 68 files. A cold
build and a warm one gave the same list, and SBCL's own summary the same
totals. The arm64 macOS entry is still to be recorded, on that machine:

```sh
scripts/cap 480 sbcl --dynamic-space-size 4GB --control-stack-size 500MB \
  --script scripts/warnings.lisp
```

```json
{
  "unguarded-sbcl-refs": 1539,
  "compiler-warnings": {
    "sbcl-2.6.10-x86-64-linux": {
      "(generated code)": [0, 107], "src/alpha.qso": [0, 3], "src/builtin.qso": [0, 1],
      "src/chez/chez.lisp": [4, 0], "src/chez/host.lisp": [4, 2], "src/classes.qso": [0, 1],
      "src/classify.qso": [0, 51], "src/closed.qso": [0, 1], "src/continuations.lisp": [7, 1],
      "src/core.lisp": [0, 1], "src/cp0.lisp": [2, 0], "src/cptypes.lisp": [1, 0],
      "src/derive.qso": [0, 2], "src/emit.qso": [0, 4], "src/eval.lisp": [0, 1],
      "src/form.qso": [0, 7], "src/generate.qso": [0, 6], "src/guile/arrays.lisp": [0, 5],
      "src/guile/boot.lisp": [2, 1], "src/guile/cache.lisp": [2, 1],
      "src/guile/compile.lisp": [3, 1], "src/guile/goops.lisp": [2, 0],
      "src/guile/ports.lisp": [0, 2], "src/guile/primitives.lisp": [7, 1],
      "src/guile/runtime.lisp": [1, 3], "src/guile/sockets.lisp": [0, 1],
      "src/guile/stacks.lisp": [0, 1], "src/guile/vm-vops.lisp": [2, 0],
      "src/guile/vm.lisp": [0, 6], "src/libguile/impl.lisp": [1, 0], "src/list.qso": [0, 1],
      "src/module.qso": [0, 18], "src/node.qso": [0, 4], "src/p-record.qso": [0, 1],
      "src/p-utils.qso": [1, 2], "src/psyntax.lisp": [1, 0], "src/r7rs/front.lisp": [1, 0],
      "src/r7rs/r7rs.lisp": [0, 45], "src/racket/cache.lisp": [4, 0],
      "src/racket/instances.lisp": [4, 0], "src/racket/linklet/api.lisp": [1, 2],
      "src/racket/linklet/compiler.lisp": [0, 1], "src/racket/native/data.lisp": [0, 3],
      "src/racket/native/extfl.lisp": [0, 1], "src/racket/native/foreign.lisp": [0, 1],
      "src/racket/native/hash.lisp": [0, 2], "src/racket/native/more.lisp": [0, 3],
      "src/racket/native/native.lisp": [4, 1], "src/racket/native/network.lisp": [0, 4],
      "src/racket/native/paths.lisp": [0, 1], "src/racket/native/ports.lisp": [0, 2],
      "src/racket/native/printer.lisp": [1, 0], "src/racket/native/procedures.lisp": [2, 2],
      "src/racket/native/regexp.lisp": [0, 3], "src/racket/native/structs.lisp": [3, 2],
      "src/racket/native/threads.lisp": [0, 2], "src/racket/reader.lisp": [0, 2],
      "src/read.qso": [0, 20], "src/reify.qso": [0, 2], "src/repl/repl.lisp": [4, 0],
      "src/rts.lisp": [0, 2], "src/rules.qso": [0, 1], "src/sbcl-compiler.lisp": [0, 2],
      "src/schemify.qso": [0, 1], "src/ssig.qso": [0, 1], "src/strategy.qso": [0, 1],
      "src/translate.qso": [0, 1], "src/version.qso": [0, 1], "src/write.qso": [0, 2]
    }
  },
  "sbcl": {
    "syntax-case": 17,
    "r7rs": 978,
    "r5rs": 189,
    "continuation": 75,
    "fast-layer": 20,
    "interop": 116,
    "host-load": 1,
    "library": 85,
    "core-language": 223,
    "optimizer": 30,
    "r6rs": 8902,
    "reports": 993,
    "report-api": 3,
    "sbcl": 6,
    "srfi-system": 62,
    "cli": 70,
    "srfi-programs": 130,
    "difftest": 8
  },
  "ecl": {
    "host-load": 1, "report-api": 3, "syntax-case": 17, "r5rs": 189, "r7rs": 978, "r6rs": 8902,
    "reports": 993, "continuation": 75, "core-language": 134, "library": 85, "interop": 116,
    "optimizer": 30, "srfi-system": 61
  },
  "ccl": {
    "host-load": 1, "report-api": 3, "syntax-case": 17, "r5rs": 189, "r7rs": 978, "r6rs": 8902,
    "reports": 993, "continuation": 75, "core-language": 134, "library": 85, "interop": 116,
    "optimizer": 30, "srfi-system": 62
  }
}
```
