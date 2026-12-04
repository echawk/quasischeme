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

## Harness limits

`scripts/check.sh` reads the tally floors below.

The SBCL reference limit counts package references in `src/**/*.lisp`
that can be read when the `sbcl` feature is absent. The two dedicated
SBCL compiler and VOP files are excluded. The initial count is 1,698
on 2026-12-04. See `python3 -B scripts/sbcl_refs.py` for file and line
locations. Decrease the limit when references are removed.

```json
{
  "unguarded-sbcl-refs": 1698,
  "sbcl": {
    "syntax-case": 17,
    "r7rs": 978,
    "r5rs": 189,
    "continuation": 45,
    "interop": 116,
    "host-load": 1,
    "library": 73,
    "optimizer": 11,
    "r6rs": 8902,
    "reports": 993,
    "report-api": 3,
    "sbcl": 2,
    "srfi-system": 62,
    "cli": 51,
    "srfi-programs": 130,
    "difftest": 8
  },
  "ecl": {"host-load": 1, "report-api": 3, "r5rs": 189, "r7rs": 978},
  "ccl": {"host-load": 1}
}
```
