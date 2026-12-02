# Conformance baseline

The SBCL floors below come from the [Milestone 0 baseline](roadmap.md#32-baseline-verified-on-2026-11-12)
and the QSM-0.14 host smoke test. The SRFI programs floor is the number
of bundled test programs. QSM-0.4 records the full per-host baseline.

`scripts/check.sh` reports one `TALLY` JSON object per suite. It requires
a successful runner, a complete tally with no failures, and at least the
recorded number of passes. A suite without a floor for its host still
has to report at least one passing case and zero failures.

```json
{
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
    "sbcl": 2,
    "srfi-system": 62,
    "cli": 51,
    "srfi-programs": 130,
    "difftest": 8
  },
  "ecl": {"host-load": 1},
  "ccl": {"host-load": 1}
}
```
