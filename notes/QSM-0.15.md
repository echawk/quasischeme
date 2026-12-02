# QSM-0.15 — Verify the public report APIs on installed Lisp hosts

- **Status:** review
- **Branch:** `ticket/QSM-0.15-report-api-hosts`
- **Builder:** Codex
- **Date:** 2026-12-02

## What changed

The ASDF shorthands load the public R5RS, R6RS and R7RS packages through
the shared report stack. Their weak tables use trivial-garbage.
Shared tables keep native synchronization on SBCL, ECL, CCL and ABCL.
The Chez wrappers use the native CCL and ABCL funcallable instance
interfaces. ECL's recursive proper-list type is handled before the
condition converter calls `SUBTYPEP`, so Scheme can catch malformed
`apply` calls.

The report API runner checks all three exported evaluators, invalid
arguments, R7RS parameter restoration and a Chez callable wrapper.
`make test` and `scripts/check.sh --full` both run it. The baseline
records the launch commands and observed host results.

## Evidence

| Check | Outcome |
| --- | --- |
| Report API smoke | SBCL 2.6.10, ECL 26.5.5 and ABCL 1.9.2 each passed 3/3 |
| SBCL quick suites | Syntax-case 17/17, R5RS 189/189, R7RS 978/978, continuations 45/45, interop 116/116 |
| Additional SBCL checks | R6RS 8,902/8,902, Racket linklets 7/7, 20 programs agreed across seven differential configurations |
| CCL 1.14 darwinarm64 | Gets past the weak table and metaclass errors. The ARM64 compiler rejects a closure store while building psyntax. |

The CCL error is independent of QuasiScheme. This compiles with a
24-variable closure and reproduces the `:SIMM9` error at 40 variables:

```lisp
(let ((variables (loop repeat 40 collect (gensym))))
  (compile nil `(lambda ,variables (lambda () (list ,@variables)))))
```

An experimental source-image probe loaded the ASDF system but overflowed
during evaluation or hit its cap with enlarged stacks. The patch keeps
the existing ASDF image build.

## Environment

arm64 macOS with hermetic ASDF caches and scratch directories.
ABCL used Java 25 and an installed JNA 5.13.0 jar for CFFI. Full
conformance and the CI host matrix remain in QSM-0.7 and QSM-0.8.
Clasp was unavailable. No generated sources or vendor files changed.
