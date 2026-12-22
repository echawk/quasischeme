# QSM-0.10 — Core-language specification and validator

- **Status:** review
- **Branch:** `ticket/QSM-0.10-core-language`
- **Builder:** Claude (Opus 5.6)
- **Date:** 2026-12-22

## What changed

- `docs/core-language.md`: the grammar, eight well-formedness rules with
  the pass that relies on each, `letrec`, primitives, what each front end
  lowers, and the differences from R4RS and R5RS.
- `src/check-core.lisp`: `check-core`, which signals `qsx::invalid-core`
  naming the bad subform and the form it is in.
- `src/psyntax.lisp`, `src/compiled-files.lisp`, `src/library-cache.lisp`,
  `src/guile/boot.lisp`: call it where core enters the back end, when
  `QUASISCHEME_CHECK_CORE=1`.
- `src/psyntax.lisp`, `src/r7rs/front.lisp`: the runtime's definitions of
  `$delay` and `$delay-force` use the translator's macros, so they aren't
  core and skip `host-eval`.
- `tests/run-core-language-tests.lisp`, `docs/configuration.md`,
  `docs/pipeline.md` (line numbers), `README.md`.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | Every core form, its semantics and its differences | `docs/core-language.md` |
| 2 | A validator at `host-eval` | "on, HOST-EVAL checks the form it is given", and the same for compiled files and cached libraries |
| 3 | Accepts what the suites produce, rejects ten malformed forms | The table below. 41 malformed texts are rejected, and eight more forms that have no text |

## How I tested

```sh
qsrun tests/run-core-language-tests.lisp
export QUASISCHEME_CHECK_CORE=1   # then each runner
```

With checking on, on x86-64 Linux:

| Runner | Result |
|---|---|
| core-language | 223 of 223 |
| syntax-case, r7rs, r5rs | 17, 978, 189, all |
| r6rs | 8902 passed, 0 failed |
| reports, library | 993, 74, all |
| continuation, interop, optimizer | 45, 116, 11, all |

No log has an "invalid core form".

## Environment notes

Guile and Racket are not installed here. Their compilers are checked on
what they make without an installation. Guile's own expander and
`#lang racket/base` programs were not run with checking on.

## Deviations from the roadmap

None.

## North-star hooks

This is the "specified core language" hook. The validator is portable
Common Lisp.

## Known gaps / follow-ups

Two defects found while writing the specification, ticketed as QSM-0.17:

- A program's `(let ((x #f)) (display x) (set! x 1) x)` has the shape
  psyntax gives internal definitions, so it raised "attempt to reference
  undefined variable x".
- `open-primitives` leaves `(primitive assv)` and `(primitive for-each)`
  unopened when they reach it from `r7rs:expand` or `r6rs:expand`.

Suggested floor for `baseline.md`: `"core-language": 223`.

## Questions for the reviewer

None.
