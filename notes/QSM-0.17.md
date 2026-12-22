# QSM-0.17 — A program's variable that starts as `#f`

- **Status:** done
- **Branch:** `ticket/QSM-0.17-letrec-placeholder`
- **Builder:** Claude (Opus 5.6)
- **Date:** 2026-12-22

## The bug

```scheme
(let ((x #f)) (display x) (set! x 1) x)
;; Error: attempt to reference undefined variable x
```

It failed with every optimizer level. Psyntax expands a body of
definitions to `((lambda (x ...) (begin (set! x init) ... body)) '#f ...)`,
and a program's `let` of variables that start as `#f` has the same shape.
`letrec-checks` took it for definitions and reported R6RS's error for the
read. Found while specifying the core language (QSM-0.10).

## What changed

- `build-letrec*` in `vendor/psyntax/psyntax/builders.ss` binds a body's
  variables to `'%letrec*-undefined`. The image was regenerated.
- `letrec-checks` in `src/psyntax.lisp` treats only those as definitions
  whose early reads are errors, and then leaves `'#f` in their place, so
  the passes after it are unchanged.
- For a program's `'#f` it runs the same analysis. If no variable can be
  read early, the form is as good as definitions and stays as it was. If
  one can, that variable is bound to `(begin '#f)`, which the later passes
  don't take for a placeholder, and the others keep their `'#f`.
- `hoist-definitions`, for forms past 20,000 conses, makes a program's
  variable a top-level procedure only while nothing has run that could
  read it.

Guile's compiler makes the `'#f` shape itself, only for groups of
lambdas, which can't be read early, so it is unaffected. Programs run
with `--guile` had the same bug and are fixed by the same change, but
that isn't tested here: Guile is not installed.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | Reads as `#f` | Eleven new cases in `tests/run-library-tests.lisp`. Five fail on the old code. The rest pin down the shapes near them. All pass at levels 0 and 2 |
| 2 | An early read of a definition is an error | The existing `letrec*` cases, unchanged |
| 3 | The image reproduces itself | `boot/psyntax.sh` from the previous image: stage 2 equals stage 1 |
| 4 | Other code compiles as before | By construction, above |

## How I tested

x86-64 Linux, SBCL 2.6.10.

| Suite | Result |
|---|---|
| library | 85 of 85, at `QUASISCHEME_OPTIMIZE=0` and 2 |
| core-language | 223 of 223 |
| syntax-case, r7rs, r5rs, continuation, interop | 17, 978, 189, 45, 116 |
| r6rs, reports | 8902, 993 |
| srfi-system, report-api, sbcl, optimizer | 62, 3, 5, 11 |
| CLI script | 54 of 54 |
| difftest, seeds 42 to 49, six configurations | 0 of 8 differ |
| escape-only r5rs, r7rs, r6rs | 188 of 189, 975 of 978, 8899 with 3 failures: the same as CI at `bd7a6ed` |

SRFI programs: 104 of the first 106 pass. 100 and 226 fail here because
`lisp-require` can't find a system by name without Quicklisp. 250 doesn't
finish compiling, and 251 onwards were not run. All three do the same
without this ticket. They are the next ticket's.

The image was seeded from the previous image. CI's bootstrap job seeds it
from Chez Scheme and Scheme 48, which are not installed here.

## Deviations from the roadmap

A new ticket.

## North-star hooks

None affected.

## Known gaps / follow-ups

- `(primitive assv)` and `(primitive for-each)` stay unopened when they
  reach the back end from `r7rs:expand` or `r6rs:expand`.
- Builder and reviewer were the same agent for QSM-0.10, 0.11, 0.16 and
  0.17.
