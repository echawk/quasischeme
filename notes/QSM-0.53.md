# QSM-0.53 — Compact strings

- **Status:** done
- **Branch:** `ticket/QSM-0.53-compact-strings`
- **Builder:** Claude
- **Date:** 2026-12-26

`string` took nine times as long as in Hawk, nearly all of it moving memory: a
character is four bytes in SBCL's strings and one in Hawk's. Long strings of
ASCII take one byte a character now, in every mode. `docs/compact-strings.md`
has the design, what else was considered, and the rules for code that takes a
string.

Seconds, best of the runs, the same build without compact strings and with:

| | without | with |
|---|---|---|
| R7RS `string` | 1.45 | 0.33 |
| R7RS `bv2string` | 0.65 | 0.49 |
| Guile `string` | 2.41 | 0.55 |
| Guile `bv2string` | 1.02 | 0.88 |
| Racket `string-grow` (ms) | 3.34 | 1.09 |
| Racket `bv2string` (ms) | 0.43 | 0.34 |

The other 55 programs of r7rs-benchmarks take what they did (geometric mean
1.00 but for these two).

On a string of 200,000 characters, nanoseconds a character:

| | wide | compact |
|---|---|---|
| `string-ref` in a loop | 2.1 | 3.4 |
| `string-set!` in a loop | 2.1 | 4.7 |
| `string-append` | 1.9 | 0.26 |
| `string-copy` | 0.66 | 0.13 |
| `string=?` | 0.36 | 0.10 |
| `string->utf8`, `utf8->string` | 0.96, 1.42 | 0.14, 0.34 |
| `string->symbol` | 4.3 | 18 |

So a program that reads long strings a character at a time, and does nothing
else, is slower. None of the benchmarks is one.

Every suite, the command-line tests and the Racket programs were run with
`QUASISCHEME_COMPACT_STRINGS=1` too, where every new string of ASCII is
compact. That found what the ordinary run didn't: file names given to
`sb-unix`, C strings, and results of `subseq` that couldn't be widened.

Found on the way, and not changed: Racket mode's `string-set!` doesn't refuse
an immutable string.
