# QSM-0.44, QSM-0.45 — Strings, and characters to and from ports

- **Status:** done
- **Branch:** `ticket/QSM-0.44-strings`
- **Builder:** Claude
- **Date:** 2026-12-24

"strings are kindof bad in a lot of iur different benchmark areas (guile for
example)" (the human, 2026-12-24).

- `src/strings.lisp`: appending two or three strings, `string-copy`,
  `string-copy!`, `string-fill!`, `substring`, `string->list`, `list->string`,
  ASCII case mapping and UTF-8 of ASCII text as loops over wide strings, and
  `memmove` from 60 characters on SBCL.
- `src/char-ports.lisp`: `read-char`, `peek-char` and `write-char` inline on
  SBCL's stream buffers; `display` and `write` of strings, symbols and fixnums
  without the printer.
- The reader takes plain tokens without a call for each character, and only
  a datum that isn't small gets a table to find shared parts with.
- Guile mode and Racket mode use the same code in their own versions.

Every one has a portable version, used on the other Lisps.

## Times

Nanoseconds a call, in R7RS mode and in Guile mode:

| | R7RS before | after | Guile mode before | after |
|---|---:|---:|---:|---:|
| `string-append`, two short strings | 60 | 32 | 70 | 46 |
| three | 90 | 57 | | |
| `string-upcase`, 100 characters | 7083 | 189 | 2711 | 250 |
| `string->list`, 100 characters | 653 | 363 | | |
| `string<?` | | | 46 | 30 |
| `write-char` | 9.4 | 7.0 | 48 | 30 |
| `display` of a short string | 85 | 45 | 134 | 76 |
| `write` of a fixnum | 181 | 47 | 131 | 81 |
| `read-char` | 6.4 | 4.1 | 44 | 21 |
| `read` of a small datum | 324 | 174 | | |

Whole programs, seconds:

R7RS mode:

| | before | after | Chez Scheme | Hawk |
|---|---:|---:|---:|---:|
| `string` | 1.74 | 2.33 | 3.37 | 0.25 |
| `bv2string` | 1.22 | 0.60 | 1.01 | 0.52 |
| `cat` | 3.09 | 2.50 | 1.91 | 0.94 |
| `wc` | 1.78 | 1.53 | 1.44 | 1.09 |
| `sum1` | 0.91 | 0.54 | 1.02 | 0.28 |
| `read1` | 1.42 | 1.44 | 0.72 | 0.69 |

Guile mode:

| | before | after | Guile 3.0.9 |
|---|---:|---:|---:|
| `string` | 2.65 | 2.55 | 0.25 |
| `bv2string` | 1.38 | 1.16 | 2.89 |
| `cat` | 17.16 | 10.50 | 43.61 |
| `wc` | 9.78 | 5.00 | 17.98 |
| `sum1` | 10.50 | 11.69 | 8.37 |
| `read1` | 18.41 | 16.67 | 10.57 |

`string` copies half a million characters at a time. Its time is the copy's,
and four bytes a character is four times Guile's one (Latin-1) or Hawk's
(UTF-8).

## Tried and dropped

- `simple-base-string` for ASCII strings, a byte a character: `string-set!`
  of a wider character would have to change the string's type in place.
