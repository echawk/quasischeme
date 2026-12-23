# QSM-0.28 — The programs furthest behind Chez

- **Status:** done
- **Branch:** `ticket/QSM-0.28-chez-gaps`
- **Builder:** Claude
- **Date:** 2026-12-23

From QSM-0.24's list, after QSM-0.27, seconds on one machine:

| program | before | now | Chez | what it was |
|---|---:|---:|---:|---|
| `compiler` | 3.95 | 2.84 | 2.12 | each `set!` of a global looked for its function's cell the long way (0.2 µs): SBCL 2.6.10 dropped a function the fast way used |
| `matrix` | 2.60 | 2.00 | 1.20 | calls of closures were capture sites, though nothing in the program captures |
| `scheme` | 4.03 | 3.50 | 2.26 | the same |
| `browse` | 2.64 | 2.21 | 1.23 | `(string-ref (symbol->string s) 0)` copied the name |

`equal?` goes round a loop for a list's cdrs, and settles symbols,
numbers and characters at once: a list of 1,000 numbers takes half the
time, a vector a fifth.

`deriv` is left: it conses and does nothing else, and its time is SBCL's
allocation, 2.4 times Chez's.
