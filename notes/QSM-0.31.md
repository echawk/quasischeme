# QSM-0.31 — Inlining across libraries

- **Status:** done
- **Branch:** `ticket/QSM-0.31-library-inlining`
- **Builder:** Claude
- **Date:** 2026-12-23

Asked for by the human on 2026-12-23, with continuations (QSM-0.27) and
number types (QSM-0.30).

No program in the benchmark suites has a library of its own, so I wrote
one: a library of ten small procedures and a record type of two fields,
and a program whose loop makes a record and calls five of them, 20
million times. In seconds, the program's whole run:

| | Before | After | Chez 10.0 |
|---|---|---|---|
| library and program | 1.5 | 0.39 | 0.31 |
| the same in one file | 1.1 | 0.35 | |

Most of it was the records: R6RS's `define-record-type` defines accessors
as closures made by `record-accessor`, and each use was a full call. The
R7RS form already had inline ones.

- `src/cplibrary.lisp` notes what an importer may use on each location of
  a library, and its header says why it can't be out of date.
- `expose-records`, before cp0, replaces `(record-accessor rtd 0)` by a
  lambda where the type's fields are known, through parents and across
  libraries. A subtype's record, or a wrong argument, takes the full path.

What isn't done: a procedure of over 60 conses, or a recursive one, is
still called through its variable.
