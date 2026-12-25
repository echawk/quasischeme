# QSM-5.10 — Guile: `(ice-9 documentation)`, scripts from pipes

- **Status:** done
- **Branch:** `ticket/QSM-5.10-guile-documentation`
- **Builder:** Claude
- **Date:** 2026-12-25

- **`(ice-9 documentation)`** reads `pkglibdir` from `%guile-build-info`, which
  hadn't one, so the module stopped halfway through loading. `(ice-9 session)`
  uses it, and so do many of Guile's own tests. `%guile-build-info` now has the
  directories Guile's has, Debian's `lib/x86_64-linux-gnu` among them, and
  `%site-dir` and its like return them (they returned empty strings).
- **A script from a pipe** (`guile <(...)`, `/dev/stdin`) did nothing: the file
  was opened once for its `coding:` comment and again to be read, and its size
  is 0. `file-text` reads it once, to its end. Its code isn't cached.

Guile's test suite, with Guile 3.0.9's files: `list`, `hash`, `symbols`,
`session`, `eval`, `gc`, `guardians`, `numbers`, `fractions`, `bit-operations`
and `common-list` stopped before their first test, and now run: some 29,780
tests pass, none fails. How many of the guardians' pass varies: SBCL's collector
keeps what a stale slot of the stack still points to.
