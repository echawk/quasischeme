# QSM-3.11 — Four more Lisps

- **Status:** done
- **Branch:** `ticket/QSM-3.11-other-lisps`
- **Builder:** Claude
- **Date:** 2026-12-24

The human asked for a try at loading on Miricl, Evergreen, Miser and
emacs-cl. Three of them do more than load it; docs/portability.md has the
table and what had to stand in for libraries.

Fixed on the way, for every Lisp: the reader looked up `#` syntax with
`assq` on characters, which aren't always `eq` to themselves. For Miser:
float traps off, rationals past the doubles, and its lexical environments.

Evergreen builds with three crates its Cargo.lock lists (iced-x86,
lazy_static, libc), and Clasp (QSM-3.9) with LLVM and some seventy projects
its `repos.sexp` lists, in an hour or two; both wait for the human's yes.
