# QSM-0.29 — A frame pointer lost above a list's head

- **Status:** done
- **Branch:** `ticket/QSM-0.29-list-heads`
- **Builder:** Claude
- **Date:** 2026-12-23

Common Lisp that bin/quasischeme compiled itself could corrupt memory: a
procedure that calls itself from within a `loop ... collect` or a `mapcar`
came back from the call with a wrong frame pointer.

The fast layer computes the caller's frame pointer from the stack pointer
after a call, in functions that leave nothing on the stack above their
frame. It finds those by the VOPs that do (`*qs-stack-vops*`), and SBCL's
`unaligned-dx-cons`, which pushes the head of the list that `collect` and
`mapcar` build, wasn't in the list. It is there now, for arm64 too, whose
VOP does the same.

The translator writes neither form, so a Scheme program wasn't affected as
far as I know; a host procedure compiled at run time could be. It was
found by a change to the optimizer loaded into the running command, and
the two tests in `tests/run-fast-layer-tests.lisp` crashed SBCL without
the fix. I compared the list with every VOP of SBCL 2.6.10 for x86-64
whose code moves the stack pointer: no other is missing.
