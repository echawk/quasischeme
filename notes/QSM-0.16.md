# QSM-0.16 — Linux: saving an executable never finishes

- **Status:** review
- **Branch:** `ticket/QSM-0.16-linux-image-save`
- **Builder:** Claude (Opus 5.6)
- **Date:** 2026-12-22

## What changed

- `src/numbers.lisp`: `qs::thread-stack-size` and its `setf` read and
  write SBCL's `thread_control_stack_size` as the C `unsigned int` it is.
  `limit-thread-stack-size` uses them.
- `src/guile/threads.lisp`, `contrib/cli/cli.lisp`: use the accessor.
- `tests/run-sbcl-tests.lisp`: a new case.

## The bug

The last three CI runs (`4c07f7a`, `b36f67f`, `bd7a6ed`) were cancelled
at the 60-minute limit, each in the step "Command line", after the build
and before the step's first line of output. It reproduces here at the
first `compile-r7rs` test.

`SB-ALIEN:UNSIGNED` is 64 bits wide. SBCL 2.6.10's
`thread_control_stack_size` is an `unsigned int`
(`src/runtime/os-common.c`), and SBCL's own Lisp code reads it as
`unsigned-int`. In the x86-64 Linux runtime the next variable is
`os_vm_page_size`:

```text
000000000006e2a4 D thread_control_stack_size
000000000006e2a8 D os_vm_page_size
```

`limit-thread-stack-size`, which the command line calls as it starts,
therefore set the page size to 0. Saving an image computes
`runtime_size % os_vm_page_size` (`src/runtime/save.c:595`). The division
raises SIGFPE, whose handler returns to the same instruction because the
runtime runs with float traps off, so it repeats without end. gdb showed
the process there.

A read was wrong too: it gave the page size times 2^32 plus the stack
size. So `limit-thread-stack-size`'s "only ever lowers" test was always
true, and Guile's `(max 256MB current)` never raised a thread's stack.

On arm64 macOS another variable must follow, since the tests pass there.
I have not checked which one was being cleared.

## Acceptance criteria

| # | Criterion | Evidence |
|---|---|---|
| 1 | `--compile` finishes | An R7RS program compiles in 2.4 s and prints 42. Before, it was killed at 60 s with a 2 MB file |
| 2 | The C type | `thread-stack-size` is the only place that names the variable |
| 3 | The neighbour is left alone | "setting the thread stack size leaves the variable after it alone". The old write took it from 32768 to 0 |
| 4 | The CLI script passes | 54 of 54 in 19 s |

## How I tested

```sh
make -C contrib/cli
scripts/cap 240 sh contrib/cli/test.sh "$PWD/bin/quasischeme"
qsrun tests/run-sbcl-tests.lisp
scripts/check.sh --quick
```

```text
54 of 54 CLI tests passed
SBCL: 5 of 5 tests passed.
```

## Environment notes

x86-64 Ubuntu 24.04, SBCL built from the `sbcl-2.6.10` tag. Guile and
Racket are not installed, so the CLI script skipped their executables.

## Deviations from the roadmap

A new ticket: QSM-0.1's CI rerun was pending, and this is what it found.

## North-star hooks

None affected. The accessor is under `#+sbcl`, and the count of
unguarded `sb-` references falls.

## Known gaps / follow-ups

- Guile threads now do get the 256 MB stack the code asks for, where the
  command line had lowered it to 32 MB. `limit-thread-stack-size`'s
  documentation warns that SBCL reuses a finished thread's memory without
  checking its size. 2.6.10 does check, and frees a block of another size
  (`primitive-join` in `src/code/target-thread.lisp`), so raising it is
  safe there. Not run on a machine with Guile.

## Questions for the reviewer

None.
