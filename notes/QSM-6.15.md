# QSM-6.15: Compiled code of whole programs is kept

- **Status:** done
- **Branch:** `ticket/QSM-6.15-programs`
- **Builder:** Claude
- **Date:** 2026-12-25

`quasischeme prog.scm` compiled the program at every run, which for a
program of a few thousand lines takes longer than most programs run. The code of
R7RS and R6RS programs run from files is now kept as that of files Chez
programs load is (QSM-6.9, `src/code-cache.lisp`): the program is read and
expanded each time, and its code is found by the core form it expands to.
So nothing goes stale: a change in the program, or in a macro
of a library it uses, makes another form.

Most programs are one core form, compiled at once: one entry. A program of over
20,000 conses is made many forms, whose procedures are compiled when they're
first called. For those:

- The definitions become top-level ones, named by gensyms that are new in each
  run. The program's variables are first given names made of its key and a
  number (`with-program-names`), so that the pieces' keys are the same each
  time. Two runs of one program in one process have two sets of variables, so
  only the first gets such names.
- What the pieces are is kept too (`code-pieces`): each one's name and key, or
  its constant. So a later run neither optimizes nor transforms the program,
  unless it calls a procedure that no run has called yet.

With `--continuations=escape` such big programs are compiled as before.

| seconds, everything | before | first run | later runs |
|---|---:|---:|---:|
| `dynamic` | 4.8 | 4.8 | 2.9 |
| `slatex` | 4.6 | 4.7 | 2.6 |
| `scheme` | 4.3 | 4.3 | 3.6 |
| `compiler` (one of the big ones) | 5.7 | 6.6 | 3.5 |
| `nucleic` | 1.4 | 1.4 | 1.0 |

What's left of the time before the program starts is 0.05 s, and 0.4 for
`compiler`. The benchmarks' own clocks don't change, but for `compiler`,
whose procedures were compiled as it ran: 3.1 s from 4.3.

A directory for each program could pile up, so once there are more than a
thousand, the 500 that nothing was compiled for the longest go.

Checked: ten new command-line tests (a small and a big program: run twice, a
continuation called again across top-level forms, `eval`, a procedure first
called in a later run, a changed program, an error's message), and the
difftest configuration `kept`, which runs each program twice.
