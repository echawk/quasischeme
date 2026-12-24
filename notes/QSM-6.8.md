# QSM-6.8: An evaluator for code that runs once

- **Status:** done, but for Minlog's ratio to escape mode
- **Builder:** Claude

## What was measured first

Minlog's load, by what its compile time went into:

| | forms | seconds |
|---|---:|---:|
| procedures its load never calls | 1,217 | 7-8 |
| procedures it calls | 814 | 4.3-4.7 |
| expressions | 331 | 10.3 |

SBCL's own interpreter for forms without a closure
(`QUASISCHEME_EVALUATOR=auto`) gained nothing on it, nor on miniKanren's
tests: nearly every form makes a closure. An evaluator that makes closures
of the core form would run the 814 slower until they're compiled, and needs
continuations of its own. Compiling a procedure at its first call gets the
larger part, with one kind of code.

## What was built

- `pending-procedure` (`src/core.lisp`): a funcallable object that compiles
  itself when it's first called, and stays the procedure's identity. SBCL,
  CCL and ABCL.
- `host-eval-lambda` (`src/psyntax.lisp`): top-level definitions and macro
  transformers are made so. They aren't even transformed before their first
  call. `eval-transformed` does the same for the definitions of a library
  body too big to be one form.
- Constants a library assigns (four or so for each export) are assigned
  without compiling: 11,000 of the 18,500 forms Nanopass's tests evaluated.
- The build compiles everything it saves (`contrib/cli/build.lisp`): else
  each run compiled the image's procedures again, a second at each start.
- `QUASISCHEME_LAZY_PROCEDURES=0` turns it off. `difftest.py` has a
  configuration for it; `docs/continuations.md` says how it works.

## Times

Seconds, on an x86-64 machine:

| | QSM-6.7 before | after it | now |
|---|---:|---:|---:|
| Minlog's load | 65.9 | 22.7 | 10.1 |
| Nanopass, its tests | 58.2 | 34.9 | 20.2 |
| miniKanren, its tests | 16.4 | 10.2 | 7.9 |

The ticket asked for half of Nanopass's and miniKanren's times, which these
are. Escape mode's load of Minlog fell too, from 10.6 s to 5.4, so full
continuations are at 1.9 times it, not the 1.5 asked for: most of the
difference is one form of 82,000 conses, whose chunks all run.

With `auto` on top, Nanopass's tests take the same time, so it stays off.
