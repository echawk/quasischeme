# QSM-6.13: A library's first compilation, cheaper

- **Status:** done, but for the half asked for
- **Builder:** Claude

Compiling Nanopass and its tests into an empty cache took 53 s, 31 of them
in `compile-file`; the largest library, `(tests compiler)`, is 23 MB of Lisp
once expanded.

- The code was printed to a file and read back. `library-code`, a macro,
  hands it to the compiler as it is, as Racket mode's linklets already were.
- SBCL compressed each function's debug information, which QSM-6.7 stopped
  for code in memory. It's stopped for files too. A fasl of 17.5 MB is 18.6
  without, and the program 164 MB, 168.

| `(tests compiler)`, `compile-file` alone | seconds |
|---|---:|
| before | 25.2 |
| not compressed | 17.9 |
| from memory | 19.8 |
| both | 16.7 |

All of it takes 46 s now.

Tried and left out:

- The code for resuming kept as packed source in the file, and compiled when
  first needed, as in memory (QSM-6.7): Racket mode's first start took 386 s
  from 448, but its cache 571 MB, from 437.
- Smaller chunks (1,000 or 4,000 conses, not 20,000): no faster.
