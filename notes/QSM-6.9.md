# QSM-6.9: Compiled code of files Chez programs `load` is kept

- **Status:** done
- **Builder:** Claude

## Libraries that weren't kept

Nanopass's tests took as long on every run, though libraries are compiled
into a cache. Two things kept its libraries out, and with them every library
built on them:

- A folded `(void)` is the unspecified object as a constant, which was
  printed as `#{Unspecific}`, unreadable (QSM-6.5 fixed it too, and its fix
  is the one in place: `print-photon`, `src/core.lisp`).
- `define-property` marked its library unfit for the cache, since nothing
  recorded the property. Its value is now given to a global by the library's
  visit code, as `meta` definitions are, and the library's properties are
  kept beside its fasl's other data (`psyntax:library-properties`,
  `psyntax:install-properties!`). Looking one up visits its library.

Nanopass's tests take 2.9 s from the second run on, from 20 (58.2 before
QSM-6.7). The first run takes 53 s, as compiling to a file is dearer than
in memory (QSM-6.13).

`contrib/cli/test.sh` has a program of three libraries with properties, which
prints what Chez 9.5.8 does, cold and cached.

## Files a program loads

A file given to `load`, or run by `--script`, was compiled each time. What
that cost of Minlog's 11 s, in seconds (one process, in memory):

| | |
|---|---:|
| reading and expanding | 1.8 |
| the optimizer, the continuation transformation, the translation | 2.4 |
| SBCL's compiler | 5.7 |
| running | 0.5 to 1 |

The machine code is what's kept now (`src/code-cache.lisp`): of each core form
the file was expanded to, under a key that is the form itself. The file is
still read and expanded each time, so there's nothing to go stale, and no
rule of when to compile again: another macro, or another file loaded first,
makes other core forms.

- **The key** is a 128-bit hash of the form, its bound variables numbered,
  with what the back end knows of each global it mentions (safe to call,
  captures nothing, and so on), and the switches in the environment. A form
  with a variable of this process's alone, or a constant that isn't plain
  data, isn't kept.
- **Names.** A top-level variable's location was a new gensym in each process.
  It's `top$name` now, numbered if the name is bound anew
  (`top-level-location-name`).
- **When.** As in memory, a procedure is compiled when it's first called. That's
  `compile-file` of the one form, in place of `compile`; the fasl is loaded
  and added to the end of this process's fasl for the file, so nothing is left
  to do at exit. In 1,600 forms that's 1 to 1.5 s more.
- **Resuming** a captured continuation in a kept procedure compiles that
  copy of it then, from its source, which is packed in the fasl: the trial of
  QSM-6.13, which paid for itself here.
- A file's directory with more than 16 fasls starts again.

| seconds, everything | before | first run | later runs | Chez 9.5.8 |
|---|---:|---:|---:|---:|
| Minlog, loaded and an example checked | 10.8 | 12.1 | 2.2 | 2.4 |
| miniKanren's tests | 6.6 | 7.4 | 3.5 | 2.5 |

Kept code is as fast as fresh code: eight small programs (`fib`, `tak`, `ctak`,
queens, flonums, vectors, lists, a hashtable) take the same time.

Two things found on the way:

- The expander looked a top-level name up in a list, of thousands at a big
  program's top level. A table beside it (`library-label`) takes a third off
  Minlog's expansion.
- A file's `(define (f ...) ...)` didn't give its procedure its name in the Chez
  mode, whose forms are annotated: it does (`definition-name`), so it prints as
  `#<procedure f>`, as in Chez.

SBCL only: its fasls can be put one after another. Elsewhere files are
compiled as before.
