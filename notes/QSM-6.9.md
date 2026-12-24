# QSM-6.9: Compiled code of files Chez programs `load` is kept

- **Status:** in progress: libraries done, loaded files to do
- **Builder:** Claude

## Libraries that weren't kept

Nanopass's tests took as long on every run, though libraries are compiled
into a cache. Two things kept its libraries out, and with them every library
built on them:

- A folded `(void)` is the unspecified object as a constant, which
  `write-compiled-library` printed as `#{Unspecific}`, unreadable.
  `printable-constants` (`src/library-cache.lisp`) prints the four unique
  objects as `#.` and their variables, as it did NaNs.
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
