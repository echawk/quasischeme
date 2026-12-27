# Configuring Quasischeme

Everything Quasischeme reads from its environment, by mode. Settings are
read when a program starts, not when `bin/quasischeme` is built, unless
noted. Command-line options are in `bin/quasischeme --help`. Mode-specific
guides: docs/guile-guide.md, docs/racket-guide.md, docs/chez.md.

Where files go, by default:

| what | where |
|---|---|
| compiled R6RS/R7RS/Chez libraries | `~/.cache/quasischeme/libraries/` (`$XDG_CACHE_HOME` if set) |
| Guile's compiled modules | `~/.cache/quasischeme/guile/` |
| Racket's compiled linklets, `.zo` files, saved image | `~/.cache/quasischeme/racket/` |
| the REPL's history | `~/.local/state/quasischeme/` (`$XDG_STATE_HOME`) |

Each cache is keyed by the build of Quasischeme that wrote it, so a
rebuild from changed sources starts afresh. Old generations are pruned.

## Every mode

| variable | values | default | effect |
|---|---|---|---|
| `QUASISCHEME_HOME` | root directory containing `src/srfi/` | the installed executable's directory or its parent, then the build tree | set the root for bundled Scheme sources and default mode-specific paths |
| `QUASISCHEME_LIBRARY_PATH` | directories, `:`-separated | | searched for libraries before `-L` directories |
| `QUASISCHEME_LIBRARY_CACHE` | `0`, `no`, `off` | on | turn off the compiled-library cache, and that of the code of programs run from files and of files Chez programs load (docs/chez.md) |
| `QUASISCHEME_LIBRARY_CACHE_DIRECTORY` | a directory | see above | where compiled libraries (and, beside them, Racket's cache) go |
| `QUASISCHEME_THREAD_STACK_SIZE` | megabytes | 32 | control stack of each thread a program makes (the main thread's is 256 MB) |
| `QUASISCHEME_NURSERY` | kilobytes | see effect | how much is allocated between garbage collections. By default, on Linux half of what the last collection left, but at least 64 MB and at most 400 MB, or a tenth of the heap if that is less; elsewhere that most. A smaller one uses less memory |
| `QUASISCHEME_COMPACT_STRINGS` | a length, or `0` | `256` | the length from which a new string of ASCII takes one byte a character ([compact-strings.md](compact-strings.md)); `0` for none. SBCL only |
| `QUASISCHEME_EVALUATOR` | `compile`, `auto`, `interpret` | `compile` | how top-level forms run: compiled by SBCL, interpreted when they make no closure, or always interpreted (docs/optimizations.md, "Interpreting instead of compiling") |
| `TERM` | `dumb` | | `dumb`: no line editing at the REPL |
| `COLUMNS` | a number | the terminal's | the REPL's width when the terminal won't say |

An empty `QUASISCHEME_HOME` uses automatic discovery. If a nonempty
setting lacks `src/srfi/`, the command exits with a diagnostic.
`quasischeme -V` reports the resolved `install-dir` and the
`git-commit` of the build. Source distributions without Git metadata
report `"unknown"` for the commit.

If a compiled library cannot be loaded, QuasiScheme expands it from
source and replaces the cache file after a successful build.

## Speed

| variable | values | default | effect |
|---|---|---|---|
| `QUASISCHEME_OPTIMIZE` | `0`, `1`, `2` | `2` | the optimizer: `0` off, `1` cp0 only, `2` cp0 and cptypes. A level other than 2 is part of the library cache's key |
| `QUASISCHEME_CPLETREC` | `0` | on | turn off cpletrec |
| `QUASISCHEME_FLONUM_VERSIONS` | `0` | on | turn off cptypes's copies of loops and procedures for flonum arguments |
| `QUASISCHEME_FLONUM_EXPRESSIONS` | `0` | on | turn off its expressions made twice, for flonums and for anything |
| `QUASISCHEME_INTEGER_RANGES` | `0` | on | turn off its working out what an integer can be from arithmetic and comparisons |
| `QUASISCHEME_FIXNUM_VERSIONS` | `0` | on | turn off its copies for a parameter stepped by a constant, for fixnums |
| `QUASISCHEME_LIBRARY_INLINES` | `0` | on | turn off inlining across libraries and of R6RS record operations (src/cplibrary.lisp) |
| `QUASISCHEME_MODCONS` | `0` | on | don't make loops of recursion that builds a list (src/cpmodcons.lisp) |
| `QUASISCHEME_UNPACK` | `0` | on | don't make versions of loops that work on unboxed copies of vectors of flonums (src/cpunpack.lisp) |
| `QUASISCHEME_SPECIALIZE` | `0` | on | turn off copies of a procedure for the procedures passed to it (src/cpspecialize.lisp), and inlining of procedures that calls return |
| `QUASISCHEME_CPDX` | `0`, `closures`, `rest` | both | which closures and rest lists may go on the stack |
| `QUASISCHEME_FAST` | `0` | on | turn off the SBCL fast layer (src/sbcl-vops.lisp, src/sbcl-vops-x86-64.lisp: stack sites, fixnum addition, deep self-recursion, frame pointers; SBCL on arm64 and x86-64) |
| `QUASISCHEME_STACK_SITES` | `0` | on | turn off only its stack sites (docs/continuations.md) |
| `QUASISCHEME_FIXNUM_VOPS` | `0` | on | turn off only its addition and subtraction on tagged fixnums |
| `QUASISCHEME_FRAME_POINTER` | `0` | on | turn off only its frame pointers computed after a local call |
| `QUASISCHEME_SELF_CALLS` | `0` | on | turn off deep self-recursion without the return-address stack (docs/optimizations.md) |
| `QUASISCHEME_TAIL_CALLS` | a number, or `0` | `400` on ECL and ABCL, else `0` | how many tail calls of procedures not known in advance may leave a frame on the stack before it's emptied (docs/portability.md); `0`: any number |
| `QUASISCHEME_LAZY_RESUMPTION` | `0` | on | compile a procedure's code for resuming its frames with the procedure, not when one is first resumed |
| `QUASISCHEME_LAZY_PROCEDURES` | `0` | on | compile a top-level procedure as it's defined, not when it's first called (SBCL, CCL and ABCL; the build sets it for what the program holds) |
| `QUASISCHEME_SITE_CLOSURES` | `1` | off | a capture site's body as a closure, as before October 2026 |
| `QUASISCHEME_CLOSED_WORLD` | `0` | on | in `--compile` executables, don't bind a script's never-assigned procedures as one `letrec` |

`--continuations=escape`, a command-line option, compiles with
escape-only continuations: a little faster where unknown procedures are
called in loops, but a continuation can't be re-entered after its
`call/cc` returns.

## Guile (`--guile`)

| variable | values | default | effect |
|---|---|---|---|
| `GUILE_LOAD_PATH`, `GUILE_LOAD_COMPILED_PATH` | directories | | as in Guile |
| `GUILE_SOURCE_DIR` | a directory holding `ice-9/boot-9.scm` | found from `guile` | Guile's Scheme sources |
| `QUASISCHEME_GUILE_GO` | `user`, `guile`, `all` (`1`), comma-separated | unset | which modules load from `.go` bytecode, on the VM, rather than compiling their source natively: your own (from `GUILE_LOAD_COMPILED_PATH` and Guile's ccache), Guile's, or both |
| `QUASISCHEME_GUILE_VM_BACKEND` | `vop`, `jit`, `aot`, `interpret` | `vop` on SBCL (arm64, x86-64), else `jit` | how bytecode runs |
| `QUASISCHEME_GUILE_JIT` | `0` | on | `0`: interpret bytecode |
| `QUASISCHEME_GUILE_JIT_THRESHOLD` | a number | 20 | jumps to an instruction before its region is compiled; `0` compiles all |
| `QUASISCHEME_GUILE_COMPILER` | `native`, `vm`, `vm-source` | `native` | what Guile's `compile` to `value` uses |
| `QUASISCHEME_GUILE_UNITS` | `0` | on | `0`: compile each top-level form of a file apart, rather than its definitions together |
| `QUASISCHEME_GUILE_CACHE` | `0`, `no`, `off` | on | turn off the compiled-module cache |
| `QUASISCHEME_GUILE_CACHE_DIRECTORY` | a directory | see above | the compiled-module cache |
| `QUASISCHEME_GUILE_TRACE_THROWS` | `1`, `backtrace`, `backtrace:KEY,...` | off | print Guile throws as they happen |

Embedded libguile (docs/libguile.md): `QUASISCHEME_LIBGUILE`,
`QUASISCHEME_GUILE_CORE`, `QUASISCHEME_LIBSBCL`, `QUASISCHEME_HEAP`
(default 8GB), `GUILE_EXTENSIONS_PATH`, and for debugging
`QUASISCHEME_LIBGUILE_TRACE`, `QUASISCHEME_LIBGUILE_TRACE_AFTER` and
`QUASISCHEME_LIBGUILE_PROFILE`.

## Racket (`--racket`)

| variable | values | default | effect |
|---|---|---|---|
| `PLTCOLLECTS` | directories | the source tree's `racket/collects` | the collection directories, replacing the default |
| `QUASISCHEME_RACKET_SOURCE` | a directory | `build/external/racket/` | Racket's source tree |
| `QUASISCHEME_RACKET_STRATEGY` | `linklet`, `cs`, `hybrid` | `linklet` | only `linklet` runs today |
| `QUASISCHEME_RACKET_CORE` | `0`, `no`, `off` | on | don't save or use the image with the expander instantiated |
| `QUASISCHEME_RACKET_PRELOAD` | module names, space-separated | `racket/base racket` | modules held in that image |
| `QUASISCHEME_RACKET_ZO` | `0`, `no`, `off` | on | write no `.zo` files |
| `QUASISCHEME_RACKET_SAFE_IMPORTS` | `0` | on | no cross-linklet analysis of which imports can't capture |
| `QUASISCHEME_RACKET_INTERPRET` | `1` | off | interpret the expander's quick linklets, as Racket CS does |
| `QUASISCHEME_RACKET_REGEXP` | `native` | Racket's regexp layer | the older cl-ppcre regexps |
| `QUASISCHEME_RKTIO_DIRECTORY` | a directory | `build/external/rktio/` | where librktio is |
| `PLT_ERROR_PRINT_CONTEXT_LENGTH` | a number | 16 | `error-print-context-length` |
| `TMPDIR`, `LC_ALL`, `LC_MESSAGES`, `LANG` | | | `(find-system-path 'temp-dir)`, `system-language+country` |

## Chez (`--chez`)

Chez mode has no settings of its own beyond the library cache's. Its
`(getenv NAME)` reads the environment. docs/chez.md has its options.

## Debugging and measuring

| variable | effect |
|---|---|
| `QUASISCHEME_CHECK_CORE=1` | check that each form a front end hands the back end is core Scheme (docs/core-language.md), and signal an error naming the bad part if it isn't. Libraries already in the compiled-library cache aren't expanded, so aren't checked: add `QUASISCHEME_LIBRARY_CACHE=0` |
| `QUASISCHEME_WARN_INTERPRETED=1` | say on standard error when a piece of code can't be compiled and runs interpreted instead, with the compiler's error. The program's results are the same, only slower |
| `QUASISCHEME_OPTIMIZE_TRACE=1` | print each core form before and after the optimizer |
| `QUASISCHEME_OPTIMIZE_STATS=1` | print the optimizer's statistics at exit |
| `QUASISCHEME_RACKET_STATS=1` | print linklet lowering and compile times at exit |
| `QUASISCHEME_RACKET_BACKTRACE=1` | print Lisp backtraces of internal errors in Racket mode |
| `QUASISCHEME_RACKET_TRACE_STRUCT=NAME` | a backtrace when the struct type NAME is made |
| `QUASISCHEME_SYMBOL_SWEEP=N` | symbols interned between sweeps of unused ones (default 100000) |

At the REPL, `,lisp EXPR` shows the Lisp an expression or procedure
compiles to, `,asm EXPR` its machine code, and `,time EXPR` its cost.
To profile, load SBCL's profiler from a small ASDF system with
`-l SYSTEM` (docs/racket.md and docs/optimizations.md show how it was
done).
