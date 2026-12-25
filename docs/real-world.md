# Real-world programs

The benchmark suites (bench/README.md) measure small programs that do one
thing. This is what programs people wrote for their own use do on
quasischeme: old and new, 150 lines to 600,000, for Chez Scheme, Guile and
Racket. Each has three separate results: whether it loads, whether it does
what its own system does, and how long it takes.

`bench/real-world/` holds what is needed to repeat it:

```sh
bench/real-world/run.py fetch              # their repositories, at the commits below
bench/real-world/run.py run                # all of them; or: run nyacc pie
bench/real-world/run.py table              # the tables here
```

`programs.toml` pins every program to a commit and gives the exact command
for each system; `drivers/` holds the few lines that start a program
without its window or its network, and mark where loading ends and running
begins. The programs are other people's code: run them where that is all
right. For the Racket ones, first
`sh utils/racket/packages.sh typed-racket math rackunit plot ...`, which
fetches the packages of Racket's main distribution.

## Results

2026-12-24, one x86-64 machine (4 cores), Chez Scheme 10.4.1, Guile 3.0.11,
Racket CS 9.3, SBCL 2.6.10. A program's own system and quasischeme run in
turn; the first run has an empty cache of its own, the others are the best
of three (two for Racket). "Run" is the program's work apart from start-up and loading.
Below 1 is faster here than on its own system.

| program | own system | works | run, ms (own / here) | ratio | load, ms (own / here) | first run, s (own / here) |
|---|---|---|---:|---:|---:|---:|
| minlog | chez | yes | 153 / 264 | 1.73 | 1,868 / 55,671 | 2.3 / 56.1 |
| nanopass | chez | yes | 49 / 1,075 | 21.86 |  /  | 3.1 / 51.2 |
| schism | chez | yes | 317 / 416 | 1.31 |  /  | 0.5 / 1.7 |
| chez-chess | chez | yes | 1,872 / 4,198 | 2.24 | 54 / 1,071 | 2.1 / 5.3 |
| little-prover | chez | yes | 356 / 1,418 | 3.99 | 46 / 822 | 0.5 / 2.7 |
| leantap | chez | yes | 83 / 295 | 3.55 |  /  | 0.1 / 1.8 |
| minikanren | chez | yes | 2,447 / 12,738 | 5.21 | 33 / 554 | 2.6 / 13.7 |
| minikanren-guile | guile | yes | 7,386 / 8,558 | 1.16 | 0 / 0 | 18.2 / 33.9 |
| guile-json | guile | yes | 3,457 / 334 | 0.10 | 0 / 0 | 8.3 / 10.3 |
| nyacc | guile | yes | 1,062 / 534 | 0.50 | 8 / 49 | 13.1 / 12.9 |
| racket-nes | racket | yes | 324 / 1,938 | 5.99 | 107 / 869 | 5.0 / 27.1 |
| tex2page | racket | yes | 1,327 / 3,298 | 2.48 | 272 / 1,882 | 3.5 / 54.8 |
| ribbit | guile | yes | 181 / 250 | 1.38 |  /  | 4.0 / 6.8 |
| sicp | chez | 1,107 of 1,108 tests | 1,279 / 619 | 0.48 |  /  | 1.8 / 33.9 |
| sicp-guile | guile | 1,107 of 1,108 tests | 471 / 495 | 1.05 |  /  | 3.3 / 24.1 |
| haunt | guile | yes | 748 / 1,039 | 1.39 | 72 / 143 | 4.7 / 14.0 |
| schemacs | guile | yes | 55,683 / 35,130 | 0.63 |  /  | 166.1 / 227.5 |

Fifteen programs, two of them on both Chez and Guile, were run here and on
their own system, and every one gives the same answers here, but for one of
SICP's 1,108 tests (below). None needed a change. RacketChess, Datalog and
racket-cas run with the same answers too; with Pie, Racklog and Redex they
are to be timed again, since the last two faults below were fixed.

The best ratios are Guile's: guile-json's tests take a tenth of
Guile's time, NYACC's C parser half. The worst are where a program calls
`eval` or runs each form once: Nanopass 22 times Chez's time, miniKanren's
tests 5. First runs are long everywhere, since everything is compiled then.

**schemacs**, an Emacs written in Guile (605,000 lines), is the largest: 47
of its 124 test files need nothing but itself (the others want a library of
its author's), and all 47 pass here as they do in Guile, 1,671 checks. Compiled, they take
35 s here and 56 s in Guile; the first time, 227 s and 166.

**Rosette**, with Z3 behind it, passes its tests of merging, terms, lists,
`verify`, `solve`, `synthesize` and `optimize` as it does in Racket.

## Where the time goes, and what would help

**Compiling is most of it.** Once it runs, quasischeme's code
takes 1.3 to 4 times Chez's time in these programs, and a tenth of
Guile's time to 1.4 times it. What sets them apart is that SBCL's `compile` takes 1 to 5 ms
for a form that Chez compiles in 0.05, and real programs compile much more
than benchmarks do: they are long, they are loaded as source, and they
call `eval`. In the order of what they would give these programs:

1. **Don't compile the resumption code till it is needed.** Minlog,
   229,000 lines that its users load as source every time, takes 56 s to
   load against 1.9 s in Chez. With `--continuations=escape` it takes 9 s:
   for full continuations each procedure that could be captured gets a
   second version that resumes it (`load-time-value (compile-lifted ...)`,
   src/continuations.lisp), compiled on its own, and hardly any of them is
   ever used. Compiling it when it is first resumed would save about five
   sixths of that load, and as much of every first run in the table.
2. **An evaluator for code that runs once.** Two thirds of Nanopass's run
   and over half of miniKanren's is `compile`, of `eval`'s argument and of
   top-level forms that run once. `QUASISCHEME_EVALUATOR=auto` interprets a
   form that makes no closure; these make closures. Turning such code into
   Lisp closures, and compiling a procedure once it has been called some
   number of times, would suit both.
3. **Keep the compiled code of files Chez programs `load`.** Of Minlog's
   56 s, 38 are in `compile` for 18,900 forms, the same ones each time.
   Guile mode now keeps such code (below), and miniKanren's tests, the same
   program in both modes, take 8 s there and 13 in Chez mode. (Done since,
   as 1 and 2 are: QSM-6.7, 6.8 and 6.9. Minlog takes 2.2 s in all from
   its second run on, as Chez does, and 12 the first time. R7RS and
   R6RS programs' code is kept too: QSM-6.15.)
4. **Ship Racket's libraries compiled.** Racket installs with its
   collections compiled. Here the first program to use `racket/base` waits
   1.5 minutes, and the first to use Typed Racket 17 more; Racket compiles
   Typed Racket from source in one.
5. **`set-box!`, `equal?`, records**: what remains of the running time is
   spread out. The Little Prover's checker spends a quarter of its time in
   `equal?` on small lists; the NES emulator is still 6 times slower than
   in Racket, in closures called through boxes and in fixnum arithmetic
   that checks its arguments.

What the benchmark suites had not shown, and is fixed:

Each has a check in contrib/cli/test.sh.

- **Nanopass**, and any library that quotes a record type or a gensym with
  a unique name (`#{record d47f...}`): each compiled library got a copy of
  its own, so a pass met "not a record of the right type"; and a
  `define-language` in a program, not a library, didn't compile. A gensym
  is now interned by its unique name, and a record type by its uid.
- **Racket's boxes.** The NES emulator spent 45% of its time in
  `set-box!`, which looked every box up in a table of immutable ones. An
  immutable box is now a type of its own, and the box operations are
  inline: 4,531 ms became 2,147.
- **Guile's scripts and loaded files are kept compiled.** Modules were;
  a script that ends in `(exit)` never was, nor a file given to `load`,
  which Guile compiles and keeps. Ribbit's compiler starts in 0.25 s, not
  6; miniKanren's tests take 8 s, not 25; guile-json's a third of a second.
- **`format` in Guile modules that don't import `(ice-9 format)`.** Once
  any module has loaded it, `~3,'0d` works in all of them, as in Guile
  (Haunt's posts, and much other code, count on it).
- **`(define-syntax (name x) body ...)`**, Chez's short form, and
  definitions inside a top-level `let-syntax` (SICP's library).
- **`(current-output-port port)`** and its like set the port, as in Chez
  (Schism).
- **`(system ...)` in Racket** always failed when the standard input was
  the process's own (TeX2page).
- **`guile -x .ss`** was accepted and ignored for modules (SICP).
- **A library with `+nan.0` in it** was compiled again in every run
  (SICP's third chapter: 5 s each time).
- **`--script /dev/stdin`** and other pipes: "NIL is not of type".
- **`QUASISCHEME_EVALUATOR=auto`** interpreted what a script `load`s, not
  only its own once-run forms.
- **Typed Racket programs compiled everything again in every run.** SBCL
  loads compiled files into a space of 160 MB, set when SBCL is built.
  Typed Racket and `math` fill it, and after that no cached file loaded: each
  module left was compiled, twice, and thrown away, a three-line typed module
  included. Racket mode's compiled files now go to the ordinary heap,
  where they run as fast.
- **One Racket program got another's constant.** The key under which
  compiled Racket code is cached left out what a quoted prefab struct
  holds, so every syntax class of one constant pattern, `(pattern (~datum
  a))`, matched the constant of the first one compiled. Pie's types, and
  much of Typed Racket's syntax, failed for it.
- **Shift-JIS** and other encodings of two to four bytes, and iconv's names
  for them, in Guile mode (schemacs).

And what isn't:

- **`(eqv? (/ 0. 0.) +nan.0)`** is `#f`: x86's own NaN has another sign bit
  than the reader's, and `eqv?` compares bits. In Chez, Guile and Racket
  every NaN is `eqv?` to every other, and so `equal?`, a key, a `memv`
  member. One of SICP's 1,108 tests fails for it.
- **`#%$syntax->src`** and a few more of Chez's internals, which the
  laqrix raytracer reads.
- **Positions in error messages**: Chez says `at line 927, char 29 of
  tests/unit-tests.ss`; one Nanopass test compares it.

## The programs

Lines are of Scheme or Racket; the year is the last commit's.

- **Minlog** (Chez, 229,000 lines, 2023, proof assistant). Expects one
  directory, loads itself as source. Everything works. Loading is the
  problem (1 above); checking the proofs is not.
- **Nanopass** (Chez, 12,000, 2026, compiler framework). R6RS libraries
  that make record types while they expand. Its tests and sample compiler
  run, but for one message that lacks a source position. Slow: a pass
  matches records by predicates called through closures, and each test
  compiles a pass.
- **Schism** (Chez, 5,700, 2021, compiler to WebAssembly). Writes the same
  361 functions, in another order: it numbers them as `map` reaches them,
  and Chez's `map` calls its procedure on a list's third element first.
- **scheme-chess** (Chez, 1,700, 2021, game). Lists of lists for a board:
  `list-ref`, `append` and `map`.
- **The Little Prover's J-Bob** (Chez, 2,200, 2015, proof checker).
  `equal?` and quoted lists.
- **alphaleanTAP** (Chez, 1,000, 2024, theorem prover) and
  **faster-miniKanren** (Chez and Guile, 5,600, 2026, logic language).
  Closures over closures; and their tests, compiled one by one (2 above).
- **SICP** (Chez and Guile, 12,400, 2025, teaching). One macro holds each
  section; threads, timers, streams, compilers and register machines.
- **guile-json** (Guile, 2,700, 2026, data format). `test-assert` forms,
  compiled one by one.
- **NYACC** (Guile, 48,000, 2026, parser generator). Its C99 parser reads
  and prints 400 functions faster here than in Guile: the parser is a
  table walked by one loop.
- **Ribbit** (Guile, 30,500, 2026, compiler). One script; the same Python
  comes out.
- **Haunt** (Guile, 3,000, 2025, static site generator). Builds a
  blog of 240 posts from SXML, HTML and Texinfo, with its feeds.
- **racket-nes** (Racket, 14,700, 2025, game console emulator). The
  processor, picture and sound units run without the window. All state is
  in boxes and byte strings; interpreting one instruction is a `case` over
  256 opcodes, each a closure.
- **RacketChess** (Racket, 4,900, 2021, game). Fixnums, byte strings and
  macros; needs Typed Racket for `math/base`.
- **Pie** (Racket, 8,000, 2021, dependently typed language). Its type
  checker's tests.
- **racket-cas** (Racket, 8,800, 2024, computer algebra). `math-match` on
  lists, `equal?` tables.
- **Datalog** (Racket, 3,100, 2022) and **Racklog** (Racket, 4,900, 2025),
  logic languages, the second by `call/cc`.
- **TeX2page** (Racket, 15,000, 2026, document converter). One module of
  12,400 lines, a character reader and hundreds of mutable globals.
- **synth** (Racket, 600, 2014, audio). Typed arrays of samples behind
  closures.
- **Rosette** (Racket, 45,000, 2026, solver-aided language). Its tests of
  symbolic data, with z3 as a separate process.
- **Redex's R6RS semantics** (Racket, 2026): the report's formal
  semantics, as 333 reductions.

## What else there is

84 projects are fetched and pinned; these are the ones not measured yet.

**Need a library their own files list**, from elsewhere than Racket's main
distribution (none is installed yet):

| project | what it is | needs |
|---|---|---|
| frog, markdown | static blog, Markdown parser (Racket) | parsack, threading-lib, find-parent-dir, reprovide-lang-lib |
| pollen | book publishing (Racket) | txexpr, sugar, rackjure |
| fmt | Racket code formatter | pretty-expressive |
| chez-scmutils | scmutils, the MIT mechanics system, for Chez | chez-srfi (Akku) |
| dataframe, chez-stats | data tables, statistics (Chez) | chez-srfi, SLIB's format (Akku) |
| scheme-langserver | language server (Chez) | ten Akku packages |
| guile-png, guile-ics | images, calendars (Guile) | guile-smc, guile-zlib |
| jolt | a Clojure on Chez, 230,000 lines | irregex (a submodule) |
| Harlan | GPU language's compiler (Chez) | elegant-weapons (a submodule) |

**Written for one implementation's internals:**

- **Cyclone's compiler**: Cyclone's own `define-c` and `Cyc-*` primitives.
- **Zabavno** (a PC emulator in Scheme): its machine-code library.
- **laqrix's raytracer**: Chez's `#%$syntax->src`.
- **fibers** (Guile): its C library over epoll.
- **Stalin**: Scheme->C's records and `define-macro`; a shim is possible.
- **whalesong**, **larceny**: build themselves by their own tools.

**Programs with a window or a sound card**, whose core could run alone:
2048, the game of life, a 6502 with its picture unit, scheme-lib
(raylib games). The first three open a window as they load.

**To come**: Typed Racket checking its own library, Scribble rendering a
manual, Rhombus, Barliman, urlang, dssl2, cur, artanis, skribilo,
lokke, guilescript, edward, r7rs-swank, SALT, Guix and LilyPond
(both run already; docs/guile.md), GnuCash's reports, TeXmacs, Maxima-like
JACAL with SLIB, Mes.

**schemacs**, an Emacs in Guile (605,000 lines), is under way: 45 of its
124 test files need nothing but itself, and of those the text buffer's and
the data structures' pass here as in Guile. The rest need a library of its
author's (`scheme-utils`). Its window, on GTK, is left out.
