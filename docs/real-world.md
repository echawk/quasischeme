# Real-world programs

The benchmark suites (bench/README.md) measure small programs that do one
thing. This is what programs people wrote for their own use do on
quasischeme: old and new, 150 lines to 690,000, for Chez Scheme, Guile and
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

2026-12-27, one x86-64 machine (4 cores), Chez Scheme 10.4.1, Guile 3.0.11,
Racket CS 9.3, SBCL 2.6.10. A program's own system and quasischeme run in
turn; the first run has an empty cache of its own, the others are the best
of three, or of two for the longest. "Run" is the program's work apart from start-up and loading.
Below 1 is faster here than on its own system.
The Racket programs' build, but for DSSL2's, is from before compact strings
(QSM-0.53).

| program | own system | works | run, ms (own / here) | ratio | load, ms (own / here) | first run, s (own / here) |
|---|---|---|---:|---:|---:|---:|
| minlog | chez | yes | 175 / 231 | 1.32 | 2,027 / 1,715 | 3.5 / 15.5 |
| nanopass | chez | yes | 60 / 790 | 13.22 |  /  | 4.0 / 43.7 |
| schism | chez | yes | 357 / 462 | 1.29 |  /  | 1.5 / 1.6 |
| chez-chess | chez | yes | 1,990 / 3,582 | 1.80 | 58 / 61 | 2.4 / 4.1 |
| little-prover | chez | yes | 394 / 1,634 | 4.15 | 51 / 32 | 0.5 / 2.6 |
| leantap | chez | yes | 101 / 92 | 0.91 |  /  | 0.2 / 1.1 |
| minikanren | chez | yes | 2,831 / 3,337 | 1.18 | 39 / 41 | 3.2 / 7.4 |
| minikanren-guile | guile | yes | 6,726 / 8,088 | 1.20 | 0 / 0 | 17.2 / 29.1 |
| guile-json | guile | yes | 3,280 / 231 | 0.07 | 0 / 0 | 7.0 / 9.8 |
| nyacc | guile | yes | 842 / 430 | 0.51 | 9 / 36 | 12.5 / 9.9 |
| racket-nes | racket | yes | 484 / 2,394 | 4.95 | 111 / 365 | 9.8 / 21.3 |
| racket-chess | racket | yes | 2,918 / 8,600 | 2.95 | 505 / 1,624 | 12.6 / 48.7 |
| pie | racket | yes | 163 / 440 | 2.70 | 566 / 1,711 | 41.1 / 191.6 |
| racket-cas | racket | yes | 148 / 394 | 2.67 | 686 / 1,858 | 9.3 / 178.4 |
| datalog | racket | yes | 172 / 477 | 2.78 | 341 / 1,262 | 5.8 / 57.6 |
| tex2page | racket | yes | 1,503 / 3,120 | 2.08 | 235 / 787 | 3.7 / 17.9 |
| ribbit | guile | yes | 91 / 187 | 2.05 |  /  | 4.0 / 6.4 |
| synth | racket | yes | 6,768 / 7,882 | 1.16 | 1,617 / 4,873 | 268.6 / 1,198.9 |
| racklog | racket | yes | 3,206 / 5,321 | 1.66 | 287 / 848 | 5.7 / 22.0 |
| sicp | chez | 1,107 of 1,108 tests | 1,252 / 405 | 0.32 |  /  | 1.3 / 23.7 |
| sicp-guile | guile | 1,107 of 1,108 tests | 315 / 408 | 1.30 |  /  | 2.2 / 18.8 |
| rosette | racket | yes | 685 / 1,353 | 1.98 | 400 / 1,422 | 7.4 / 90.0 |
| redex | racket | yes | 6,328 / 9,706 | 1.53 | 1,090 / 3,395 | 57.7 / 332.7 |
| haunt | guile | yes | 762 / 743 | 0.98 | 71 / 82 | 4.3 / 11.9 |
| schemacs | guile | yes | 41,140 / 23,106 | 0.56 |  /  | 172.7 / 231.5 |
| barliman | chez | yes | 23,377 / 26,674 | 1.14 | 249 / 179 | 25.6 / 30.3 |
| dataframe | chez | yes | 853 / 2,073 | 2.43 |  /  | 1.5 / 3.5 |
| scmutils | chez | yes | 3,862 / 21,472 | 5.56 | 7,242 / 222 | 11.5 / 52.5 |
| harlan | chez | yes | 1,643 / 8,190 | 4.98 |  /  | 11.3 / 163.8 |
| guile-smc | guile | yes, in another order | 557 / 725 | 1.30 |  /  | 11.2 / 32.5 |
| guile-png | guile | yes | 3,037 / 3,729 | 1.23 | 40 / 235 | 15.4 / 37.9 |
| markdown | racket | yes | 1,154 / 3,972 | 3.44 | 342 / 1,118 | 4.4 / 37.2 |
| fmt | racket | yes | 1,906 / 12,704 | 6.66 | 292 / 1,091 | 5.5 / 46.3 |
| scheme-to-c | chez | yes | 1,868 / 1,914 | 1.02 |  /  | 6.6 / 30.8 |
| mescc | guile | yes | 1,386 / 1,102 | 0.79 | 14 / 81 | 23.9 / 24.6 |
| schelog | racket | yes | 1,950 / 3,990 | 2.05 | 377 / 323 | 2.8 / 11.8 |
| eopl3 | racket | yes | 43,337 / 42,824 | 0.99 |  /  | 49.2 / 294.9 |
| scribble | racket | yes | 1,350 / 4,768 | 3.53 | 2,536 / 5,850 | 51.1 / 562.4 |
| dssl2 | racket | yes | 385 / 1,040 | 2.70 | 493 / 36,991 | 68.5 / 495.0 |
| guile-flac | guile | yes | 699 / 1,024 | 1.46 | 15 / 56 | 7.1 / 11.6 |
| guilescript | guile | yes | 644 / 2,883 | 4.48 | 1 / 1 | 2.3 / 33.0 |
| swank | guile | yes | 474 / 1,901 | 4.01 | 28 / 83 | 3.8 / 27.8 |
| jscreme | guile | yes | 390 / 942 | 2.42 | 31 / 63 | 1.0 / 1.8 |
| artanis | guile | yes | 13,182 / 15,593 | 1.18 | 92 / 2,036 | 45.2 / 83.1 |
| typed-racket | racket | yes | 36,568 / 17,889 | 0.49 | 472 / 540 | 33.7 / 169.7 |
| rhombus | racket | yes, but for a weak map after a collection | 7,445 / 13,896 | 1.87 | 758 / 1,208 | 149.6 / 892.3 |

All 46 load, run to their end and give their own system's answers, but for
one of Rhombus's checks (a weak map's entry that a collection leaves) and
one of SICP's 1,108 tests;
guile-smc prints its answers in another order. By the time a program works, once its code has been
compiled and kept (geometric means of the ratios):

| own system | programs | run | faster here | whole process | first run |
|---|---:|---:|---:|---:|---:|
| Chez | 13 | 1.91 | 2 | 0.99 | 4.1 |
| Guile | 15 | 1.13 | 5 | 1.19 | 2.4 |
| Racket | 18 | 2.20 | 2 | 2.43 | 6.2 |
| all | 46 | 1.70 | 9 | 1.50 | 4.0 |

What stands out:

- **Faster here**: programs whose time goes to one loop over tables, lists
  or strings: guile-json's reader (a tenth of Guile's time), NYACC's C
  parser, Guile-Emacs's Lisp, MesCC. Of the Racket programs, two that spend it
  in the macro expander or in many small modules (Typed Racket's checker, the
  EOPL book) take no longer than in Racket.
- **Slowest**: Nanopass's tests, scmutils and Harlan against Chez; fmt and
  racket-nes against Racket; GuileScript and Swank against Guile. Each is
  explained below.
- **The first run** is dear everywhere (last column), most of all where a
  program brings many modules of Racket's libraries: 5 to 20 minutes for
  Synth, Scribble and Rhombus. Later runs find that code kept.
- **The whole process**, loading included, takes as long as in Chez for Chez's
  programs: they are loaded as source there each time, and from their kept
  code here (Minlog, scmutils, SICP).

## Where the time goes, and what would help

**Compiling is most of it**, though much less than it was when this
survey began. SBCL's `compile` takes 1 to 5 ms for a form that Chez
compiles in 0.05, and real programs compile much more than benchmarks do:
they are long, they are loaded as source, and they call `eval`. Four
changes have come of that so far:

- The second version of each procedure, with which it resumes in a full
  continuation, is compiled when a continuation needs it (QSM-6.7).
- A procedure in code that is loaded as source is compiled when it's first
  called (QSM-6.8). With the two, Minlog, 229,000 lines that its users load as
  source every time, went from 56 s to 12.
- The compiled code of a Chez program's files, its top-level forms and its
  `eval`s is kept and found again (QSM-6.9 and before), as Guile mode's
  is. From the second run on, Minlog takes 2.0 s (Chez: 2.3), and
  Nanopass's tests 13 times Chez's time, from 22.
- The image itself holds nothing left to compile: each script waited 1.4 s
  for that.

What would help most now:

1. **The first run.** Whatever is kept has to be compiled once, in full:
   44 s for Nanopass's tests, 164 for Harlan, against
   4.0 and 11 in Chez. A small module's time goes to
   SBCL's `compile-file`; less code for the same program would help most.
2. **Ship Racket's libraries compiled.** Racket installs with its
   collections compiled. `sh utils/racket/compile.sh --typed` compiles them
   here, ahead of the first program: eight minutes for `racket`, fifteen
   more for Typed Racket and `math`, which Racket compiles from source in
   one or two (QSM-6.10, QSM-6.11). The first runs of the table's Racket
   programs begin with that done.
3. **Loading compiled Racket code**: about three times Racket's time, from
   five to eight, since a module's linklets are read at once, and only
   what they hold is looked up (QSM-6.19). Thousands of SBCL's files are
   still read where Racket maps a few.
4. **Racket's running time** is mostly two to four times Racket's own. What
   remains, in the chess engine and the NES emulator, is calls of
   procedures that aren't known as they're compiled: a full call here
   saves what a continuation would need (`src/continuations.lisp`), and a
   struct's field read from another module is such a call.
5. **`equal?`, records and closures** in Chez's programs: the Little
   Prover's checker spends a quarter of its time in `equal?` on small
   lists; Barliman's search, 20 s of closures and association lists,
   1.1 times Chez's time.
6. **Guile's loops**: `while`, `do-ec` and parameters make a prompt, a
   closure or a call for each turn (Guile-FLAC takes 1.5 times Guile's
   time).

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
- **Guile programs that use GOOPS did all arithmetic by full calls.** Once
  `(oop goops)` is loaded, a method can be added to `+`, so each `+`, `<`,
  `vector-ref` and `length` compiled after that was a call of the root
  variable's procedure. The fixnum and flonum cases are in line again, and
  the rest calls the variable, as Guile's own code does. The class of an
  object is found without a hash table, a generic function is its
  dispatcher and not a call of it, and a mutable bytevector is told from a
  literal by a bit in its header. Guile-PNG went from 10.1 s to 4.4 (Guile:
  3.3), a call of a method from 74 ns to 48, a getter from 66 to 43.
- **A prompt's default handler in Racket**, for a tag of the program's own,
  returned the thunk it was given and didn't call it (Racklog's answers
  were procedures).
- **C extensions for Guile on Linux.** Loading our libguile ran out of
  stack: the collector scanned past the end of the stack that SBCL makes
  for its main thread. An extension that lacks a symbol it never calls now
  loads, as in Guile, and `load-extension` of a file that isn't there is an
  error (Lokke).
- **`display` of a GOOPS object** called its `write` method.
- **Chez's records** are written with their type's unique name,
  `#[#{point k9...-0} 1 2]`, and so can be read again (dataframe keeps its
  files so); a generative type has a uid, a gensym; an opaque record is
  `#<name>`. **`#:name`** is a gensym, not a Lisp keyword.
- **`(system ...)` and `process` in Chez mode** started the command with no
  environment (scheme-to-c, whose compiler `gcc` wasn't found).
- **A library that quotes the unspecified value**, as one does after
  `(void)` or a one-armed `if` has been folded, couldn't be written to the
  cache and was compiled again in every run (Harlan's passes, Nanopass's
  parser).
- **`number->string` in Chez mode** writes `1000000000.0` and `1e10`, as
  `display` did, not `1.0e9` (the C++ that Harlan writes).
- **Racket's `call/cc`** is delimited by a prompt, and each one copied all
  the frames inside it, and copied them again when it was entered. It
  copies what is new since the last, as Chez mode's does: Schelog, which
  backtracks through `call/cc`, went from 18.0 s to 4.5.
- **Marks in Chez mode**: each continuation was put into a locked weak
  table with its frame's marks, though it had none (Harlan's `match` calls
  `call/cc`; a seventh of its time).
- **Deep recursion in Racket mode** ended half a million calls deep, since
  the image it runs in was saved with a thread's stack for its main one.
  Now it's about 20 million, in a gigabyte; Racket's own goes on until
  memory ends (one EOPL solution counts to 3.6 million by recursion).
- **`display` and `pretty-print` in Chez mode** wrote `(quote a)`, where
  Chez writes `'a` (scheme-to-c's messages); `write` gives `(quote a)` in
  both.
- **A `car` of something else in Racket mode** raised "contract violation"
  with no name; it's "car: contract violation" now, as rackunit's
  `check-exn` patterns expect.
- **Every script waited 1.4 s** for a few forms of the runtime that were
  still to be compiled when the image was saved. None are left.
- **Racket's `current-directory`** kept a relative path as given, so that a
  second one was looked for in the wrong place (EOPL's test runner).
- **`spawn` and the standard ports in Guile mode**: a child gets the
  program's environment, and `(fileno (current-output-port))` is 1 (Potato
  Make).
- **Loading compiled Racket code.** A linklet that quotes a gensym, as
  `class` and `match` make them, had no key in its `.zo`, and was read,
  hashed and looked up by its text at every start: half of loading
  `racket`. It starts in 0.8 s where it took 1.5 (Racket: 0.55).
- **Racket modules of more than some hundred lines.** They're compiled form
  by form, and each use of a variable of the module's was a call, and so
  was each field of a struct. Both are in line now.
- **Calls with keywords in Racket mode** took the general way, through
  `keyword-apply`'s tables, for a procedure the module doesn't export: the
  code asks whether it may have been redefined, and the answer was always
  yes. It's settled as it's compiled. With the two before, Markdown's
  parser went from 7.9 s to 4.
- **Thread cells** were in a weak table of each thread's; the first thread
  to set one now finds its value in the cell.
- **A Racket variable used before its definition**, a module's or a
  `letrec`'s, is an error that names it; it was an internal value.
- **`regexp-match` on an input port** where Racket's own regexp code
  hasn't been extracted (it takes a Racket to do that) was an error
  (Scribble's lexers).
- **`(fx+ a b c)`** and its like were calls that folded a list.
- **A Guile procedure made inside another** (a `lambda*`, the body of a
  `while`) was looked up in a table, or entered in one, each time it was
  made. Its properties are its code's now (Guile-FLAC, a fifth of its time).
- **Guile's typed arrays** compared their type's name with each name in a
  list at each reference.
- **`(dynamic-link "libnss3")`** failed where Guile isn't installed under
  the directory of its sources (Artanis).
- **A Guile socket or pipe** has the name Guile gives its port
  (`socket`, `read pipe`), by which Artanis tells a client from a test; and
  `(current-filename)` works.
- **A Racket module that quotes a fresh name** (`class`, `match`) was
  compiled in memory at its first run and, for the cache, again at its
  second. What is run now is what was written.
- **Racket mode's saved start-up image** wrote to the cache of the run that
  made it, and looked there.
- **Big procedures.** SBCL can leave its constraint propagation out, as big
  forms need, but then never comes back to the transforms that wait for
  it: a type test or a vector reference stayed a call, or stopped the
  compiler, and the second try, with the pass, took minutes and gigabytes.
  Rhombus ran out of memory after 16 minutes, and fmt and Synth took more
  than 15 minutes to start for the first time. The pass is skipped now, and what waits for it isn't.
- **`eval` in an environment** made the table of its names anew at each call,
  looking for each of them in a list: with scmutils's 5,000, 40 ms a call,
  and its simplifier calls `eval` for each expression. One of its example
  files took 20 minutes, and takes 6 s (Chez: 13, from source).
- **`file-position` of a Racket port made with `make-input-port`** stood
  still when the port has a procedure for peeking. Rhombus's reader counts
  by it.
- **What scmutils asks of Chez**: an empty tail matched by a pattern
  variable is `()`; a library may export a name twice; the later of two
  import sets wins in `environment`, and the first in an `import` at top
  level; `inspect/object` says what parameters a procedure takes;
  `waiter-write` sets how the REPL prints; a macro isn't a top-level
  variable.
- **`errorf`'s condition** holds the format string and its arguments, as
  Chez's, and not the text made of them.
- **`case-lambda` clauses** that no call reaches are dropped, and one that's
  alone is a plain procedure (chez-mit's `define*` writes each twice).
- **A changed copy of a guarded Racket hash table** (`hash-set` on what
  `impersonate-hash` or `chaperone-hash` made) lost its impersonator
  properties. Rhombus tells its kinds of map by one.
- **Guile's `interaction-environment`** is the current module; it was a
  Lisp object that `module-for-each` refused. And `car` is named `car`,
  not `first`, after `(srfi srfi-1)` is loaded (r7rs-swank).
- **Chez's words for errors**, which programs show and compare: `5 is not a
  pair`, `10 is not a valid index for #(1 2)`, `attempt to apply
  non-procedure 5`, when a handler displays them too; and `#<eq
  hashtable>`. A string was called a vector in some.
- **A Racket hash table as a key** had its size for a hash code. The
  expander and Typed Racket keep sets of scopes and of facts in such
  tables, so a table of thousands was a list to look through. Its entries
  count now, two tables made from one another are compared only where they
  differ, and an object's `eq?` hash is kept in the object. Typed Racket's
  checker takes a quarter less time.
- **Racket's error messages** go through the program's own adjusters and
  printers (`current-error-message-adjuster`, `global-port-print-handler`),
  name the procedure called with the wrong number of arguments and what it
  takes, and a struct's accessor (`P-x`, where it was `P-ref`). Rhombus puts
  Racket's errors in its own words by them.
- **`""` written in a Racket program** could be changed; Rhombus tells its
  strings by that.
- **A wrapped Racket procedure** (`chaperone-procedure`, a contract's) had
  no name; it has that of what it wraps, by which Scribble renames its
  lexers.
- **Racket's `copy-file`** didn't work at all since version 9 gave it
  permissions, and like `rename-file-or-directory` it replaced a file that
  exists without being told to. Files' errors are Racket's now, with its
  words, `errno` and exception types.
- **`[[:space:]]` in a Racket pattern** was no class where Racket's own
  regexp layer isn't extracted: Scribble's manual lost its tables of
  examples.
- **Racket's symbols** had bars that Racket doesn't write (`|10pt|`,
  `|#%module-begin|`).
- **Two Racket linklets that differ only in a long constant**, or in one that
  the program's own print handler writes alike, were taken for the same code
  in the cache. DSSL2's modules got `#:and-then` for `#:->`.
- **A function that a contract wraps** said that it took any number of
  arguments (DSSL2).
- **The value of an assignment** to a variable that a continuation may see was
  the variable's box, `(3)`, in Racket mode.
- **A Chez file's procedures were compiled again on every run**, from
  December 25: those compiled when first called were given no key to keep
  their code by. Minlog takes 2.0 s, from 9.2 (Chez: 2.3), and scmutils and
  Barliman a little less than before.
- **Racket's `equal-always?` hash tables** were `equal?` ones, and said so;
  Rhombus's maps are of that kind, and printed as another. A weak table is
  written `#<hash>`, and a lambda bound to a variable that the expander
  renamed keeps its own name (`Loc.x`, not `Loc.x_12995`).
- **Chez's `pretty-print`** wrote one line; it is Chez's own now. Chez's
  sources, read and printed by both, also showed that `|\|` and `{` weren't
  read as symbols, that `record-case` refused a clause that takes the rest of
  an improper list, and that a few characters weren't written by number.

And what isn't:

- **`#%$syntax->src`** and a few more of Chez's internals, which the
  laqrix raytracer reads.
- **Positions in error messages**: Chez says `at line 927, char 29 of
  tests/unit-tests.ss`; one Nanopass test compares it.
- **Exact zeros and ones in Chez's arithmetic**: `(/ 0 2.5)`, `(* 0 2.5)`,
  `(expt 1 3/2)` are exact there, and `(expt 9/4 1/2)` is 3/2. One of
  chez-stats's 162 tests.
- **`(interaction-environment env)`** and `copy-environment`: Chez's top
  level can be changed for another; here there is one.
- **Guile's `compile-file`** runs Guile's compiler, from its Scheme
  sources, to make Guile's bytecode, which then runs on a virtual machine
  here: two minutes for a one-line file. Lokke, a Clojure on Guile, compiles
  every namespace through it.
- **A Guile procedure is written with `_` for its arguments' names.**
- **A Racket continuation entered again** keeps the marks of a
  `parameterize` it then leaves, and runs a module's later expressions
  again up to the one that entered it (QSM-6.23).
- **Racket's error messages for a bad index** lack the procedure's name:
  "contract violation" for "vector-ref: index is out of range".
- **The order of evaluation** is another one than Chez's, as any Scheme may
  have it: `map` starts at the first element here, and at the third in
  Chez. 8 of Harlan's 168 test programs give other, equivalent C++ for it
  (a region is passed as another of a call's arguments), and Schism numbers its
  functions otherwise.
- **`list-ref` and `list-tail` past a list's end** return `()` in place of an
  error (QSM-6.25).
- **Chez's inspector doesn't walk continuations**, and its conditions carry
  none (QSM-6.26).
- **The words of Racket's errors** still differ for many primitives
  (QSM-6.27).
- **A procedure that saves 13 or more values** for a continuation takes a
  slower way in Racket mode (QSM-6.28).
- **`racket/snip`** loads for 40 s at every start: one of its bodies, class
  contracts of a hundred methods, is more than SBCL compiles, and is tried
  each time (QSM-6.29). DSSL2 needs it, and so does what draws.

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
- **scmutils** (Chez, 68,000, 2024, algebra and mechanics), chez-scmutils,
  the system of *Structure and Interpretation of Classical Mechanics*, with
  chez-mit and chez-srfi. Everything it does runs through generic
  operators, association lists and `eval` in environments of 5,000 names;
  the first two are its own time, and the last was ours. It asks the
  inspector for the parameters of a procedure.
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
- **Barliman's relational interpreter** (Chez, 2026, program synthesis).
  miniKanren searching for programs: 20 s of closures, association lists
  and streams, 1.4 times Chez's time; the best measure here of code that
  runs for long.
- **dataframe** (Chez, 2,700, 2026, data analysis) and **chez-stats** (its
  sister, for statistics; its tests pass, but for one). Lists of lists,
  `append` and `map`; SLIB's `format` is Chez's here.
- **Harlan** (Chez, 9,900, 2015, a compiler to C++ and OpenCL). Forty Nanopass-like
  passes written with one large macro, `match`.
- **Guile-SMC** (Guile, 10,600, 2026, code generator) reads PlantUML diagrams of
  state machines and writes Guile. Its tests pass as in Guile, and those of
  **Guile-ICS** (calendars), whose parser it makes. GOOPS and suspendable
  string ports.
- **Guile-PNG** (Guile, 9,800, 2026, image processing). A generic function and a
  bytevector operation for each pixel of 553 by 480.
- **Markdown** (Racket, 4,200, 2026), a parser of combinators over a string port,
  and **fmt** (Racket, 23,000, most of it tests, 2026), a pretty printer that searches layouts and
  remembers them in `eq?` tables.
- **MesCC** (Guile, 4,000 and NYACC's C parser, 2023, compiler), the C
  compiler that GNU Mes bootstraps with, on Mes's own C. Association
  lists of types, `match` and string ports.
- **Schelog** (Racket, 700, 2020, logic language), a Prolog on `call/cc`.
- **Solutions to Essentials of Programming Languages** (Racket, 64,800 in
  726 files, 2026, teaching): the book's interpreters again and again, each
  with its parser, its environments and rackunit tests.
- **Guile-FLAC** (Guile, 2,500, 2025, audio) decodes FLAC sound. Bits taken one
  at a time from a record's integer, samples in a two-dimensional array of Guile's,
  SRFI 42's comprehensions, a parameter read for each sample.
- **JScreme** (Guile, 1,500, 2010) and **GuileScript** (Guile, 800, 2023),
  compilers to JavaScript: the first by association lists and strings, compiling
  itself; the second by Guile's own front end and its Tree-IL.
- **Artanis** (Guile, 26,000, 2026, web framework). Its tests of routes, requests,
  cookies, uploads, rate limits, passwords (by libargon2) and WebSockets, in one
  process, over real sockets. What keeps sessions in Redis needs guile-redis, and
  is left out. In Guile some modules import each other in a circle, so that a macro
  is used before it's defined (in two of these tests, and 27 of the 65 for its
  SQL language, left out for that); here they pass.
- **r7rs-swank** (Guile, 1,600 of its 4,900, 2026, editor support), what SLIME,
  Emacs's mode for Lisp, talks to. `eval`, string ports, and lists of a
  module's names. In Chez mode it answers too, but doesn't open its
  debugger, which walks Chez's continuations (QSM-6.26).
- **Typed Racket** (Racket, 31,000 with `math`, 2026, type checker), checking seven modules of the
  main distribution's `math` library from source: one macro expander and one
  large program of structures, `match` and `eq?` tables.
- **Rhombus** (Racket, 95,000, 2026, language), the language with Racket's machinery and
  a syntax without parentheses. Its own tests of lists, maps and classes, each
  parsed and expanded by Rhombus's own macros and then run. The commit is of August 11: later
  ones need a newer Racket than 9.3. It found the most faults of any program
  here: impersonated hash tables that lost their properties, error messages
  whose names it adjusts, a literal `""` that has to be immutable.
- **DSSL2** (Racket, 10,000, 2026, teaching language), like Python, for a course
  on data structures; 90 of its test programs, each a small module that its
  parser reads and its contracts check.
- **Scribble** (Racket, 28,000, 2026, document preparation) typesets its own manual of
  15,700 lines as Markdown.

## What else there is

92 projects are fetched and pinned; these are the ones not measured yet.

**Need a library that couldn't be had here**, though other people's were
fetched for the programs above:

| project | what it is | needs |
|---|---|---|
| frog | static blog (Racket) | reprovide-lang-lib's own lang-file-lib and syntax-macro-lang |
| pollen | book publishing (Racket) | txexpr and sugar, no longer on their author's GitHub |
| scheme-langserver | language server (Chez) | Akku packages, a dozen, some only in Akku's archive |
| jolt | a Clojure on Chez, 230,000 lines | a Chez with patches of its own, and a seed it downloads |

**Run on their own system, and not yet here:**

- **Lokke**, a Clojure on Guile: its C library loads, and then it needs
  Guile's `compile-file` (above).

**Written for one implementation's internals:**

- **Cyclone's compiler**: Cyclone's own `define-c` and `Cyc-*` primitives.
- **Zabavno** (a PC emulator in Scheme): its machine-code library.
- **laqrix's raytracer**: Chez's `#%$syntax->src`.
- **fibers** (Guile): its C library over epoll.
- **edward**, an `ed` editor: CHICKEN's, with its eggs (posix-regex).
- **ETOS**, an Erlang compiler of 1999: Gambit's `##` operations, 450 of them.
- **Stalin**: Scheme->C's records and `define-macro`; a shim is possible.
- **TeXmacs**, a scientific editor with 136,000 lines of Scheme: Guile 1.8 or
  2, where an `if` may hold a definition; its C++ would have to be there too.
- **whalesong**, **larceny**: build themselves by their own tools.

**Programs with a window or a sound card**, whose core could run alone:
2048, the game of life, a 6502 with its picture unit, scheme-lib
(raylib games). The first three open a window as they load.

**Ran as on their own system, and weren't timed**: Potato Make (a make in
Guile, 4,400 lines: the 322 checks of its tests), Guile-ICS, chez-stats, and
skolem (a prover after ACL2, in Chez's macros: its axioms and proofs).

**Not portable at all**: rt, a ray tracer written for a course's own Scheme
(`mu`, which makes dynamically scoped procedures, and queues between
processes).

**To come**: urlang (needs
Racket's nanopass, html-parsing and html-writing), cur (needs
turnstile-lib and macrotypes-lib), skribilo (needs guile-reader), SALT, Guix and
LilyPond (both run already; docs/guile.md), JACAL (needs SLIB), GnuCash.
