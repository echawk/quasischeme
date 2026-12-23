# Memory

What each job needs, where it goes, and how it was measured: December
2026, SBCL 2.6.10 on x86-64 Linux. The smallest heap
(`--dynamic-space-size`) and control stack each finishes in, to within a
tenth:

| job | heap, before | heap | stack |
|---|---:|---:|---:|
| `bin/quasischeme`: a small R7RS or Chez program | 110 MB | 110 MB | 4 MB |
| `--racket -e 1`, compiled before | 260 MB | 260 MB | 2 MB |
| `--racket`: compiling `racket/base` from nothing | 1 GB | under 1 GB | 64 MB or less |
| building everything from nothing | over 1 GB | under 800 MB | 48 MB or less |
| each test suite | 80-550 MB | the same | 2-32 MB |
| `run-optimizer-tests.lisp` | 1.5 GB | 270 MB | 19 MB |
| all 412 SRFI libraries in one session, uncached | over 1 GB | under 800 MB | 64 MB or less |
| bench/'s `compiler`, 11,000 lines | 215 MB | 215 MB | 16 MB |
| `earley`, `paraffins`, `mperm` | 1.1-2 GB | the same | 4 MB |

(Chez's processes grow to 1.2, 1.0 and 1.9 GB on the last three.)

So the defaults are 1 GB of heap and 64 MB of stack for the tests and
the build of the library, where they were 4 GB and 500 MB, and 4 GB for
`bin/quasischeme`, where it was 8 GB. The limit is reserved, not
allocated. Guix's and LilyPond's builds, and Guile's own test suite,
weren't measured and keep theirs.

## Is there a leak?

No. After a full collection, evaluating a form a thousand times over
leaves 0 to 4 KB each: 0.7 KB for a redefinition, 2 KB for a program with
an import, 3.5 KB for a record type or macro. Loading the 412 SRFI
libraries leaves 160 MB, 0.4 MB each. What looked like one was the
compiler's working memory, in three places:

- **SBCL's register allocator** keeps a bit vector for each place a value
  can be in each block of the component: psyntax's image, one component,
  took 900 MB. Nearly all of them are empty or full; those are now shared
  (src/sbcl-compiler.lisp). The image compiles in 390 MB, not 1050, and in
  6 s, not 8.5, to the same code.
- **Procedures of many closures.** A long body is cut into chunks by its
  calls that may capture, and forty `guard`s inside one `for-each` counted
  as one. SBCL took 69 s and 1.2 GB on it and gave up (a component has at
  most 2047 entry points), and the program ran interpreted. Lambdas now
  count too, and two passes of SBCL that took the square of a component's
  procedures don't (`find-dfo`, `setup-environment-tn-conflicts`): 7 s,
  most of it for the rest of the program.
- **A library body kept one form.** Each call in it that may capture
  saves the body's variables, so the code grows as the product of the two:
  SRFI 226's body, 24,000 conses, made one function of 128,000, which
  took SBCL 7 s and half a gigabyte. Such a body's definitions are now
  hoisted, as a bigger one's are, and it compiles as many forms
  (`transform-top-level`, src/continuations.lisp): the library loads in
  half the time.
- **Garbage in old generations.** SBCL seldom collects what has lived
  through a few collections, so a session that compiles a lot has several
  times as much in use as is live. Before a compilation, if two fifths of
  the heap is in use and half of it is likely garbage, everything is
  collected (`make-room-to-compile`, src/psyntax.lisp).

## Less memory

`QUASISCHEME_NURSERY=65536` (kilobytes) makes collections more frequent
on macOS, where a program allocates 400 MB before the first; that's where Linux
starts. `make -C contrib/cli HEAP=1GB` builds a command with a
lower limit.
