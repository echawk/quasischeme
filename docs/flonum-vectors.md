# Vectors of flonums

`fft` stores four flonums a turn into a vector. Each is boxed: sixteen
bytes allocated, a pointer stored, the card marked for the collector. Hawk
keeps a vector's flonums unboxed while it holds nothing else, and changes the
vector when something else is stored in it. In Quasischeme a nest of loops
works on unboxed copies of such vectors while it runs (QSM-0.43,
`src/cpunpack.lisp`).

Ten thousand of `fft`'s transforms, each of 1,024 flonums, in seconds on
x86-64 (2026-12-24):

| | before | now |
|---|---:|---:|
| R7RS programs | 0.62 | 0.23 |
| Racket mode | 0.67 | 0.24 |
| Guile mode | 0.70 | 0.25 |
| Chez mode, at the top level | 1.00 | 0.23 |
| the Scheme program with SRFI 160's `f64vector` | 0.13 | 0.13 |
| the loop by hand in Common Lisp, on a vector of `double-float`s | 0.12 | |
| Hawk | 0.13 | |

## Why not as Hawk does

A Common Lisp vector's element type is part of the object and can't change
while others hold it. What would stand in for that:

1. **A vector as a record that holds its storage.** Every `vector-ref` of every
   program pays a load and a test, and a Scheme vector is no longer a
   Lisp `simple-vector`, which the interop with Common Lisp, `equal?`, the
   reader and the printer rely on. No.
2. **Change the header in place.** SBCL keeps unboxed vectors on pages the
   collector doesn't look into. A vector that changes there loses its
   elements at the next collection. No.
3. **Unpack for a while.** A nest of loops that reads and writes flonums in
   vectors it's given copies them to `(simple-array double-float)`s, works on
   those, and boxes the elements once at the end. This is what's built.

## What gets it

A loop (a `letrec` of one procedure) with a loop in it that:

- reads or writes the elements of vectors that are variables bound outside it
  and never assigned, and does nothing else with those vectors but ask their
  length, and touches no other vector;
- calls only its loops and primitives that look at no vector (arithmetic,
  comparisons, `sin` and the like);
- stores only flonums, as far as `cptypes` can tell. A number
  that comes from outside, like a scale factor, may be anything; if all that's
  missing is that it's a flonum, a test decides at run time.

## How it runs

The nest starts as it was, and counts its reads and writes. Once there are
more than twice as many as the vectors have elements, the next turn of the
outer loop copies the vectors, if they hold only flonums, and goes on in the
second version. So one pass over a vector never copies it. If an element
isn't a flonum, the nest stays as it was for good.

At the end the elements that changed are boxed and stored back. An index out
of range or another error stores them back before anything of the program's
can see the vector. Two variables that hold the same vector share a copy.

Another thread sees the stores only at the end of the nest. Scheme promises
it nothing else, but a program that has one thread wait for a flonum that
another's loop stores should use a mutex, or `QUASISCHEME_UNPACK=0`.

## What it's worth

Numeric loops that go over a vector many times: `fft`, stencils, matrix
products on one flat vector. Of the 57 r7rs-benchmarks that's `fft` alone.
It does nothing for `nucleic`, `ray` or `simplex`, whose vectors are small and
made anew or hold other vectors. The rest of `fft`'s distance to Hawk is the
first pass of each transform, which stays boxed, and the copies.

A program that can choose its vector does better with SRFI 160's
`f64vector`, R6RS bytevectors or Racket's `flvector`, which are unboxed
always.
