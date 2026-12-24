# Vectors of flonums

`fft` stores four flonums a turn into a vector. Each is boxed: sixteen
bytes allocated, a pointer stored, the card marked for the collector. Hawk
keeps a vector's flonums unboxed while it holds nothing else, and changes the
vector when something else is stored in it. This note is about whether
Quasischeme can do the same (QSM-0.43). Nothing here is built.

## Where the time goes now

Ten thousand of `fft`'s transforms, each of 1,024 flonums, in seconds on
x86-64 (2026-12-24):

| | |
|---|---:|
| Quasischeme before QSM-0.42 | 0.92 |
| Quasischeme now | 0.60 |
| the loop by hand in Common Lisp, on a `simple-vector` | 0.48 |
| the same on a vector of `double-float`s | 0.12 |
| Hawk | 0.13 |
| the Scheme program with SRFI 160's `f64vector` | 0.76 |

The arithmetic between the reads and the stores is unboxed now. The
difference to the hand-written loop on the same vector is tests: each index is
tested to be a fixnum, each sum to stay one. The rest is the four boxes
and stores. The last line should be close to the hand-written one, and
isn't because every access tests the vector's type and the index again.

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
   those, and boxes the elements once at the end.

## What unpacking takes

- **Knowing it's right.** Nothing may see the vector meanwhile: no call to an
  unknown procedure, no captured continuation, no other thread that
  counts on seeing the stores. Two of the vectors may be the same one. An
  error part way has to leave the vector as it would have been. The first and
  the last are visible in the core form; the second is a test at entry.
- **Knowing it pays.** The copy costs a pass over the vector each way, so the
  loop has to touch the elements several times. The compiler can't know how
  often. The loop would start boxed, count what it touches, and move to
  the unboxed version at an outer loop's head once that passes the vector's
  length, so that it never costs more than twice what it would have.
- **The code.** A third version of the nest, beside the general one and the
  flonum one.

## Where this stands

It would help numeric loops over a vector that go over it many times: `fft`,
matrix products on one flat vector, stencils. In the three benchmark suites
that is `fft` and one or two more. It wouldn't help `nucleic`, `ray` or
`simplex`, whose vectors are small and made anew or hold other vectors.

SRFI 160's `f64vector`, R6RS bytevectors and Racket's `flvector` store flonums
unboxed already. A program that can choose its vector would get all of this
from them, if the tests at each access went. That is a matter of knowing
that a counter below a vector's length is a small number, which helps every
loop over a vector, of flonums or not. So that comes first, and unpacking
waits for a program that needs it.
