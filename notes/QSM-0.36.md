# QSM-0.36 — Inline by the size after optimizing

- **Status:** done (tried, left out)
- **Branch:** none
- **Builder:** Claude
- **Date:** 2026-12-24

cp0 inlines a call of a known procedure of up to 60 conses. Chez decides by
what the call becomes after it is optimized, so a bigger procedure given a
constant can go inline too.

Tried: a procedure of up to 300 conses, called with a constant or a lambda,
is optimized at the call and kept if that leaves 60 conses or fewer (30, and
procedures of up to 1000, came out the same).

It fires in 5 of the 57 r7rs-benchmarks. Seconds in an SBCL that loads the
sources, the best of four runs, alternating, on a busy machine:

| program | calls inlined | off | on |
|---|---:|---:|---:|
| `scheme` | 42 | 1.03 | 0.96 |
| `parsing` | 24 | 2.34 | 2.06 |
| `slatex` | 18 | 0.73 | 0.71 |
| `maze` | 7 | 0.24 | 0.35 |
| `bv2string` | 1 | 0.32 | 0.32 |

`maze` got slower each time, by 25% to 60%, and the others moved less than
two runs of the same code differ. So it isn't in. Copies of a procedure for
the procedures passed to it (QSM-0.32) already take what mattered here.
