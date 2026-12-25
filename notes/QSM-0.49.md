# QSM-0.49 — Slow calls found by profiling every benchmark

- **Status:** done
- **Branch:** `ticket/QSM-0.49-captures`
- **Builder:** Claude
- **Date:** 2026-12-25

Every program of r7rs-benchmarks was run under `sb-sprof`, and whatever
wasn't the program's own code looked at. SBCL's disassembler notes how many
samples each instruction got, which showed the rest.

- **`(void)`.** psyntax writes it for an `if` with no else and a `do` with no
  result. cp0 has it among the primitives it drops where the value isn't used,
  but `primitive-symbol-p` didn't know the name, so it was a full call each
  time: a fifth of `puzzle`. It's now a constant, or nothing. So is Racket's
  `(void)`, a call too, which nearly every loop there ends in.
- **Vectors.** cptypes has a type for them: what `make-vector`, `vector` and
  `list->vector` return, and what has been through `vector-ref`. A known
  one's accesses don't test its type again.
- **Arithmetic.** `positive?`, `negative?`, `abs`, `-` of one argument, `/`,
  `exact->inexact`, `odd?`, `even?`, `integer?`, `exact?`, `max`, `min` and the
  rounding ones called a procedure always; now not for a fixnum, nor most of
  them for a flonum. An integer constant beside a flonum, `(* 2 x)` or `(> x
  0)`, is used as a flonum instead of calling the general operation.
- **Lists.** `assq`, `assv`, `assoc` and `member` look for a symbol, a character or a
  fixnum with `eql` in a plain loop.
- **`(string-append (substring s i j) ...)`** copies the characters once.
- **`write-char`** puts an ASCII character in a UTF-8 file's buffer itself.
- **A continuation's capture** keeps the addresses of the frames it looks at
  unboxed: `ctak` at Chez mode's top level takes 30% less time.

Found on the way: `(assv 3 '((a . b) . c))`, a dotted list as a constant,
stopped the compiler with a type error; it's the program's error now.

## Times

Seconds in R7RS mode, one run each before and after, on one machine; the
geometric mean of all 57 is 0.95.

| | before | after |
|---|---:|---:|
| `puzzle` | 2.40 | 1.48 |
| `parsing` | 2.31 | 1.58 |
| `maze` | 1.11 | 0.80 |
| `simplex` | 1.88 | 1.44 |
| `matrix` | 1.72 | 1.47 |
| `browse` | 2.58 | 2.26 |
| `array1` | 3.08 | 2.77 |
| `gcbench` | 1.10 | 1.00 |

`takl` reads 15% slower, from the same Lisp code to the letter: where the
compiler's output lands in memory makes that much difference to it.
