# Results

Apple M4 MacBook Air (4 performance and 6 efficiency cores), macOS,
SBCL 2.6.9. Single runs of `r7rs-benchmarks` with its standard inputs,
one implementation at a time. Times are in seconds, of each benchmark's
own loop: Quasischeme's expansion and SBCL compilation are not
included, nor are other implementations' compile steps. Lower is
better. Quasischeme runs with full, re-entrant continuations, the
default; escape-only mode is not used for these figures.

The tables between `<!-- bench ... -->` markers are generated from the
local `r7rs-benchmarks/results.*` files: after a run, regenerate them
with

```sh
python3 bench/summarize.py --update bench/RESULTS.md README.md
```

Quasischeme's columns (R7RS, `--guile`, `--racket`) and Racket's are
from 2026-10-31. Chez, Gauche and Chibi are from 2026-10-03, and Guile
from 2026-10-23; their versions have not changed since.

## Against Chez Scheme

Chez runs with Akku's `akku-r7rs` libraries at `--optimize-level 2`.
Racket runs the programs as `racket/base` modules with a prelude of the
R7RS names they use (`src/QuasischemeRacket-prelude.scm`), as
Quasischeme's `--racket` does.

<!-- bench summary ChezAkku Quasischeme RacketBase Guile GaucheLocal Chibi -->
| implementation | version | geometric mean vs Chez Scheme | completed | ≤ 1× | ≤ 1.5× | ≤ 2× |
|---|---|---:|---:|---:|---:|---:|
| Quasischeme | 1.0 | 0.96× | 57/57 | 23 | 46 | 52 |
| Racket | 9.3 | 1.17× | 57/57 | 28 | 47 | 49 |
| Guile | 3.0.11 | 2.78× | 56/57 | 4 | 8 | 17 |
| Gauche | 0.9.15 | 9.15× | 57/57 | 2 | 5 | 5 |
| Chibi | 0.12.0 | 35.68× | 49/57 | 0 | 0 | 1 |
<!-- /bench -->

## Each mode against its own system

Quasischeme's Guile and Racket modes run the same programs as Guile
3.0.11 and Racket CS do, and are measured against them; R7RS mode is
measured against Chez.

<!-- bench pairs Quasischeme/ChezAkku QuasischemeGuile/Guile QuasischemeRacket/RacketBase -->
| | geometric mean | faster on | worst ratios |
|---|---:|---:|---|
| Quasischeme vs Chez Scheme | 0.96× | 23 of 57 | scheme 3.0×, ctak 3.0×, fibc 2.8×, matrix 2.2×, browse 2.1× |
| Quasischeme `--guile` vs Guile | 0.58× | 43 of 56 | string 5.8×, pi 2.5×, slatex 2.1×, read1 1.9×, compiler 1.8× |
| Quasischeme `--racket` vs Racket | 1.03× | 24 of 57 | matrix 3.0×, scheme 2.6×, conform 2.5×, compiler 2.4×, gcbench 2.0× |
<!-- /bench -->

Racket (`racket prog.rkt`) compiles each program as it loads it, Guile
runs programs compiled with `guild compile -O3`; either way the
compilation is outside the timed loop.

## All benchmarks

<!-- bench table ChezAkku Quasischeme RacketBase QuasischemeRacket Guile QuasischemeGuile GaucheLocal Chibi -->
| benchmark | Chez Scheme | Quasischeme | Racket | Quasischeme `--racket` | Guile | Quasischeme `--guile` | Gauche | Chibi |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| ack | 1.37 | 1.38 (1.01×) | 1.77 (1.29×) | 1.44 (1.05×) | 5.61 (4.09×) | 1.42 (1.04×) | 42.15 (30.75×) | 23.25 (16.96×) |
| array1 | 2.71 | 2.37 (0.87×) | 2.44 (0.90×) | 1.30 (0.48×) | 4.03 (1.48×) | 2.60 (0.96×) | 13.85 (5.10×) | 21.55 (7.94×) |
| browse | 0.65 | 1.36 (2.10×) | 1.09 (1.69×) | 1.44 (2.23×) | 2.27 (3.53×) | 1.40 (2.17×) | 10.87 (16.86×) | crashed |
| bv2string | 0.56 | 0.75 (1.34×) | 0.61 (1.08×) | 1.16 (2.06×) | 0.90 (1.61×) | 0.56 (0.99×) | 5.24 (9.33×) | 3.62 (6.45×) |
| cat | 1.56 | 1.41 (0.90×) | 5.22 (3.34×) | 2.35 (1.50×) | 8.97 (5.73×) | 9.92 (6.34×) | 7.22 (4.61×) | 25.31 (16.18×) |
| chudnovsky | 0.12 | 0.05 (0.41×) | 0.12 (0.94×) | 0.05 (0.41×) | 0.07 (0.54×) | 0.07 (0.57×) | 0.48 (3.90×) | 60.80 (495.02×) |
| compiler | 0.89 | 1.27 (1.43×) | 0.88 (0.99×) | 2.10 (2.36×) | 1.59 (1.79×) | 2.91 (3.27×) | 13.47 (15.12×) | 43.96 (49.36×) |
| conform | 1.14 | 1.73 (1.52×) | 1.81 (1.60×) | 4.61 (4.06×) | 3.61 (3.17×) | 4.23 (3.72×) | 22.90 (20.15×) | 59.70 (52.53×) |
| cpstak | 1.29 | 2.55 (1.97×) | 1.61 (1.24×) | 2.23 (1.72×) | 7.77 (6.00×) | 3.35 (2.59×) | 42.30 (32.68×) | 90.09 (69.59×) |
| ctak | 0.39 | 1.17 (3.00×) | 1.03 (2.64×) | 1.12 (2.89×) | 39.82 (102.33×) | 1.24 (3.20×) | 8.49 (21.82×) | 234.71 (603.19×) |
| deriv | 0.51 | 0.80 (1.57×) | 0.58 (1.15×) | 0.91 (1.79×) | 3.41 (6.73×) | 1.30 (2.56×) | 13.83 (27.30×) | 39.76 (78.46×) |
| destruc | 0.91 | 1.13 (1.24×) | 0.95 (1.05×) | 1.32 (1.45×) | 1.58 (1.74×) | 1.47 (1.62×) | 14.27 (15.72×) | 35.32 (38.90×) |
| diviter | 0.93 | 1.06 (1.15×) | 0.86 (0.93×) | 1.10 (1.18×) | 3.24 (3.49×) | 1.36 (1.47×) | 8.64 (9.33×) | 21.53 (23.25×) |
| divrec | 1.02 | 1.75 (1.70×) | 1.06 (1.04×) | 1.84 (1.80×) | 5.24 (5.11×) | 1.86 (1.81×) | 10.54 (10.29×) | 21.05 (20.54×) |
| dynamic | 1.56 | 1.62 (1.04×) | 4.42 (2.84×) | 2.61 (1.68×) | 3.75 (2.41×) | 5.48 (3.53×) | 9.62 (6.18×) | 97.16 (62.47×) |
| earley | 2.20 | 1.07 (0.48×) | 2.14 (0.97×) | 1.06 (0.48×) | 4.41 (2.00×) | 1.12 (0.51×) | 6.43 (2.92×) | crashed |
| equal | 0.45 | 0.49 (1.09×) | 0.99 (2.20×) | 0.70 (1.55×) | crashed | 0.48 (1.07×) | 6.12 (13.61×) | 17.63 (39.20×) |
| fft | 1.41 | 0.77 (0.54×) | 1.25 (0.89×) | 0.83 (0.59×) | 2.87 (2.04×) | 0.83 (0.59×) | 4.94 (3.50×) | 23.29 (16.52×) |
| fib | 1.75 | 2.11 (1.21×) | 1.78 (1.01×) | 2.22 (1.26×) | 4.72 (2.69×) | 2.07 (1.18×) | 25.10 (14.32×) | 27.82 (15.87×) |
| fibc | 0.26 | 0.74 (2.83×) | 0.73 (2.77×) | 0.75 (2.84×) | 25.49 (97.22×) | 1.37 (5.24×) | 8.00 (30.50×) | 49.01 (186.93×) |
| fibfp | 1.25 | 1.12 (0.89×) | 1.22 (0.97×) | 1.06 (0.85×) | 6.70 (5.34×) | 1.12 (0.89×) | 5.53 (4.41×) | 16.34 (13.02×) |
| gcbench | 0.46 | 0.45 (0.99×) | 0.42 (0.91×) | 0.85 (1.86×) | 1.08 (2.36×) | 0.52 (1.13×) | 11.41 (24.98×) | crashed |
| graphs | 1.19 | 1.22 (1.03×) | 1.28 (1.08×) | 2.14 (1.80×) | 6.54 (5.50×) | 2.13 (1.79×) | 49.79 (41.89×) | crashed |
| lattice | 1.72 | 3.02 (1.76×) | 1.68 (0.98×) | 3.27 (1.90×) | 6.22 (3.63×) | 3.53 (2.06×) | 35.43 (20.66×) | crashed |
| matrix | 0.60 | 1.34 (2.22×) | 0.67 (1.11×) | 2.03 (3.37×) | 3.08 (5.11×) | 1.61 (2.67×) | 18.94 (31.39×) | 85.53 (141.77×) |
| maze | 0.45 | 0.55 (1.23×) | 0.44 (0.97×) | 0.86 (1.91×) | 1.51 (3.36×) | 1.39 (3.08×) | 11.16 (24.85×) | 33.43 (74.41×) |
| mazefun | 1.14 | 1.29 (1.13×) | 1.07 (0.94×) | 1.25 (1.10×) | 3.42 (2.99×) | 1.86 (1.63×) | 21.96 (19.21×) | 43.22 (37.81×) |
| mbrot | 4.91 | 0.44 (0.09×) | 3.57 (0.73×) | 3.08 (0.63×) | 12.14 (2.47×) | 3.23 (0.66×) | 10.51 (2.14×) | 76.44 (15.57×) |
| mbrotZ | 2.50 | 3.41 (1.36×) | 2.22 (0.89×) | 3.44 (1.38×) | 10.35 (4.13×) | 3.65 (1.46×) | 15.27 (6.10×) | 164.98 (65.91×) |
| mperm | 5.82 | 2.69 (0.46×) | 5.61 (0.96×) | 2.21 (0.38×) | 6.15 (1.06×) | 2.22 (0.38×) | 16.70 (2.87×) | 74.09 (12.73×) |
| nboyer | 1.18 | 0.92 (0.78×) | 1.01 (0.85×) | 0.88 (0.74×) | 1.66 (1.41×) | 0.95 (0.80×) | 10.35 (8.76×) | 13.64 (11.55×) |
| nqueens | 3.50 | 4.20 (1.20×) | 3.00 (0.86×) | 4.26 (1.22×) | 5.80 (1.66×) | 4.32 (1.23×) | 39.62 (11.32×) | 633.75 (181.12×) |
| ntakl | 1.54 | 1.15 (0.75×) | 2.00 (1.30×) | 1.28 (0.83×) | 2.94 (1.91×) | 2.01 (1.30×) | 35.92 (23.29×) | 39.87 (25.85×) |
| nucleic | 1.02 | 1.19 (1.17×) | 0.93 (0.92×) | 1.26 (1.24×) | 2.92 (2.88×) | 1.99 (1.96×) | 8.71 (8.58×) | 31.63 (31.12×) |
| paraffins | 3.80 | 2.19 (0.58×) | 3.20 (0.84×) | 3.63 (0.95×) | 2.41 (0.63×) | 3.06 (0.80×) | 4.29 (1.13×) | crashed |
| parsing | 1.64 | 1.10 (0.67×) | 1.09 (0.67×) | 2.17 (1.32×) | 4.08 (2.49×) | 2.95 (1.80×) | 67.55 (41.22×) | crashed |
| peval | 1.04 | 1.11 (1.06×) | 1.13 (1.08×) | 1.56 (1.50×) | 3.59 (3.44×) | 2.19 (2.09×) | 21.25 (20.35×) | 70.53 (67.52×) |
| pi | 0.24 | 0.11 (0.45×) | 0.28 (1.19×) | 0.11 (0.45×) | 0.05 (0.20×) | 0.12 (0.50×) | 1.96 (8.23×) | crashed |
| pnpoly | 2.92 | 1.24 (0.42×) | 2.57 (0.88×) | 1.50 (0.51×) | 7.67 (2.62×) | 2.40 (0.82×) | 13.18 (4.51×) | 95.57 (32.71×) |
| primes | 0.52 | 0.54 (1.04×) | 0.43 (0.82×) | 0.55 (1.05×) | 1.68 (3.22×) | 0.61 (1.16×) | 6.90 (13.27×) | 7.68 (14.78×) |
| puzzle | 1.40 | 1.69 (1.21×) | 1.59 (1.14×) | 1.73 (1.24×) | 4.02 (2.87×) | 2.57 (1.84×) | 17.21 (12.32×) | 101.89 (72.94×) |
| quicksort | 2.33 | 3.35 (1.43×) | 2.12 (0.91×) | 4.26 (1.83×) | 4.44 (1.90×) | 3.39 (1.45×) | 21.93 (9.40×) | 157.72 (67.59×) |
| ray | 1.35 | 1.40 (1.04×) | 1.48 (1.10×) | 1.78 (1.32×) | 3.58 (2.66×) | 2.19 (1.63×) | 10.48 (7.79×) | 84.46 (62.77×) |
| read1 | 1.19 | 0.85 (0.72×) | 6.22 (5.22×) | 0.72 (0.61×) | 3.31 (2.78×) | 6.14 (5.15×) | 1.24 (1.04×) | 89.59 (75.20×) |
| sboyer | 0.50 | 0.48 (0.96×) | 0.41 (0.82×) | 0.65 (1.29×) | 1.64 (3.26×) | 0.58 (1.15×) | 9.54 (18.95×) | 13.17 (26.16×) |
| scheme | 1.38 | 4.16 (3.02×) | 1.19 (0.87×) | 3.06 (2.22×) | 5.07 (3.68×) | 3.14 (2.27×) | 16.02 (11.62×) | 45.68 (33.14×) |
| simplex | 1.29 | 1.01 (0.78×) | 1.07 (0.83×) | 1.03 (0.80×) | 3.94 (3.06×) | 2.48 (1.93×) | 19.13 (14.86×) | 72.78 (56.55×) |
| slatex | 5.48 | 7.71 (1.41×) | 5.96 (1.09×) | 7.65 (1.39×) | 10.56 (1.93×) | 22.26 (4.06×) | 11.74 (2.14×) | 53.22 (9.70×) |
| string | 0.74 | 0.58 (0.78×) | 0.96 (1.30×) | 0.50 (0.68×) | 0.10 (0.14×) | 0.58 (0.79×) | 0.46 (0.62×) | 2.91 (3.94×) |
| sum | 1.78 | 1.86 (1.05×) | 2.09 (1.17×) | 2.02 (1.14×) | 2.46 (1.38×) | 1.99 (1.12×) | 20.19 (11.35×) | 33.52 (18.84×) |
| sum1 | 0.82 | 0.40 (0.49×) | 2.55 (3.11×) | 2.96 (3.61×) | 2.67 (3.26×) | 4.81 (5.88×) | 0.64 (0.78×) | 31.87 (38.93×) |
| sumfp | 1.92 | 0.57 (0.30×) | 1.93 (1.01×) | 0.63 (0.33×) | 11.68 (6.10×) | 2.32 (1.21×) | 6.47 (3.38×) | 30.58 (15.97×) |
| tail | 1.71 | 0.34 (0.20×) | 1.68 (0.98×) | 1.05 (0.61×) | 4.00 (2.34×) | 0.98 (0.57×) | 2.42 (1.41×) | 3.39 (1.98×) |
| tak | 0.74 | 1.17 (1.58×) | 0.74 (1.00×) | 1.26 (1.70×) | 2.12 (2.87×) | 1.32 (1.78×) | 11.12 (15.03×) | 25.37 (34.29×) |
| takl | 1.60 | 1.62 (1.01×) | 1.83 (1.14×) | 1.73 (1.08×) | 2.83 (1.77×) | 2.84 (1.77×) | 42.16 (26.29×) | 202.89 (126.54×) |
| triangl | 1.27 | 0.86 (0.68×) | 1.17 (0.92×) | 1.05 (0.83×) | 3.37 (2.66×) | 3.05 (2.41×) | 12.23 (9.64×) | 35.96 (28.35×) |
| wc | 0.87 | 0.91 (1.04×) | 2.62 (3.01×) | 1.49 (1.71×) | 5.40 (6.21×) | 5.72 (6.58×) | 11.34 (13.03×) | 166.40 (191.22×) |
| **geometric mean** | **1.00×** | **0.96×** | **1.17×** | **1.21×** | **2.78×** | **1.59×** | **9.15×** | **35.68×** |
<!-- /bench -->

Reproduce with `bench/run.sh quasischeme quasischeme-guile
quasischeme-racket racket-base chez-akku guile gauche-local chibi`.

## On x86-64, against Chez's own procedures (December 2026)

An x86-64 Linux machine (Xeon at 2.1 GHz), 2026-12-23, SBCL 2.6.10, Chez
Scheme 10.5.0-pre (Racket 9.3's) at `--optimize-level 2`: each program run
in turn on the two, the better of two runs. Chez runs with
`bench/chez-native`, so nothing comes between a program and Chez's own
procedures. The tables above are from another machine and from Chez with
Akku's libraries, so aren't comparable.

These are from before the changes of 2026-12-24; "Against Hawk" below has
later times for all three.

| suite | programs | geometric mean vs Chez Scheme | median | ≤ 1× | > 2× | mean before (QSM-0.24) |
|---|---:|---:|---:|---:|---:|---:|
| r7rs-benchmarks | 57 | 0.91× (0.98× without `mbrot` and `sumfp`) | 1.02× | 28 | 2 | 1.14× |
| chicken-benchmarks | 62 | 0.88× | 1.01× | 30 | 3 | 1.12× |
| bglstone | 15 | 1.10× | 1.15× | 6 | 1 | 1.28× |

Farthest behind: deep recursion (`ack` 3.1×, `divrec` 1.8×), whose frames
are larger than Chez's; lists made by the million (`bague` 2.5×, `deriv`,
`dderiv` and `binarytrees`, 2.0-2.3×); and `nfa` 2.2×. Farthest ahead:
floating-point loops (`sumfp` 0.09×, `mbrot` 0.13×), which stay in
registers, and capturing continuations (`ctak` 0.25×, `fibc` 0.36×). The
two that are farthest ahead pull the first mean down, so it's given
without them too. Quasischeme's figures are from the evening (QSM-0.31),
Chez's from the same day.

`read0` tests an R7RS reader and isn't counted: Chez stops on it, and
Quasischeme fails two of its checks (`a\Bc` and `(1 2 3 .c)`). `takl` of chicken-benchmarks has variables named `18l`, which
R7RS mode reads as a bad number.

| benchmark | Chez Scheme | Quasischeme |
|---|---:|---:|
| ack | 2.29 | 7.03 (3.06×) |
| array1 | 5.34 | 2.82 (0.53×) |
| browse | 1.18 | 2.17 (1.84×) |
| bv2string | 0.96 | 1.14 (1.18×) |
| cat | 1.89 | 2.55 (1.35×) |
| chudnovsky | 0.18 | 0.10 (0.53×) |
| compiler | 2.09 | 2.72 (1.30×) |
| conform | 1.84 | 2.15 (1.17×) |
| cpstak | 3.39 | 5.43 (1.60×) |
| ctak | 0.53 | 0.13 (0.25×) |
| deriv | 0.99 | 2.22 (2.24×) |
| destruc | 2.10 | 1.99 (0.95×) |
| diviter | 1.73 | 2.22 (1.29×) |
| divrec | 2.20 | 3.89 (1.77×) |
| dynamic | 2.07 | 2.88 (1.39×) |
| earley | 3.49 | 2.23 (0.64×) |
| equal | 0.55 | 0.88 (1.61×) |
| fft | 1.78 | 1.22 (0.68×) |
| fib | 3.06 | 3.10 (1.02×) |
| fibc | 0.43 | 0.15 (0.36×) |
| fibfp | 2.09 | 2.22 (1.06×) |
| gcbench | 0.79 | 1.00 (1.27×) |
| graphs | 1.84 | 2.45 (1.33×) |
| lattice | 2.89 | 3.26 (1.13×) |
| matrix | 1.21 | 1.84 (1.52×) |
| maze | 0.78 | 1.05 (1.35×) |
| mazefun | 2.10 | 1.76 (0.84×) |
| mbrot | 4.82 | 0.62 (0.13×) |
| mbrotZ | 4.13 | 6.85 (1.66×) |
| mperm | 8.61 | 5.89 (0.68×) |
| nboyer | 1.96 | 1.96 (1.00×) |
| nqueens | 5.48 | 6.71 (1.22×) |
| ntakl | 3.52 | 1.73 (0.49×) |
| nucleic | 1.69 | 2.14 (1.27×) |
| paraffins | 5.78 | 4.78 (0.83×) |
| parsing | 2.60 | 2.02 (0.78×) |
| peval | 1.87 | 2.03 (1.09×) |
| pi | 0.41 | 0.19 (0.45×) |
| pnpoly | 3.74 | 2.27 (0.61×) |
| primes | 0.76 | 1.13 (1.49×) |
| puzzle | 2.14 | 2.23 (1.04×) |
| quicksort | 4.01 | 3.51 (0.87×) |
| ray | 2.12 | 2.06 (0.97×) |
| read1 | 0.72 | 1.30 (1.80×) |
| sboyer | 0.90 | 0.83 (0.92×) |
| scheme | 2.19 | 3.26 (1.49×) |
| simplex | 1.94 | 1.80 (0.93×) |
| slatex | 1.92 | 2.66 (1.38×) |
| string | 2.16 | 1.55 (0.72×) |
| sum | 2.92 | 1.33 (0.46×) |
| sum1 | 0.92 | 0.82 (0.88×) |
| sumfp | 3.62 | 0.32 (0.09×) |
| tail | 2.45 | 0.71 (0.29×) |
| tak | 1.50 | 2.14 (1.43×) |
| takl | 3.59 | 2.47 (0.69×) |
| triangl | 2.20 | 1.52 (0.69×) |
| wc | 1.67 | 1.55 (0.93×) |

| program | Chez Scheme (ms) | Quasischeme (ms) | ratio |
|---|---:|---:|---:|
| bglstone/bague | 855.610 | 2097.908 | 2.45x |
| chicken/dderiv | 5.273 | 12.276 | 2.33x |
| chicken/nfa | 14.026 | 31.138 | 2.22x |
| chicken/binarytrees | 1.810 | 3.660 | 2.02x |
| chicken/fread | 14.293 | 28.365 | 1.98x |
| chicken/kernwyk-ackermann | 64.688 | 124.111 | 1.92x |
| bglstone/queens | 723.712 | 1370.767 | 1.89x |
| bglstone/leval | 316.051 | 534.341 | 1.69x |
| chicken/deriv | 4.313 | 7.197 | 1.67x |
| chicken/destructive | 4.241 | 6.576 | 1.55x |
| chicken/tak | 8.622 | 13.228 | 1.53x |
| chicken/browse | 3.770 | 5.616 | 1.49x |
| chicken/scheme | 0.975 | 1.420 | 1.46x |
| chicken/div-rec | 4.664 | 6.728 | 1.44x |
| bglstone/puzzle | 2991.243 | 4285.956 | 1.43x |
| chicken/boyer | 2.280 | 3.229 | 1.42x |
| bglstone/fib | 1407.832 | 1976.450 | 1.40x |
| chicken/dynamic | 3.099 | 4.314 | 1.39x |
| bglstone/peval | 607.722 | 844.166 | 1.39x |
| chicken/matrix | 137.651 | 188.967 | 1.37x |
| chicken/dfa | 15.825 | 21.076 | 1.33x |
| chicken/cpstak | 24.618 | 32.334 | 1.31x |
| chicken/hanoi | 13.036 | 17.037 | 1.31x |
| chicken/kernwyk-cat | 11.838 | 15.446 | 1.30x |
| chicken/div-iter | 3.400 | 4.362 | 1.28x |
| chicken/gcbench | 117.646 | 145.790 | 1.24x |
| chicken/sort1 | 316.286 | 390.870 | 1.24x |
| chicken/nqueens | 2.936 | 3.529 | 1.20x |
| chicken/graphs | 42.382 | 50.497 | 1.19x |
| chicken/sboyer | 80.155 | 95.375 | 1.19x |
| chicken/conform | 3.135 | 3.641 | 1.16x |
| bglstone/conform | 1037.963 | 1205.236 | 1.16x |
| bglstone/sieve | 635.516 | 733.723 | 1.15x |
| chicken/kanren | 539.147 | 599.004 | 1.11x |
| chicken/maze | 3.479 | 3.778 | 1.09x |
| chicken/nucleic2 | 332.983 | 358.315 | 1.08x |
| chicken/integ | 279.686 | 297.692 | 1.06x |
| bglstone/earley | 391.062 | 415.227 | 1.06x |
| chicken/puzzle | 1.872 | 1.933 | 1.03x |
| chicken/earley | 1.409 | 1.438 | 1.02x |
| chicken/simplex | 16.441 | 16.540 | 1.01x |
| chicken/nboyer | 132.875 | 128.489 | 0.97x |
| chicken/lattice | 305.694 | 294.421 | 0.96x |
| chicken/fib | 4.736 | 4.526 | 0.96x |
| bglstone/qsort | 10191.834 | 9562.286 | 0.94x |
| chicken/kernwyk-wc | 7.417 | 6.956 | 0.94x |
| chicken/ray | 38.116 | 34.882 | 0.92x |
| chicken/primes | 10.732 | 9.655 | 0.90x |
| chicken/mazefun | 97.382 | 86.787 | 0.89x |
| chicken/sieves-eratosthenes | 154.798 | 137.065 | 0.89x |
| chicken/kernwyk-sum | 41.989 | 34.686 | 0.83x |
| chicken/traverse | 19.881 | 16.057 | 0.81x |
| bglstone/traverse | 2350.282 | 1838.318 | 0.78x |
| chicken/parsing | 91.526 | 70.001 | 0.76x |
| chicken/fannkuch | 201.915 | 154.191 | 0.76x |
| chicken/triangl | 36.924 | 28.108 | 0.76x |
| bglstone/beval | 635.425 | 473.681 | 0.75x |
| chicken/rho3rec | 3462.723 | 2562.097 | 0.74x |
| chicken/travinit | 2.068 | 1.459 | 0.71x |
| bglstone/boyer | 1897.649 | 1333.805 | 0.70x |
| chicken/nestedloop | 120.902 | 83.473 | 0.69x |
| bglstone/fft | 5755.344 | 3693.938 | 0.64x |
| chicken/fibfp | 16.675 | 10.317 | 0.62x |
| chicken/pnpoly | 174.428 | 101.927 | 0.58x |
| bglstone/mbrot | 10105.589 | 5804.757 | 0.57x |
| chicken/ntakl | 8.015 | 4.545 | 0.57x |
| chicken/fft | 2.511 | 1.414 | 0.56x |
| chicken/takr | 33.421 | 16.640 | 0.50x |
| chicken/paraffins | 173.308 | 78.872 | 0.46x |
| chicken/gold | 410.113 | 183.148 | 0.45x |
| chicken/gold2 | 407.227 | 178.861 | 0.44x |
| chicken/kernwyk-array | 492.657 | 198.107 | 0.40x |
| chicken/fibc | 41.510 | 14.871 | 0.36x |
| chicken/kernwyk-string | 1079.716 | 382.207 | 0.35x |
| chicken/ctak | 6.064 | 1.375 | 0.23x |
| chicken/mbrot | 4.964 | 0.554 | 0.11x |
| chicken/integ2 | 261.627 | 11.759 | 0.04x |

chicken: 62 programs, geometric mean 1.12x, median 1.17x, 22 at most 1x, 9 over 2x

bglstone: 15 programs, geometric mean 1.28x, median 1.26x, 6 at most 1x, 2 over 2x

## Against Hawk (December 2026)

[Hawk](https://github.com/djwatson/hawk) (commit 3e98803, November 2026) is
a tracing JIT: it interprets a program, and compiles the loops and
recursions it finds hot for the types it sees in them. Its times include
that compiling. The same x86-64 machine as above, 2026-12-27, two programs
at a time, each program on the three in turn, the better of two runs
(r7rs-benchmarks) or the fastest within half a second (the others). It was
built with clang 18, without `preserve_none`, which its interpreter would
use from clang 19 on.

| r7rs-benchmarks, 57 programs | Hawk vs Chez Scheme | Quasischeme vs Chez Scheme | Quasischeme vs Hawk | faster than Hawk | faster than Chez |
|---|---:|---:|---:|---:|---:|
| 2026-12-27 | 0.60× | 0.68× | 1.12× | 15 | 35 |
| 2026-12-26 | 0.59× | 0.67× | 1.13× | 17 | 36 |
| 2026-12-24, evening | 0.59× | 0.75× | 1.27× | 13 | |
| 2026-12-24, morning | 0.57× | 0.90× | 1.58× | | |

Since the 24th: QSM-0.43 (vectors of flonums), 0.49 (slow calls found by
profiling), 0.52 (memory kept between collections) and 0.53 (strings of a
byte a character). Since the 26th: 0.55, which looks a symbol's name up in
place (`browse`, 1.85× Hawk's time from 2.38); the rest is as it was.

The other two suites were last timed on 2026-12-24:

| suite | programs | Hawk vs Chez Scheme | Quasischeme vs Chez Scheme | Quasischeme vs Hawk | faster than Hawk |
|---|---:|---:|---:|---:|---:|
| chicken-benchmarks | 61 | 0.53× | 0.73× | 1.37× | 18 |
| bglstone | 12 | 0.67× | 1.07× | 1.58× | 2 |

Hawk ahead: lists and symbols (`browse`, `read1`), `triangl` (a loop over a
vector, which takes as long written by hand in Common Lisp), characters from
ports (`cat`), returns from deep recursion (`ack`). Hawk behind:
continuations (`ctak`, `fibc`), complex numbers (`mbrotZ`), flonums passed
from call to call (`fibfp`), recursion through lists (`ntakl`). Hawk has no
bitwise operations, so two of Chicken's programs and one of Bigloo's don't
run, and two more of Bigloo's have no time for it here.

r7rs-benchmarks, seconds, farthest from Hawk first, the better of two
rounds on all three:

| benchmark | Hawk | Chez Scheme | Quasischeme | vs Hawk | vs Chez Scheme |
|---|---:|---:|---:|---:|---:|
| triangl | 0.71 | 2.10 | 1.52 | 2.15× | 0.73× |
| read1 | 0.68 | 0.72 | 1.38 | 2.03× | 1.92× |
| ack | 1.76 | 2.31 | 3.43 | 1.95× | 1.49× |
| sum1 | 0.27 | 1.01 | 0.52 | 1.92× | 0.52× |
| cat | 0.94 | 1.83 | 1.80 | 1.92× | 0.98× |
| browse | 0.92 | 1.19 | 1.69 | 1.85× | 1.42× |
| puzzle | 0.87 | 2.19 | 1.53 | 1.75× | 0.70× |
| ray | 0.56 | 1.99 | 0.93 | 1.64× | 0.47× |
| scheme | 2.08 | 2.20 | 3.37 | 1.62× | 1.53× |
| nboyer | 1.31 | 2.11 | 2.04 | 1.56× | 0.97× |
| equal | 0.47 | 0.63 | 0.71 | 1.51× | 1.12× |
| string | 0.21 | 3.06 | 0.31 | 1.48× | 0.10× |
| paraffins | 1.81 | 5.73 | 2.67 | 1.48× | 0.47× |
| cpstak | 4.06 | 3.25 | 5.99 | 1.48× | 1.85× |
| deriv | 1.24 | 0.95 | 1.77 | 1.43× | 1.86× |
| wc | 1.08 | 1.45 | 1.52 | 1.41× | 1.05× |
| takl | 2.08 | 4.46 | 2.88 | 1.38× | 0.65× |
| mperm | 3.84 | 10.19 | 5.30 | 1.38× | 0.52× |
| simplex | 1.06 | 2.37 | 1.46 | 1.37× | 0.62× |
| conform | 1.61 | 2.08 | 2.20 | 1.36× | 1.05× |
| nqueens | 4.57 | 5.57 | 6.16 | 1.35× | 1.11× |
| pnpoly | 1.30 | 4.25 | 1.75 | 1.34× | 0.41× |
| maze | 0.55 | 0.81 | 0.74 | 1.34× | 0.91× |
| fft | 0.16 | 2.04 | 0.21 | 1.29× | 0.10× |
| compiler | 2.25 | 2.22 | 2.88 | 1.28× | 1.30× |
| quicksort | 2.87 | 4.05 | 3.65 | 1.27× | 0.90× |
| earley | 1.77 | 3.88 | 2.18 | 1.23× | 0.56× |
| lattice | 2.41 | 2.85 | 2.92 | 1.21× | 1.02× |
| sboyer | 0.73 | 0.94 | 0.88 | 1.21× | 0.94× |
| dynamic | 2.20 | 2.30 | 2.56 | 1.16× | 1.11× |
| diviter | 1.71 | 1.80 | 1.96 | 1.15× | 1.09× |
| graphs | 2.00 | 2.03 | 2.20 | 1.10× | 1.08× |
| gcbench | 0.85 | 0.86 | 0.93 | 1.10× | 1.08× |
| array1 | 2.20 | 8.05 | 2.39 | 1.09× | 0.30× |
| peval | 1.89 | 1.92 | 2.05 | 1.08× | 1.07× |
| tak | 1.80 | 1.50 | 1.94 | 1.08× | 1.29× |
| nucleic | 0.96 | 1.89 | 1.03 | 1.07× | 0.55× |
| destruc | 1.75 | 2.20 | 1.83 | 1.05× | 0.83× |
| pi | 0.19 | 0.47 | 0.19 | 1.03× | 0.41× |
| mbrot | 0.80 | 5.02 | 0.82 | 1.02× | 0.16× |
| matrix | 1.30 | 1.20 | 1.32 | 1.02× | 1.11× |
| tail | 0.66 | 2.35 | 0.66 | 1.00× | 0.28× |
| sum | 1.22 | 2.52 | 1.21 | 0.99× | 0.48× |
| sumfp | 0.79 | 3.43 | 0.78 | 0.99× | 0.23× |
| mazefun | 1.79 | 2.12 | 1.74 | 0.98× | 0.82× |
| bv2string | 0.52 | 1.01 | 0.49 | 0.94× | 0.48× |
| fib | 3.65 | 3.18 | 3.38 | 0.92× | 1.06× |
| parsing | 1.81 | 2.69 | 1.66 | 0.92× | 0.62× |
| divrec | 2.44 | 2.10 | 2.18 | 0.89× | 1.04× |
| ntakl | 2.07 | 4.45 | 1.85 | 0.89× | 0.41× |
| primes | 0.78 | 0.83 | 0.68 | 0.86× | 0.81× |
| chudnovsky | 0.13 | 0.21 | 0.10 | 0.79× | 0.48× |
| slatex | 4.07 | 2.18 | 2.56 | 0.63× | 1.18× |
| fibfp | 1.09 | 2.33 | 0.61 | 0.56× | 0.26× |
| mbrotZ | 4.02 | 4.13 | 1.83 | 0.46× | 0.44× |
| fibc | 0.59 | 0.45 | 0.15 | 0.26× | 0.34× |
| ctak | 0.97 | 0.60 | 0.12 | 0.12× | 0.20× |

### The other modes

| | programs | 12-24, morning | 12-24, evening | 2026-12-26 | 2026-12-27 | faster than its own system |
|---|---:|---:|---:|---:|---:|---:|
| `--racket` vs Racket CS 9.3 (bench/workloads.py) | 110 | 0.96× | 0.90× | 0.83× | 0.81× | 67 |
| `--guile` vs Guile 3.0.9 (r7rs-benchmarks, `guild compile -O3`) | 56 | 0.60× | 0.53× | 0.38× | 0.29× | 52 |

On the 26th each system's time is the better of two runs, hours apart (Guile
mode's of two in a row, and Guile's of one that day and one on the 24th).
That matters for the systems that are compared with: from the morning to
the evening Racket took 9% longer on average, and up to 76% longer on
programs that allocate a lot (`gcbench`, `graphs`), with nothing else
running. The two pairs of runs alone give 0.86 and 0.79. On the 27th: the
better of two runs, one after the other, of Racket too; Guile's own times are
the earlier ones. One of the 110 takes longer than on the 26th, `transducers` by
45%: Racket mode no longer names a lambda twice, and by the second name cp0 had
come to inline one more procedure there. (QSM-0.56, later that day, inlines it by
design: 0.50 ms a sample, from 0.62.)

Guile mode, since the 26th (QSM-0.55), seconds:

| benchmark | before | after | Guile |
|---|---:|---:|---:|
| read1 | 11.1 | 1.0 | 10.6 |
| sum1 | 9.8 | 0.8 | 8.4 |
| dynamic | 11.2 | 4.7 | 9.3 |
| cat | 9.3 | 4.1 | 43.6 |
| mbrotZ | 6.7 | 1.7 | 24.7 |
| slatex | 11.3 | 7.4 | 12.2 |
| compiler | 8.6 | 6.0 | 3.5 |
| wc | 4.8 | 2.7 | 18.0 |
| fibfp | 2.4 | 0.7 | 13.0 |
| parsing | 4.0 | 2.3 | 5.5 |
| puzzle | 3.2 | 2.0 | 7.6 |
| mbrot | 1.9 | 0.7 | 1.9 |
| maze | 1.6 | 1.0 | 2.4 |

Furthest behind: in Racket mode `scheme-c2` 2.4×, `scheme-i` and `dderiv`
2.2×, `nfa` 2.0×; in Guile mode `string` and `pi` 2.2×, `compiler` 1.7×.
`equal` crashes in Guile.

## History

Late October 2026, from 1.37× Chez's time (full continuations) to the
figures above: the optimizer's passes after Chez's (`cp0`, `cptypes`
with flonum versions of procedures, `cpletrec`; docs/optimizations.md);
a program's own definitions bound locally rather than as global
locations; `map` and `for-each` on one list open-coded; frame pointers
restored only after calls that need it; smaller thread stacks, so that
a collection has less stack to scrub.

### Early October 2026: what made the difference

From 3.0× Chez's time to 1.44× escape-only (an earlier run on the same
machine, then the first run), in order of effect:

- **Definitions as `letrec`** (src/psyntax.lisp, `definitions-as-letrec`).
  psyntax expands a body's definitions as `letrec*`: variables bound to
  `#f`, then assigned. Assigned and closed over, each was boxed by SBCL,
  and every call to a program's procedure was a `funcall` through the
  box. A variable assigned once to a lambda is now bound by a `letrec`,
  which the translator makes a `labels` function, called directly; one
  that aliases another such procedure or a primitive is replaced by it.
  Big programs, whose procedures would make one code object too big for
  SBCL, get top-level definitions instead (`hoist-definitions`).
- **Inline boolean tests.** core.lisp declared `truep` and `true?` inline
  with `proclaim`, which works only at load time, so every Scheme `if`
  whose test wasn't already a Lisp boolean was a call.
- **`(void)` as a constant**: psyntax's unspecified value, from every
  one-armed `if`, `when`, `unless` and `cond` without `else`, was a call.
- **Inline fixnum and flonum arithmetic** for two-argument `+`, `-` and
  `*` (src/numbers.lisp), like the comparisons'.
- **Primitives open-coded again**: the R6RS layer had replaced `memq`
  and `memv` with closure-calling versions, and R7RS's character
  comparisons with an n-ary wrapper around the built-in n-ary ones;
  `case` on symbols uses `memq`; `map` is no longer kept from being
  open-coded.
- **R7RS records** define procedures of the program's own instead of
  closures from the procedural record API.
- **`equal?`**: a typed first pass, and union-find for big or cyclic
  data.

Biggest gains: `lattice` 23.2 → 2.9 s, `parsing` 11.2 → 1.4 s, `takl`
11.1 → 2.5 s, `wc` 7.5 → 1.1 s, `sum` 8.9 → 2.0 s, `gcbench` 4.7 →
1.0 s, `conform` 9.0 → 2.5 s.

