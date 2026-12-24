# Benchmarks

`r7rs-benchmarks/` is a vendored copy of ecraven's
[r7rs-benchmarks](https://github.com/ecraven/r7rs-benchmarks) (commit
`85f6acd`, February 2026). It is the suite behind the usual
cross-implementation comparison at
<https://ecraven.github.io/r7rs-benchmarks/>. The benchmarks are
Larceny's R7RS benchmarks, "taken with kind permission from the Larceny
project, based on the Gabriel and Gambit benchmarks". Clinger's `bench`
driver is included.

**Provenance and licences.** The upstream repository has no licence
file. Most benchmarks are public domain or carry their authors' notices,
which are kept intact: Olin Shivers, William D Clinger, Al Petrofsky.
`alexpander.scm` is dual-licensed under a BSD-style licence or the GPL,
and is used here under the BSD-style terms. Only `src/`, `inputs/`, the
`bench` driver, `Makefile` and `README.org` are copied (with an empty
`outputs/` and a `.gitignore` for the results). ecraven's
published results, graphs and HTML are not.

**Local changes** to `bench` (the first six are marked `QUASISCHEME:`
there):

- `quasischeme`, run as `bin/quasischeme prog.scm < input`; its
  implementation name is defined in `src/Quasischeme-postlude.scm`.
- `chez-akku`: Chez Scheme with Akku's `akku-r7rs` libraries on
  `CHEZ_LIBDIRS`, and no prelude. Chez 10 has no R7RS libraries of its
  own, and allows only one `import` per program.
- `chez-native`: Chez Scheme with its own procedures under R7RS's names
  (`chez-native/`, which needs nothing installed). Akku's libraries
  redefine some of them, slower, so this is Chez at its best and the fairer
  opponent.
- `hawk`: [Hawk](https://github.com/djwatson/hawk), the command `HAWK`.
- `gauche-local`: Gauche without SLIB. The stock postlude imports SLIB
  only to get the version string.
- `BENCH_TEMP` sets where the assembled programs go (default
  `/tmp/r7rs-benchmarks`), and `CHEZ_LIBDIRS` replaces a hard-coded
  path.

## Other suites

`suites.py` times two more suites on Quasischeme and on Chez with its own
procedures, fetched at a fixed commit: Mario Goulart's
[chicken-benchmarks](https://github.com/mario-goulart/chicken-benchmarks)
(62 programs of its 69) and Manuel Serrano's
[bglstone](https://github.com/manuel-serrano/bglstone), Bigloo's (15 of its
Gambit versions). The rest need files or forms of their own system's.
`workloads.py` is Racket mode's comparison with Racket CS.

```sh
python3 bench/suites.py setup
python3 bench/suites.py run --chez scheme     # suites-results.json
python3 bench/suites.py table
HAWK=... HAWK_LIBS=.../lib/srfi2 python3 bench/suites.py run --system hawk
```

Hawk has R7RS's procedures and no others, so `hawk-native/` gives it the
fixnum, flonum and hash table operations the programs use.

Others looked at repeat r7rs-benchmarks' programs: Gambit's `bench/`, which
it descends from, and pycket-bench.

`real-world/` runs whole programs that people wrote for Chez, Guile and
Racket (a proof assistant, a console emulator, compilers, a blog) here and on
their own system; [docs/real-world.md](../docs/real-world.md) has the
results and what they say.

## Running

On GitHub, the Benchmarks workflow (`.github/workflows/bench.yml`,
started by hand from the Actions tab) runs every benchmark with full
continuations (the default) and escape-only, and tables both in its
summary. Locally:

```sh
make -C contrib/cli                               # build bin/quasischeme
bench/run.sh                                      # Quasischeme, every benchmark
bench/run.sh quasischeme chez-akku guile -- fib tak nqueens
bench/run.sh modes                                # each of Quasischeme's modes
python3 bench/summarize.py                        # table of results.* so far
python3 bench/summarize.py --update bench/RESULTS.md README.md   # regenerate the docs' tables
```

Each benchmark is one program: the benchmark, `common.scm` (the timing
harness) and a postlude. Its input is read from stdin. The time reported
is that of the benchmark's own loop, measured with `current-jiffy`, so
the time Quasischeme spends expanding, translating and compiling the
program with SBCL is not included. That time *is* charged against
`CPU_LIMIT` (300 s by default), however.

`modes` runs the programs in each of `bin/quasischeme`'s modes:
`quasischeme` (R7RS), and `quasischeme-r6rs`, `-r5rs`, `-chez`,
`-guile` and `-racket` (`--racket=linklet`), each its own column. R6RS,
Chez and Guile mode take the programs as they are. Racket mode's
programs are `racket/base` modules with a prelude of the R7RS names it
lacks (`src/QuasischemeRacket-prelude.scm`); `racket-base` runs
Racket itself on the same modules. R5RS mode's prelude defines R7RS
names in R5RS, so the programs that need more than R5RS can provide
(bytevectors, `let-values`, string ports) crash; and as R5RS has no
clock, its times are of the whole run measured from outside, startup
and compilation included.

## Against Racket CS, by small programs

`workloads.py` times Racket mode and Racket CS on the 110 programs of the
[published comparison](https://github.com/soegaard/webracket)
(webracket's `benchmarks/closures`, MIT licence, fetched at a fixed
commit and not copied here). They range from a few microseconds'
work to a few hundred milliseconds', each repeated in one process until
it is warm.

```sh
make -C contrib/cli                        # build bin/quasischeme
python3 bench/workloads.py setup           # fetch and write the programs (needs racket)
python3 bench/workloads.py run             # time both systems, about 15 minutes
python3 bench/workloads.py run ack meteor  # only these
python3 bench/workloads.py table           # Markdown, the largest ratio first
```

`workloads/results.json` holds the last recorded times, of one machine.
After a change, time Quasischeme alone and compare:

```sh
python3 bench/workloads.py run --system quasischeme
git show HEAD:bench/workloads/results.json > /tmp/before.json
python3 bench/workloads.py table --before /tmp/before.json
```

Ratios are only of times from one machine: on another, run both systems.
A program's first run compiles it, which its times don't count but its
collections may: run twice to compare small differences.

## Results

See `RESULTS.md`. Its tables, and the ratios in the top-level README,
sit between `<!-- bench KIND ARGS -->` and `<!-- /bench -->` markers;
`summarize.py --update` rewrites what is between them from the
`results.*` files and leaves the rest alone. The kinds (`table`,
`summary`, `pairs`, `geomean`) are described at the top of
`summarize.py`. Systems are named by their results files: `ChezAkku`,
`Quasischeme`, `QuasischemeGuile`, `RacketBase` and so on.
