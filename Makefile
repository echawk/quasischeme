# Quasischeme.  The Lisp side is built with ASDF (quasischeme.asd);
# this is for what isn't: running the tests, and regenerating the
# checked-in generated files from source (see boot/README.md).

SBCL ?= sbcl

.PHONY: bootstrap bootstrap-all bootstrap-pso bootstrap-psyntax bootstrap-check clean \
	test test-reports test-escape test-cli test-srfi test-programs test-guile test-chez test-all precompile-srfi fuzz

# Tests.  `make test` runs every suite in the default mode (full
# continuations, src/continuations.lisp); `make test-escape` the
# standards' suites with escape-only continuations (--continuations=escape);
# `make test-cli` builds and tests the command
# line; `make test-srfi` builds it and runs the bundled SRFIs' tests
# (src/srfi/tests/, tests/run-srfi-tests.sh; SRFIS="1 13" for some);
# `make test-all` all four.  `make test-programs` builds it and runs the
# programs in tests/programs/ (tests/run-program-tests.sh; PROGRAMS=
# "kanren.lisp" for some), which use Common Lisp libraries from
# Quicklisp and C libraries, so it needs Quicklisp and is apart.  Each suite prints its tally, and the
# make stops at the first one that fails to finish.  The compiled-library
# cache is off, so a stale cache can't hide anything.
SCHEME_RUN = QUASISCHEME_LIBRARY_CACHE=0 $(SBCL) --dynamic-space-size 1GB \
	--control-stack-size 64MB --script

# A suite that hangs is stopped, and says where its threads were
SUITE_SECONDS = 900
CAP = scripts/cap $(SUITE_SECONDS) env

SUITES = syntax-case core-language library interop srfi-system r5rs r7rs r6rs continuation reports report-api sbcl optimizer fast-layer guile-vops

test:
	@# one run first, so ASDF compiles whatever is stale once
	@$(SCHEME_RUN) tests/run-syntax-case-tests.lisp | tail -1
	@for t in $(filter-out syntax-case,$(SUITES)); do \
	  $(CAP) $(SCHEME_RUN) tests/run-$$t-tests.lisp > /tmp/quasischeme-test-$$t.log 2>&1; \
	  grep -hE "tests passed|of [0-9]+ tests" /tmp/quasischeme-test-$$t.log \
	    || { tail -100 /tmp/quasischeme-test-$$t.log; \
		 echo "$$t: no result; see /tmp/quasischeme-test-$$t.log"; exit 1; }; \
	done

# The older reports' conformance tests (tests/reports/, docs/reports.md),
# R4RS, IEEE 1178, R3RS, R2RS and the Revised Report; REPORTS="r4rs r2rs" for some.
test-reports:
	@$(SCHEME_RUN) tests/run-reports-tests.lisp $(REPORTS)

test-escape:
	@for t in r5rs r7rs r6rs; do \
	  $(SCHEME_RUN) tests/run-$$t-tests.lisp --continuations=escape > /tmp/quasischeme-test-escape-$$t.log 2>&1; \
	  grep -hE "tests passed|of [0-9]+ tests" /tmp/quasischeme-test-escape-$$t.log \
	    | sed 's/^/escape-only continuations: /' \
	    || { echo "$$t: no result; see /tmp/quasischeme-test-escape-$$t.log"; exit 1; }; \
	done

# Random programs under several compiler configurations (tests/fuzz/)
fuzz:
	python3 tests/fuzz/difftest.py --count $(or $(COUNT),20)

test-cli:
	$(MAKE) -C contrib/cli test

test-srfi:
	@echo "Building bin/quasischeme (log: /tmp/quasischeme-cli-build.log) ..."
	@$(MAKE) -C contrib/cli > /tmp/quasischeme-cli-build.log 2>&1 \
	  || { tail -20 /tmp/quasischeme-cli-build.log; exit 1; }
	@sh tests/run-srfi-tests.sh bin/quasischeme $(SRFIS)

# Guile's own test suite (vendor/guile-test-suite) on the --guile mode
# (src/guile/, docs/guile.md): each file in its own process, JOBS at a
# time (6), each under LIMIT seconds (300).  Needs a Guile 3.0
# installation, whose Scheme sources the mode loads.  GUILE_TESTS="hash
# alist" for some.
test-guile:
	@sh tests/run-guile-tests.sh $(GUILE_TESTS)

# Chez Scheme's mats (vendor/chez-mats) on the --chez mode (src/chez/,
# docs/chez.md): each file in its own process, JOBS at a time (6), each
# under LIMIT seconds (120).  CHEZ_MATS="5_1 hash" for some.
test-chez:
	@echo "Building bin/quasischeme (log: /tmp/quasischeme-cli-build.log) ..."
	@$(MAKE) -C contrib/cli > /tmp/quasischeme-cli-build.log 2>&1 \
	  || { tail -20 /tmp/quasischeme-cli-build.log; exit 1; }
	@sh tests/run-chez-mats.sh $(CHEZ_MATS)

test-programs:
	@echo "Building bin/quasischeme (log: /tmp/quasischeme-cli-build.log) ..."
	@$(MAKE) -C contrib/cli > /tmp/quasischeme-cli-build.log 2>&1 \
	  || { tail -20 /tmp/quasischeme-cli-build.log; exit 1; }
	@SBCL=$(SBCL) sh tests/run-program-tests.sh bin/quasischeme $(PROGRAMS)

test-all: test test-escape test-cli test-srfi

# Expand and compile every bundled SRFI library into the library cache
# (~/.cache/quasischeme/libraries, or $$QUASISCHEME_LIBRARY_CACHE_DIRECTORY),
# for both continuation modes, so that programs load them compiled from
# the start.  (bin/quasischeme --precompile-srfi does one mode.)
precompile-srfi:
	@echo "Building bin/quasischeme (log: /tmp/quasischeme-cli-build.log) ..."
	@$(MAKE) -C contrib/cli > /tmp/quasischeme-cli-build.log 2>&1 \
	  || { tail -20 /tmp/quasischeme-cli-build.log; exit 1; }
	@echo "Full continuations (the default):"
	@bin/quasischeme --precompile-srfi
	@echo "Escape-only continuations (--continuations=escape):"
	@bin/quasischeme --continuations=escape --precompile-srfi

# Everything, in order:
#  1. the .qso files (and spack.lisp), in some other Scheme: $(SCHEME)
#     if set (e.g. make bootstrap SCHEME=guile), else the first found;
#  2. then, with Quasischeme loaded from those, psyntax's image, from a
#     seed another Scheme builds from psyntax's sources: SEED=chez (the
#     default) with Chez Scheme, which has R6RS natively, or SEED=stage0
#     with any R5RS or R7RS-small Scheme through boot/stage0/
#     (STAGE0_HOST=chibi, the default, scheme48 or gauche).
SEED ?= chez

bootstrap: bootstrap-pso bootstrap-psyntax

# The same, with every Scheme installed for step 1, which must agree.
bootstrap-all:
	boot/bootstrap.sh --all
	SBCL=$(SBCL) boot/psyntax.sh --seed=$(SEED)

# src/*.qso and src/spack.lisp
bootstrap-pso:
	boot/bootstrap.sh

# vendor/psyntax/psyntax-quasischeme.pp
bootstrap-psyntax:
	SBCL=$(SBCL) boot/psyntax.sh --seed=$(SEED)

# Make everything without installing it, and check: the .qso files
# against what Quasischeme's own translator (loaded from src/) writes;
# the psyntax image, rebuilt from Chez's seed and from stage0's, each
# until it reproduces itself, against what's checked in.  The two seeds
# come from unrelated expanders, so their agreeing is evidence that
# neither put anything into the image that the sources don't say.
bootstrap-check:
	SBCL=$(SBCL) boot/bootstrap.sh --no-install --check
	SBCL=$(SBCL) boot/psyntax.sh --no-install --seed=chez
	cmp boot/build/psyntax/psyntax-quasischeme.pp vendor/psyntax/psyntax-quasischeme.pp
	SBCL=$(SBCL) boot/psyntax.sh --no-install --seed=stage0
	cmp boot/build/psyntax/psyntax-quasischeme.pp vendor/psyntax/psyntax-quasischeme.pp

clean:
	rm -rf boot/build
