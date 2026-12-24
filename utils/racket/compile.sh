#!/bin/sh
# Compile Racket's collections ahead of the programs that use them, into
# the cache of compiled code that racket mode keeps (docs/racket-guide.md,
# "The first run").  Racket is installed with its collections compiled;
# without this the first program to use racket/base waits a minute for
# them, and the first typed one ten.
#
# Usage: sh utils/racket/compile.sh [--typed] [MODULE ...]
#   racket, which holds most of what programs require, and then MODULE ...,
#   side by side; --typed adds Typed Racket and math (which
#   utils/racket/packages.sh fetches).
# It takes 5 minutes, and 10 more with --typed; each process takes up to
# 1.5 GB.  QUASISCHEME names the binary (default: bin/quasischeme).  Run it
# again after a build: another build's code isn't used.
set -e
cd "$(dirname "$0")/../.."
QUASISCHEME=${QUASISCHEME:-$PWD/bin/quasischeme}
[ -x "$QUASISCHEME" ] || { echo "No $QUASISCHEME: run make -C contrib/cli first." >&2; exit 1; }
[ -d build/external/racket ] || { echo "No Racket source: run utils/racket/setup.sh first." >&2; exit 1; }
if [ "$1" = --typed ]; then shift; set -- "$@" typed/racket math/base; fi

start=$(date +%s)
# a module in the language too, not only a require of it: what expands one
# is compiled when it's first used
compile() {
  if "$QUASISCHEME" --racket -l racket/base -l "$1" \
       -e "(let ([l '$1]) (when (memq l '(racket typed/racket)) (eval \`(module m ,l (define x 1)))))" \
       > /dev/null; then
    echo "$1: $(($(date +%s) - start)) s"
  else
    echo "$1: failed" >&2; return 1
  fi
}
compile racket
pids=; status=0
for module; do
  compile "$module" &
  pids="$pids $!"
done
for p in $pids; do wait "$p" || status=1; done
exit $status
