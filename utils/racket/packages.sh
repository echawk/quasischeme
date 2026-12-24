#!/bin/sh
# Fetch extra Racket packages (Typed Racket and what it needs) for --racket:
# shallow clones of the packages' github.com/racket repositories at the
# tag of the pinned release, into build/external/racket-pkgs/REPO/
# (gitignored).  A package not in a github.com/racket repository is cloned
# from the source pkgs.racket-lang.org gives for it, at the commit it
# lists (its checksum), into build/external/racket-pkgs/catalog/PACKAGE/.  Packages that Racket's own repository holds
# (build/external/racket/pkgs) are skipped.  Dependencies are resolved
# transitively from each package's info.rkt `deps`.
#
# Usage: sh utils/racket/packages.sh [PACKAGE...]
# The packages of earlier runs stay visible beside the new ones.
# Default: typed-racket-lib (typed/racket and typed/racket/base are in it;
# typed-racket-more adds typed/net, typed/db, ... and pulls in much more).
# RACKET_TAG overrides the tag (default v9.3), as in setup.sh.
# Makes the collections visible to --racket through
# build/external/racket/racket/etc/config.rktd (see the end of this file);
# the roots are also written, as a PLTCOLLECTS value, to
# build/external/racket-pkgs/pltcollects.
set -e
cd "$(dirname "$0")/../.."
TAG=${RACKET_TAG:-v9.3}
CORE=build/external/racket/pkgs
OUT=build/external/racket-pkgs
[ -d "$CORE" ] || { echo "run utils/racket/setup.sh first" >&2; exit 1; }
mkdir -p "$OUT"
[ $# -gt 0 ] || set -- typed-racket-lib

# The repository holding a package, when not named after it (minus -lib,
# -doc, -test, ...)
repo_of() {
  case "$1" in
    source-syntax|typed-racket*) echo typed-racket ;;
    srfi*) echo srfi ;;
    data-*) echo data ;;
    # subdirectories of a repository named for the first of them
    scribble-*) echo scribble ;;
    redex-*) echo redex ;;
    plot-*) echo plot ;;
    pict-*) echo pict ;;
    tex-table) echo gui ;;
    testing-util-lib) echo rackunit ;;
    images-*) echo images ;;
    drracket-*) echo drracket ;;
    deinprogramm-*) echo deinprogramm ;;
    scheme-lib) echo scheme-lib ;;
    mzscheme-lib) echo mzscheme ;;
    *) echo "$1" | sed -e 's/-lib$//' -e 's/-doc$//' -e 's/-test$//' ;;
  esac
}

# The dependencies named by a package's info.rkt: the strings of its
# `(define deps ...)` form, less keyword arguments' values
deps_of() {
  awk '
    /^\(define (build-deps|deps)/ { on = ($2 == "deps"); depth = 0 }
    on {
      line = $0; sub(/;.*/, "", line)
      gsub(/#:(version|platform) +("[^"]*"|\(.*\)|[^ )]+)/, "", line)
      gsub(/#:version +"[^"]*"/, "", line)
      n = split(line, ch, "")
      for (i = 1; i <= n; i++) { if (ch[i]=="(") depth++; else if (ch[i]==")") depth-- }
      while (match(line, /"[^"]*"/)) {
        print substr(line, RSTART + 1, RLENGTH - 2); line = substr(line, RSTART + RLENGTH)
      }
      if (depth <= 0 && NR > 0 && $0 ~ /\)/) on = 0
    }' "$1"
}

fetch_repo() {
  r=$1
  [ -d "$OUT/$r/.git" ] && return 0
  echo "fetching racket/$r at $TAG"
  git clone -q --depth 1 --branch "$TAG" "https://github.com/racket/$r" "$OUT/$r" 2>/dev/null \
    || { rm -rf "$OUT/$r"; return 1; }
  echo "  $(git -C "$OUT/$r" rev-parse HEAD)"
}

# A package from the catalog: its git source at the commit listed as its
# checksum.  Prints the directory holding its info.rkt.
fetch_catalog() {
  p=$1 dir=$OUT/catalog/$1
  entry=$(curl -fsSL "https://pkgs.racket-lang.org/pkg/$p") \
    || { echo "$p: not in racket/ repositories or the catalog" >&2; exit 1; }
  src=$(printf '%s' "$entry" | sed -n 's/.*(source \. "\([^"]*\)").*/\1/p' | head -1)
  sum=$(printf '%s' "$entry" | sed -n 's/.*(checksum \. "\([0-9a-f]*\)").*/\1/p' | head -1)
  url=$(printf '%s' "$src" | sed -e 's/^git+//' -e 's|^git://|https://|' -e 's/[#?].*//')
  sub=$(printf '%s' "$src" | sed -n 's/.*[?&]path=\([^#&]*\).*/\1/p')
  # a package of the main distribution (the catalog's source a
  # placeholder, or the release's zip): the release's source zip
  case "$src" in
    *empty.zip*|*download.racket-lang.org/releases/*)
      if [ ! -f "$dir/info.rkt" ]; then
        rel=${TAG#v}
        echo "fetching $p from the $rel release's packages" >&2
        mkdir -p "$dir"
        curl -fsSL -o "$dir.zip" "https://download.racket-lang.org/releases/$rel/pkgs/$p.zip" \
          && unzip -q -o "$dir.zip" -d "$dir" && rm -f "$dir.zip" \
          || { rm -rf "$dir" "$dir.zip"; echo "$p: no $rel release zip" >&2; exit 1; }
      fi
      echo "$dir"; return 0 ;;
  esac
  if [ ! -d "$dir/.git" ]; then
    echo "fetching $p from $url at $sum" >&2
    git init -q "$dir" && git -C "$dir" fetch -q --depth 1 "$url" "$sum" \
      && git -C "$dir" checkout -q FETCH_HEAD \
      || { rm -rf "$dir"; echo "$p: can't fetch $url at $sum" >&2; exit 1; }
  fi
  echo "$dir${sub:+/$sub}"
}

seen=" "
roots=
queue="$*"
while [ -n "$queue" ]; do
  set -- $queue; p=$1; shift; queue="$*"
  case "$seen" in *" $p "*) continue ;; esac
  seen="$seen$p "
  [ -f "$CORE/$p/info.rkt" ] && continue
  # not under github.com/racket, and unneeded by typed/racket/base (only
  # typed/net/cookies uses it): skipped rather than unpinned
  # native libraries for one platform: optional (math-lib's bignums, draw-lib's
  # cairo), and only in the catalog
  case "$p" in *-macosx|*-macosx-[0-9]*|*-win32-*|*-win32|*-linux|*-linux-*)
    echo "skipping $p (a platform's native libraries)"; continue ;; esac
  case "$p" in net-cookies*) echo "skipping $p (not a racket/ repository)"; continue ;; esac
  # already here, in a repository fetched for another package?
  r=$(ls -d "$OUT"/*/"$p"/info.rkt 2>/dev/null | sed -e "s|^$OUT/||" -e 's|/.*||' | grep -vx 'single\|catalog' | head -1)
  [ -n "$r" ] || r=$(repo_of "$p")
  if fetch_repo "$r" "$p"; then
    # a repository holds packages in subdirectories, or is one itself
    d=$OUT/$r/$p
    [ -f "$d/info.rkt" ] || d=$OUT/$r
  else
    d=$(fetch_catalog "$p")
  fi
  [ -f "$d/info.rkt" ] || { echo "$p: no info.rkt in $d" >&2; exit 1; }
  if grep -q "(define collection 'multi)" "$d/info.rkt"; then
    roots="$roots:$(pwd)/$d"
  else
    # a single-collection package: its collection is named by the package,
    # so a directory of links makes it visible beside the others
    # (`(define collection "syntax")`: source-syntax adds a file to syntax/)
    c=$(sed -n 's/^(define collection "\(.*\)").*/\1/p' "$d/info.rkt")
    mkdir -p "$OUT/single/$p"
    ln -sfn "$(pwd)/$d" "$OUT/single/$p/${c:-$p}"
    case "$roots" in *"$(pwd)/$OUT/single/$p"*) ;; *) roots="$roots:$(pwd)/$OUT/single/$p" ;; esac
  fi
  queue="$queue $(deps_of "$d/info.rkt" | tr '\n' ' ')"
done

# the roots of earlier runs, but for what has since been removed
if [ -f "$OUT/pltcollects" ]; then
  for d in $(tr ':' '\n' < "$OUT/pltcollects" | grep "^$(pwd)/$OUT/"); do
    case "$roots:" in *":$d:"*) ;; *) [ ! -d "$d" ] || roots="$roots:$d" ;; esac
  done
fi
printf '%s\n' "$(pwd)/build/external/racket/racket/collects$roots" > "$OUT/pltcollects"
# --racket reads PLTCOLLECTS only with the user-specific search paths on,
# which it turns off.  The source tree's config file (racket/etc/config.rktd,
# found as `config-dir`) is read either way, so it names the new roots.
ETC=build/external/racket/racket/etc
mkdir -p "$ETC"
dirs=$(echo "$roots" | tr ':' '\n' | sed -e '/^$/d' -e 's/.*/"&"/' | tr '\n' ' ')
printf '#hash((collects-search-dirs . (#f %s)))\n' "$dirs" > "$ETC/config.rktd"
echo "wrote $ETC/config.rktd"
