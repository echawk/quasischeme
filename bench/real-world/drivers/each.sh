#!/bin/sh
# each.sh LIST COMMAND...: COMMAND on every file the file LIST names, in a
# home directory of its own; what the tests print, and which failed.
list=$1; shift
HOME=$TMPDIR/home; export HOME; mkdir -p "$HOME"
while read -r file; do
  "$@" "$file" </dev/null >"$TMPDIR/each.out" 2>&1; code=$?
  echo "$file $code"
  grep -a '^\*\*\* # of\|^\* FAIL' "$TMPDIR/each.out"
done < "$list"
