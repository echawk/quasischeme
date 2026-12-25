# QSM-6.16 — Files with any name

- **Status:** done
- **Branch:** `ticket/QSM-6.16-file-names`
- **Builder:** Claude
- **Date:** 2026-12-25

Common Lisp reads `a*.txt` as a pathname with a wildcard in it, and opening
one is an error. So in R7RS, R6RS and Chez mode `(open-output-file "a*.txt")`
failed, and so did running a program with such a name. Guile and Racket mode
already took names as they are.

`qs:file-pathname` (`src/core.lisp`) makes the pathname of the file that a
string names, and the procedures that open and delete files use it. A leading
`~` is still the home directory. Chez mode's own file procedures (`delete-file`,
`file-regular?`, `get-mode` ...) gave the system Lisp's escaped name: now the
name itself.

`qs:file-present-p` asks whether there is such a file with one `access` call on
SBCL. `probe-file` made one for each directory in the name as well. `slatex`,
which does little but ask, open and delete, spent 9% of its time there.
