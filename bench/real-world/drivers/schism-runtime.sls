;; What Schism's own run time gives it (rt/), for a Scheme that isn't Schism.
(library (%schism-runtime)
  (export %make-gensym %file-exists? %open-as-stdin)
  (import (rename (chezscheme) (file-exists? %file-exists?)))
  (define (%make-gensym s) (gensym s))
  (define (%open-as-stdin f) (current-input-port (open-input-file f))))
