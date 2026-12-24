;; The fixnum operations bench/suites.py's programs use, for Hawk, which
;; has only R7RS's: the generic ones, which it specializes as it compiles.
;; It has no bitwise operations, so a program that uses one doesn't run.
(define-library (rnrs arithmetic fixnums)
  (import (scheme base))
  (export (rename + fx+) (rename - fx-) (rename * fx*) (rename = fx=?)
          (rename < fx<?) (rename > fx>?) (rename <= fx<=?) (rename >= fx>=?)
          (rename zero? fxzero?) (rename max fxmax) (rename min fxmin)))
