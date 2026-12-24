;; The flonum operations bench/suites.py's programs use, for Hawk (see
;; fixnums.sld).
(define-library (rnrs arithmetic flonums)
  (import (scheme base) (scheme inexact))
  (export (rename + fl+) (rename - fl-) (rename * fl*) (rename / fl/)
          (rename = fl=?) (rename < fl<?) (rename > fl>?) (rename <= fl<=?) (rename >= fl>=?)
          (rename cos flcos) (rename sin flsin) (rename atan flatan) (rename sqrt flsqrt)))
