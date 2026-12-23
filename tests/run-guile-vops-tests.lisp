; -*- Mode: Lisp; Syntax: Common-Lisp; Package: CL-USER -*-

;;;; The VOPs of Guile's VM (src/guile/vm-vops.lisp) against Lisp's own
;;;; arithmetic: tests/guile-vm/vops.lisp, as a suite.  It needs no
;;;; installed Guile.
;;;;
;;;; Usage:  sbcl --dynamic-space-size 4GB --script tests/run-guile-vops-tests.lisp

(load (merge-pathnames "guile-vm/vops.lisp"
		       (make-pathname :name nil :type nil :defaults (or *load-truename* *load-pathname*))))
