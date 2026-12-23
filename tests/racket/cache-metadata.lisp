;;;; Usage: sbcl --script tests/racket/cache-metadata.lisp
;;;; Set TMPDIR and XDG_CACHE_HOME to the test scratch directory.

(require :asdf)
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(pushnew (truename "./") asdf:*central-registry* :test #'equal)
(if (find-package "QL")
    (uiop:symbol-call "QL" "QUICKLOAD" :quasischeme/racket :silent t)
    (asdf:load-system :quasischeme/racket))

(in-package "QUASISCHEME-RACKET")

(uiop:with-temporary-file (:pathname fixture)
  (let* ((*racket-cache-directory*
           (uiop:merge-pathnames* (format nil "~A/" (pathname-name fixture))
                                 (uiop:pathname-directory-pathname fixture)))
         (compiled (make-compiled-linklet :deferred :strategy "linklet")))
    (setf (compiled-linklet-source-key compiled) "cache-metadata-test")
    (unwind-protect
         (let ((file (linklet-meta-file (linklet-key compiled))))
           (ensure-directories-exist file)
           (dolist (broken '("(NIL . 1)"
                             "(NIL NIL"
                             "#1=(NIL . #1#)"
                             "(NIL NIL NIL NIL (:WHOLE)) extra"
                             "(CL:NIL CL:NIL CL:NIL CL:NIL (:SPLIT 2 -1))"
                             "(#1=(CL:NIL . #1#) CL:NIL CL:NIL CL:NIL (:WHOLE))"
                             "(CL:NIL (EXPORT) CL:NIL CL:NIL (:WHOLE))"))
             (with-open-file (out file :direction :output :if-exists :supersede)
               (write-line broken out))
             (assert (null (linklet-from-meta compiled)))
             (write-linklet-meta compiled)
             (assert (equal (compiled-linklet-shape (linklet-from-meta compiled)) '(:whole))))
           (let ((published (uiop:read-file-string file)))
             (assert (eq :interrupted
                         (catch 'interrupted
                           (write-racket-cache-file
                            file 'character
                            (lambda (out)
                              (write-string "(NIL NIL" out)
                              (throw 'interrupted :interrupted))))))
             (assert (string= published (uiop:read-file-string file)))
             (assert (equal (uiop:directory-files *racket-cache-directory*) (list file))))
           (write-racket-cache-file
            file 'character
            (lambda (outer)
              (write-string "the first " outer)
              (write-racket-cache-file file 'character
                                       (lambda (inner) (write-string "the second writer" inner)))
              (assert (string= "the second writer" (uiop:read-file-string file)))
              (write-string "writer" outer)))
           (assert (string= "the first writer" (uiop:read-file-string file)))
           (assert (equal (uiop:directory-files *racket-cache-directory*) (list file))))
      (uiop:delete-directory-tree *racket-cache-directory* :validate t))))

(format t "~&RACKET-CACHE-METADATA: PASS~%")

(linklet-boot)
(let ((current-eval (make-parameter* #'identity)))
  (flet ((read-failure (file expected)
           (declare (ignore expected))
           (if (eq file :cached) (error "cache read failed") 42))
         (evaluation-failure (file expected)
           (declare (ignore expected))
           (assert (eq file :cached))
           (funcall (funcall current-eval) :module)
           (error "module evaluation failed")))
    (assert (= 42 (load-cached-zo #'read-failure :cached nil :source current-eval)))
    (assert (string= "module evaluation failed"
                     (handler-case
                         (load-cached-zo #'evaluation-failure :cached nil :source current-eval)
                       (error (e) (princ-to-string e)))))))
(format t "~&RACKET-CACHE-LOAD: PASS~%")

;; a linklet keeps in its .zo what it was compiled knowing of its imports,
;; so that compiling it again makes the same code
(let* ((*zo-forms* (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer t))
       (known (list (list (rsym "f") (list (rsym "g") 0 2) (list (rsym "map2") :host "map"))))
       (linklet (compile-linklet (with-input-from-string (in "(linklet ((g)) (f) (define-values (f) (lambda (x) (g (g x)))))") (read-racket in))
				 (rsym "keeps") nil known))
       (encoded (zo-encode linklet))
       (*zo-bytes* (cons (coerce *zo-forms* '(simple-array (unsigned-byte 8) (*))) 0))
       (read-back (zo-decode encoded)))
  (assert (equal known (compiled-linklet-imports-known linklet)))
  (assert (equal known (compiled-linklet-imports-known read-back))))
(format t "~&RACKET-CACHE-IMPORTS: PASS~%")
