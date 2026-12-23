#lang racket/base

;; Write the programs of webracket's closure benchmarks, each as a
;; racket/base module that prints its answers and then, on stderr, a
;; "SAMPLE ms" line for each of its 36 timed batches.
;;
;;   racket bench/workloads/emit.rkt WEBRACKET-DIR OUTPUT-DIR
;;
;; The programs, their parameters and their expected answers are those of
;; WEBRACKET-DIR/benchmarks/closures/run.rkt (Jens Axel Søgaard, MIT
;; licence), and the module around each is the one its quasi.rkt writes,
;; which is behind the published QuasiScheme comparison.  That file can't
;; be required without webracket's compiler and packages, so its
;; definitions are read and evaluated here instead, without its requires
;; and its tests.  OUTPUT-DIR also gets expected.rktd, a list of (name
;; expected-output).

(require racket/list racket/file racket/string file/gunzip json racket/port racket/system)

(define-namespace-anchor here)

(define (load-definitions dir)
  (define ns (namespace-anchor->empty-namespace here))
  (parameterize ([current-namespace ns])
    (for-each namespace-require
              '(racket/base racket/list racket/file racket/string file/gunzip json racket/system))
    ;; what the reference answers are checked with
    (eval '(define (check-equal? a b) (unless (equal? a b) (error 'check "~s isn't ~s" a b))))
    (eval '(define (check-true a) (check-equal? a #t)))
    (eval '(define (lower-simple-parameters x) x))
    (define forms
      (call-with-input-file (build-path dir "run.rkt")
        (lambda (in)
          (read-line in)                ; #lang racket/base
          (let loop () (let ([x (read in)]) (if (eof-object? x) '() (cons x (loop))))))))
    (for ([form (in-list forms)])
      (case (and (pair? form) (car form))
        [(require provide module+) (void)]
        [(define-runtime-path)
         (eval `(define ,(cadr form) (simplify-path (build-path ,(path->complete-path dir) ,(caddr form)))))]
        [else (eval form)])))
  ns)

(define (emit-program out name requires bindings batch)
  ;; takr's hundred procedures are the module's own, as the original's are
  (define top-level? (eq? name 'takr))
  (displayln "#lang racket/base" out)
  (for ([form (in-list
               `(,@(if (null? requires) '() `((require ,@requires)))
                 ,@(if top-level? bindings '())
                 (define bench-samples (make-vector 36))
                 (write
                  (let ()
                    ,@(if top-level? '() bindings)
                    (let samples ([left 36] [answers '()])
                      (if (zero? left)
                          answers
                          (let* ([start (current-inexact-monotonic-milliseconds)]
                                 [answer ,(batch '(sub1 n))]
                                 [end (current-inexact-monotonic-milliseconds)])
                            (vector-set! bench-samples (- 36 left) (- end start))
                            (samples (sub1 left) (cons answer answers)))))))
                 (for ([v (in-vector bench-samples)]) (eprintf "SAMPLE ~a\n" v))))])
    (writeln form out)))

(module+ main
  (define args (current-command-line-arguments))
  (define ns (load-definitions (build-path (vector-ref args 0) "benchmarks" "closures")))
  (define output (path->complete-path (vector-ref args 1)))
  (make-directory* output)
  (define native-requires (eval 'native-requires ns))
  (define prepare! (eval 'prepare! ns))
  (define scratch (make-temporary-file "workloads~a" 'directory))
  (define expected
    (parameterize ([current-directory output] [current-namespace ns]
                   [current-output-port (open-output-nowhere)])
      (for/list ([j (in-list ((eval 'selected-jobs ns) "active110"))])
        (define case
          (prepare! j scratch #:batches 36 #:module? #t
                    #:emit (lambda (name bindings batch)
                             (call-with-output-file (format "~a.rkt" name) #:exists 'replace
                               (lambda (out)
                                 (emit-program out name (native-requires name) bindings batch))))))
        (list (hash-ref case 'name) (string-replace (hash-ref case 'expected) "#<void>" "")))))
  (delete-directory/files scratch)
  (call-with-output-file (build-path output "expected.rktd") #:exists 'replace
    (lambda (out) (for ([e (in-list expected)]) (writeln e out))))
  (printf "~a programs in ~a\n" (length expected) output))
