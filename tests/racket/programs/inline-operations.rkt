#lang racket/base
;; What the linklet compiler does inline (src/racket/linklet/inline.lisp),
;; where the inline case isn't the whole story: struct operations on
;; subtypes, chaperones, applicable structs and wrong arguments; flonum
;; and fixnum vectors; bitwise operations past the fixnums; boxes with
;; chaperones; and loops long enough to need constant stack.
(require racket/flonum racket/fixnum racket/unsafe/ops)
(define-syntax-rule (try e)
  (with-handlers ([exn:fail:contract:arity? (lambda (x) 'arity)]
                  [exn:fail:contract? (lambda (x) 'contract)])
    e))

(define early (try (point 1 2)))	; before its definition
(struct point (x [y #:mutable]) #:transparent)
(struct point3 point (z))
(struct counter (n) #:property prop:procedure (lambda (self k) (+ k (counter-n self))))
(struct positive-point (x) #:guard (lambda (x name) (if (> x 0) x (error 'positive "no"))))
(struct filled (a [b #:auto]) #:auto-value 7 #:transparent)
(define p (point 1 2))
(define q (point3 3 4 5))
(define c (counter 10))
(displayln early)
(displayln (list (point-x p) (point-y p) (point-x q) (point-y q) (point3-z q)))
(displayln (list (point? p) (point? q) (point3? p) (point3? q) (point? c) (point? 5) (point? car) (counter? c)))
(set-point-y! p 20)
(set-point-y! q 40)
(displayln (list (point-y p) (point-y q) p))
(displayln (list (c 1) (counter-n c) (procedure? c)))
(displayln (list (try (point-x 5)) (try (point-x c)) (try (point3-z p)) (try (set-point-y! 'a 1)) (try (point 1))))
(displayln (list (positive-point-x (positive-point 3)) (with-handlers ([void (lambda (x) 'refused)]) (positive-point -1))))
(displayln (list (filled-a (filled 1)) (filled-b (filled 1)) (filled 2)))
(define watched
  (chaperone-struct p point-x (lambda (self v) (displayln (list 'read v)) v)
                    set-point-y! (lambda (self v) (displayln (list 'set v)) v)))
(displayln (list (point? watched) (point-x watched)))
(set-point-y! watched 21)
(displayln (list (point-y watched) (point-y p) (unsafe-struct-ref p 1) (unsafe-struct*-ref q 2)))
;; a struct type defined inside a procedure: one for each call
(define (local-type)
  (struct item (v))
  (values item item? item-v))
(define-values (make-a a? a-v) (local-type))
(define-values (make-b b? b-v) (local-type))
(displayln (list (a? (make-a 1)) (a? (make-b 1)) (a-v (make-a 8)) (try (a-v (make-b 1)))))

(define v (flvector 1.0 2.0 3.0))
(flvector-set! v 1 (fl+ (flvector-ref v 0) (fl* 2.0 (flvector-ref v 2))))
(displayln (list v (flvector-length v) (flvector? v) (flvector? (vector 1.0))
                 (try (flvector-ref v 3)) (try (flvector-ref v -1)) (try (flvector-set! v 0 1)) (try (fl+ 1.0 2))))
(displayln (list (fl- 0.0) (flsqrt -0.0) (flsqrt -4.0) (flmin 1.0 +nan.0) (flmax 2.0 3.0) (fl/ 1.0 0.0)
                 (unsafe-fl- (unsafe-fx->fl 3) 0.5) (unsafe-flabs -2.0)))
(define fv (fxvector 1 2 3))
(fxvector-set! fv 0 9)
(displayln (list (fxvector-ref fv 0) (fxvector-length fv) (try (fxvector-ref fv 3))))
(displayln (list (bitwise-and (expt 2 70) (sub1 (expt 2 71))) (bitwise-ior 1 (expt 2 64)) (bitwise-xor -1 5) (bitwise-not 0)
                 (arithmetic-shift 1 70) (arithmetic-shift (expt 2 70) -69) (arithmetic-shift -5 -1)
                 (bitwise-bit-set? -1 200) (bitwise-bit-set? 4 2) (try (bitwise-and 1.0 1))))
(displayln (list (add1 1.5) (sub1 1/2) (try (add1 'a)) (void? (void)) (void? #f)))
(define b (box 1))
(define cb (chaperone-box b (lambda (b v) (displayln (list 'unbox v)) v) (lambda (b v) v)))
(displayln (list (unbox b) (unbox cb) (box? cb) (try (unbox 1))))

;; bytes displayed are written as they are, UTF-8 or not
(define out (open-output-bytes))
(display #"a\377b" out)
(display 'sym out)
(display "\u3bb" out)
(display -12 out)
(displayln #"\200" out)
(write (get-output-bytes out))
(newline)

;; constant stack: each iteration's body may capture a continuation
(define cell (vector 0 (lambda (x) (add1 x))))
(define (step) (vector-set! cell 0 ((vector-ref cell 1) (vector-ref cell 0))))
(let ([n (string->number "3000000")])
  (for ([i (in-range n)]) (step))
  (let loop ([i 0])
    (when (< i n)
      (let-values ([() (begin (step) (values))])
        (loop (add1 i)))))
  (displayln (vector-ref cell 0)))
(define (marks n)
  (with-continuation-mark 'depth n
    (if (zero? n)
        (continuation-mark-set->list (current-continuation-marks) 'depth)
        (marks (sub1 n)))))
(displayln (marks 1000))
