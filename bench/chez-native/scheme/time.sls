;;; See base.sls.
(library (scheme time)
  (export current-jiffy current-second jiffies-per-second)
  (import (chezscheme))
  (define (nanoseconds t) (+ (* 1000000000 (time-second t)) (time-nanosecond t)))
  (define (current-jiffy) (nanoseconds (current-time 'time-monotonic)))
  (define (jiffies-per-second) 1000000000)
  (define (current-second) (/ (inexact (nanoseconds (current-time 'time-utc))) 1e9)))
