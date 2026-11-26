;;; Comparisons of choices (an ite of integers) as shakedown makes them:
;;; one that is false in every case stays a term (term.fx, at t-<), so
;;; the loop below unwinds to its bound and its unwinding check is made.
;;; shakedown's report (--solver lockpick, --verbose) has the same checks.

(import (scheme base))

(define (count n)
  (let loop ((i 0) (s 0))
    (if (< i n) (loop (+ i 1) (+ s 7)) s)))

(define-proof (zero-or-one)
  (let* ((c (any-integer)) (n (if (= c 0) 0 1)))
    (assert (>= (count n) 0))))

(define-proof (at-most)
  (let* ((c (any-integer)) (n (if (= c 0) 0 1)))
    (assert (<= (count n) 7))
    (assert (if (<= 2 n) #f #t))))
