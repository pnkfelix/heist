;;; Proofs that (split): each path is run to the proof's end, as on
;;; shakedown, whose report (--solver lockpick) is the same.
;;;   p1: a split inside an arm of another (the loop of any-up-to).
;;;   p4: splits one after another.
;;;   q1 to q3: paths that end early, at a failed check or an error.
;;;   search: 20 and more splits each inside the rest of the one before.
;;;     (With an arm run where its split is, the continuations kept
;;;     doubled in size at each, and this did not end.)

(import (scheme base))

(define (any-up-to n)
  (let loop ((i 0))
    (if (or (= i n) (any-boolean)) i (loop (+ i 1)))))

(define-proof (p1 (split))
  (let ((n (any-up-to 3)))
    (assert (< n 3))))
(define-proof (p2 (split))
  (let ((b (any-boolean)))
    (assert (if b #f #t))))
(define-proof (p3 (split))
  (let* ((b (any-boolean)) (x (if b 1 2)))
    (assert (= x 2))))
(define-proof (p4 (split))
  (let* ((b (any-boolean)) (x (if b 1 2)) (c (any-boolean)) (y (if c 10 20)))
    (assert (= (+ x y) 21))))

(define-proof (q1 (split))
  (let ((n (any-up-to 2)))
    (assert (< n 1))
    (assert (< n 5))))
(define-proof (q2 (split))
  (let* ((n (any-up-to 2)) (v (make-vector n 0)))
    (vector-ref v 1)
    (assert (< n 5))))
(define-proof (q3 (split))
  (let* ((n (any-up-to 2)) (x (any-integer)))
    (if (< x n) (vector-ref (make-vector n 0) n))
    (assert (< n 5))))

;; A binary search whose loop does not end when x is below arr[lo] and
;; hi = lo (QuixBugs' find_first_in_sorted, its bug kept).
(define (find-first arr x)
  (let loop ((lo 0) (hi (vector-length arr)))
    (if (<= lo hi)
        (let ((mid (quotient (+ lo hi) 2)))
          (cond ((and (= x (vector-ref arr mid))
                      (or (= mid 0) (not (= x (vector-ref arr (- mid 1))))))
                 mid)
                ((<= x (vector-ref arr mid)) (loop lo mid))
                (else (loop (+ mid 1) hi))))
        -1)))
(define-proof (search (split))
  (let ((arr (make-vector (any-up-to 2) 0)) (x (any-integer)))
    (do ((i 0 (+ i 1))) ((= i (vector-length arr)))
      (vector-set! arr i (any-integer))
      (if (> i 0) (assume (<= (vector-ref arr (- i 1)) (vector-ref arr i)))))
    (assert (>= (find-first arr x) -1))))
