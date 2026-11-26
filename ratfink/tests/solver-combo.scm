;;; Proofs put to combo, the solver in this process (--solver combo):
;;; integers, booleans, a choice (an index constant), lists, a cover, and
;;; what combo cannot do (a product of two unknowns), which is undetermined.

(define (my-abs x) (if (< x 0) (- x) x))

;; Passes.
(define-proof (abs-nonnegative)
  (let ((x (any-integer)))
    (assert (>= (my-abs x) 0))))

;; Fails: 0.
(define-proof (abs-positive)
  (let ((x (any-integer)))
    (assert (> (my-abs x) 0))))

;; Passes; the cover can be met.
(define-proof (halves)
  (let ((x (any-integer)))
    (assume (<= 0 x 100))
    (assert (<= (* 2 (quotient x 2)) x))
    (cover (= (remainder x 2) 1))))

(define (price kind)
  (case kind ((apple) 3) ((pear) 5) (else 8)))

;; Fails: a plum is 8.
(define-proof (cheap)
  (let ((k (any-of 'apple 'pear 'plum)))
    (assert (< (price k) 6))))

;; Passes, either way the boolean goes.
(define-proof (both-ways)
  (let ((b (any-boolean)) (x (any-integer)))
    (assert (= (if b (+ x 1) (- x -1)) (+ 1 x)))))

(define (sum l) (if (null? l) 0 (+ (car l) (sum (cdr l)))))

;; Fails: a list of one negative number.
(define-proof (sums-grow)
  (let ((l (any-list 3 any-integer)))
    (assert (>= (sum l) 0))))

;; Undetermined: combo does linear arithmetic only.
(define-proof (squares)
  (let ((x (any-integer)))
    (assert (>= (* x x) 0))))
