;;; ring/solve.fx: difference constraints solved.

(define solve (load-module "../solve.fx"))
(import solve at-least least greatest near satisfiable? (type ints constraints solved))

(define* same (subr spin (ints ints) bool)
  (lambda (a b) (cond ((null? a) (null? b)) ((null? b) #f) ((= (car a) (car b)) (same (cdr a) (cdr b))) (else #f))))
(define* is (subr spin (solved ints) bool)
  (lambda (s want) (tagcase s (#:values v (same v want)) (#:cycle u #f))))
(define cycle? (subr pure (solved) bool)
  (lambda (s) (tagcase s (#:values v #f) (#:cycle u #t))))

(define* check (subr spin () unit)
  (lambda ()
    (let ((chain (list (at-least 1 0 10) (at-least 2 1 10)))                 ; 0, then 1, then 2, 10 apart
          (zeros (list 0 0 0)))
      (begin
        ;; Least at or above: each as small as it can be.
        (assert (is (least 3 zeros chain) (list 0 10 20)))
        (assert (is (least 3 (list 5 0 40) chain) (list 5 15 40)))
        ;; Greatest at or below: each as large as it can be.
        (assert (is (greatest 3 (list 50 50 50) chain) (list 30 40 50)))
        (assert (is (greatest 3 (list 50 12 50) chain) (list 2 12 50)))
        ;; Near: what is wanted, if it holds; else the middle of the two.
        (assert (is (near 3 (list 0 30 60) chain) (list 0 30 60)))
        (assert (is (near 3 (list 20 20 20) chain) (list 10 20 30)))
        ;; An equality is two; a negative gap lets b come before a, so far.
        (assert (is (least 2 (list 0 7) (list (at-least 1 0 0) (at-least 0 1 0))) (list 7 7)))
        (assert (is (least 2 (list 9 0) (list (at-least 1 0 -5))) (list 9 4)))
        ;; A cycle whose gaps add to more than 0: nothing satisfies it. To 0: something does.
        (assert (cycle? (least 2 (list 0 0) (list (at-least 1 0 1) (at-least 0 1 0)))))
        (assert (cycle? (near 3 zeros (cons (at-least 0 2 -19) chain))))
        (assert (is (least 3 zeros (cons (at-least 0 2 -20) chain)) (list 0 10 20)))
        (assert (satisfiable? 3 chain))
        (assert (not (satisfiable? 3 (cons (at-least 0 2 0) chain))))
        ;; The middle rounds down, below zero too, and is still a solution.
        (assert (is (near 2 (list -3 -3) (list (at-least 1 0 1))) (list -4 -3)))
        ;; No unknowns, no constraints.
        (assert (is (least 0 (the ints nil) (the constraints nil)) (the ints nil)))))))
(check)
(write-out "solve: ok\n")
