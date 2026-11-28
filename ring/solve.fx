;;; solve.fx: ring's constraints: differences between whole numbers.
;;;
;;; The unknowns are numbered from 0. A constraint is
;;;     x[b] - x[a] >= gap
;;; ("b is at least `gap` after a"; a negative gap says b may come before
;;; a, but no further than that). An equality is two of them. This is the
;;; whole language: a layout's rows, its order within a row, its
;;; alignments and what a user asks of it are all of this form, on one axis
;;; or the other.
;;;
;;; A set of them has a solution exactly when no cycle of them has gaps
;;; that add to more than 0. Among the solutions at or above given lower
;;; bounds there is a least (each unknown as small as it can be), found by
;;; raising each unknown until nothing is broken (Bellman-Ford); likewise a
;;; greatest at or below upper bounds. The middle of two solutions is a
;;; solution, rounded down too (the constraints are linear, the gaps
;;; whole): `near` gives the middle of the least above and the greatest
;;; below wanted values, which is how a layout is drawn towards where it
;;; would like to be without breaking what it must keep.
;;;
;;; The work is in an array of the procedure's own, so each is `spin` alone.
;;;
;;; A module file of no state: (define solve (load-module "ring/solve.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))

(define-type constraint (productof (#:a int) (#:b int) (#:gap int)))
(define-type constraints (listof constraint acyclic))
(define-type ints (listof int acyclic))
"The unknowns' values, in order; or that the constraints have a cycle
whose gaps add to more than 0, so nothing satisfies them."
(define-type solved (sumof (#:values ints) (#:cycle unit)))

"`x[b] - x[a] >= gap`."
(define at-least (subr pure (int int int) constraint)
  (lambda (b a gap) (product (#:a a) (#:b b) (#:gap gap))))

"The solution of `cs` over `n` unknowns that is least (`up`) at or above
`bounds`, or greatest (not `up`) at or below them."
(hide (define extreme (subr spin (bool int ints constraints) solved)
  (lambda (up n bounds cs)
    (letregion r
      (let ((x (the (arrayof int r) (make-array (max n 1) 0)))
            ;; Downwards, the constraints the other way round: a chain is then done in one pass.
            (cs (if up cs (reverse cs))))
        (begin
          (loop fill (maxeff spin (write r)) ((i int 0) (l ints bounds)) unit
            (if (or (>= i n) (null? l)) #u (begin (array-set! x i (car l)) (fill (+ i 1) (cdr l)))))
          (loop pass (maxeff spin (read r) (write r)) ((k int 0)) solved
            (let ((changed
                   (loop go (maxeff spin (read r) (write r)) ((cs constraints cs) (any bool #f)) bool
                     (if (null? cs) any
                         (let* ((c (car cs)) (a (extract c #:a)) (b (extract c #:b)) (gap (extract c #:gap)))
                           (if up
                               (let ((want (+ (array-ref x a) gap)))
                                 (if (< (array-ref x b) want) (begin (array-set! x b want) (go (cdr cs) #t)) (go (cdr cs) any)))
                               (let ((want (- (array-ref x b) gap)))
                                 (if (> (array-ref x a) want) (begin (array-set! x a want) (go (cdr cs) #t)) (go (cdr cs) any)))))))))
              (cond ((not changed)
                     (sum #:values (loop out (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                                     (if (< i 0) acc (out (- i 1) (cons (array-ref x i) acc))))))
                    ((> k n) (sum #:cycle #u))
                    (else (pass (+ k 1))))))))))))

"The least solution of `cs` over `n` unknowns at or above `lower`."
(define least (subr spin (int ints constraints) solved)
  (lambda (n lower cs) (extreme #t n lower cs)))

"The greatest solution of `cs` over `n` unknowns at or below `upper`."
(define greatest (subr spin (int ints constraints) solved)
  (lambda (n upper cs) (extreme #f n upper cs)))

"A solution of `cs` over `n` unknowns near `wanted`: the middle of the
least at or above it and the greatest at or below it. `wanted` itself, if
it is a solution."
(define near (subr spin (int ints constraints) solved)
  (lambda (n wanted cs)
    (tagcase (least n wanted cs)
      (#:cycle u (sum #:cycle #u))
      (#:values lo
        (tagcase (greatest n wanted cs)
          (#:cycle u (sum #:cycle #u))
          (#:values hi
            (sum #:values
                 (loop go spin ((lo ints lo) (hi ints hi)) ints
                   (if (or (null? lo) (null? hi)) nil
                       (let ((s (+ (car lo) (car hi))))
                         ;; Rounded down, below zero too.
                         (cons (if (< s 0) (- 0 (quotient (- 1 s) 2)) (quotient s 2))
                               (go (cdr lo) (cdr hi)))))))))))))

"Whether `cs` over `n` unknowns can be satisfied."
(define satisfiable? (subr spin (int constraints) bool)
  (lambda (n cs)
    (tagcase (least n (the ints nil) cs) (#:values v #t) (#:cycle u #f))))
