;;; stress.fx: ring's layout by distance: nodes put so that two are as far
;;; apart on the page as they are in the graph, as nearly as may be.
;;;
;;; The graph's links each have a length wanted, in pixels. Two nodes'
;;; distance in the graph is the shortest way between them along links; two
;;; not joined at all are a little further apart than any that are. A
;;; layout's stress is, over every pair, the square of how far the pair's
;;; distance on the page is from that, the nearer pairs counting for more
;;; (by the inverse square of the distance wanted). `settle` lowers it from
;;; where the nodes are given, a round at a time: each node in turn is
;;; moved to where the others would have it (each says: on the line from me
;;; to you, at our distance; the answer is their weighted mean); then each
;;; axis is put back within its constraints (solve.fx's `near`), so that
;;; what a round is given, and what it leaves, always satisfy them.
;;;
;;; Whole numbers throughout: places are pixels, and a round's error is a
;;; pixel. It finds a layout near where it began and no better one further
;;; off, so where it begins matters: `settle` says how much stress is left,
;;; for a caller to begin in more places than one and keep the best.
;;;
;;; A module file of no state: (define stress (load-module "ring/stress.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define svg (load-module "../blueprint/svg.fx"))
      (import svg isqrt))
(hide (define solve (load-module "solve.fx"))
      (import solve near (type constraint constraints solved)))

(define-type ints (listof int acyclic))
"Where the nodes are: their middles' x, and y, in the nodes' order; and
the stress of that (to compare two layouts of one graph by: less is better)."
(define-type spread (productof (#:x ints) (#:y ints) (#:stress int)))

"The nodes settled. `n` nodes, at `xs` and `ys`; `links`, each two nodes
and the length wanted between them (a constraint's `gap`); each node's
group in `of` (-1: none), two of one group wanted no further apart than
the longest link and two not of one group further than the graph has them; the constraints on x and on y,
which `xs` and `ys` need not satisfy but which can be; `rounds` rounds."
(define settle (subr spin (int constraints ints ints ints constraints constraints int) spread)
  (lambda (n links xs ys of xcs ycs rounds)
    (letregion r
      (let ((d (the (arrayof int r) (make-array (max 1 (* n n)) 1000000000)))
            (x (the (arrayof int r) (make-array (max n 1) 0)))
            (y (the (arrayof int r) (make-array (max n 1) 0)))
            (g (the (arrayof int r) (make-array (max n 1) -1)))
            (far 1000000000))
        (let ((fill (lambda ((a (arrayof int r)) (l ints))
                      (loop go (maxeff spin (write r)) ((i int 0) (l ints l)) unit
                        (if (or (>= i n) (null? l)) #u (begin (array-set! a i (car l)) (go (+ i 1) (cdr l)))))))
              (listed (lambda ((a (arrayof int r)))
                        (loop go (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                          (if (< i 0) acc (go (- i 1) (cons (array-ref a i) acc))))))
              ;; An axis put back within its constraints: as near where it is as they allow.
              (held (lambda ((a (arrayof int r)) (cs constraints))
                      (if (null? cs) #u
                          (tagcase (near n (loop go (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                                             (if (< i 0) acc (go (- i 1) (cons (array-ref a i) acc))))
                                         cs)
                            (#:cycle u #u)
                            (#:values v (loop go (maxeff spin (write r)) ((i int 0) (l ints v)) unit
                                          (if (or (>= i n) (null? l)) #u (begin (array-set! a i (car l)) (go (+ i 1) (cdr l)))))))))))
          (begin
            (fill x xs) (fill y ys) (fill g of)
            ;; The distances wanted: each link's length, then the shortest way round.
            (loop go (maxeff spin (write r)) ((i int 0)) unit
              (if (>= i n) #u (begin (array-set! d (+ (* i n) i) 0) (go (+ i 1)))))
            (loop go (maxeff spin (read r) (write r)) ((ls constraints links)) unit
              (if (null? ls) #u
                  (let* ((l (car ls)) (a (extract l #:a)) (b (extract l #:b)) (len (max 10 (extract l #:gap))))
                    (begin
                      (if (and (not (= a b)) (< len (array-ref d (+ (* a n) b))))
                          (begin (array-set! d (+ (* a n) b) len) (array-set! d (+ (* b n) a) len))
                          #u)
                      (go (cdr ls))))))
            (loop by (maxeff spin (read r) (write r)) ((k int 0)) unit
              (if (>= k n) #u
                  (begin
                    (loop from (maxeff spin (read r) (write r)) ((i int 0)) unit
                      (if (>= i n) #u
                          (let ((ik (array-ref d (+ (* i n) k))))
                            (begin
                              (if (>= ik far) #u
                                  (loop to (maxeff spin (read r) (write r)) ((j int 0)) unit
                                    (if (>= j n) #u
                                        (let ((via (+ ik (array-ref d (+ (* k n) j)))))
                                          (begin (if (< via (array-ref d (+ (* i n) j))) (array-set! d (+ (* i n) j) via) #u)
                                                 (to (+ j 1)))))))
                              (from (+ i 1))))))
                    (by (+ k 1)))))
            ;; Two not joined: further apart than any that are. Then the groups: nearer within one, further between.
            (let ((most (loop go (maxeff spin (read r)) ((i int 0) (m int 0)) int
                          (if (>= i (* n n)) m (go (+ i 1) (if (>= (array-ref d i) far) m (max m (array-ref d i)))))))
                  (longest (loop go spin ((ls constraints links) (m int 100)) int
                             (if (null? ls) m (go (cdr ls) (max m (extract (car ls) #:gap)))))))
              (loop go (maxeff spin (read r) (write r)) ((i int 0)) unit
                (if (>= i (* n n)) #u
                    (let* ((a (quotient i n)) (b (remainder i n)) (ga (array-ref g a)) (gb (array-ref g b))
                           (v (if (>= (array-ref d i) far) (+ most 100) (array-ref d i))))
                      (begin
                        (array-set! d i (cond ((= a b) 0)
                                              ((and (= ga gb) (>= ga 0)) (min v longest))
                                              ((= ga gb) v)
                                              (else (+ v 60))))
                        (go (+ i 1)))))))
            (held x xcs) (held y ycs)
            (loop round (maxeff spin (read r) (write r)) ((k int 0)) unit
              (if (>= k rounds) #u
                  (begin
                    (loop each (maxeff spin (read r) (write r)) ((i int 0)) unit
                      (if (>= i n) #u
                          (let* ((xi (array-ref x i)) (yi (array-ref y i))
                                 (pull (loop go (maxeff spin (read r)) ((j int 0) (sx int 0) (sy int 0) (sw int 0))
                                             (productof (#:x int) (#:y int) (#:w int))
                                         (cond ((>= j n) (product (#:x sx) (#:y sy) (#:w sw)))
                                               ((= j i) (go (+ j 1) sx sy sw))
                                               (else
                                                (let* ((want (array-ref d (+ (* i n) j)))
                                                       (w (max 1 (quotient 1000000000 (* want want))))
                                                       (dx (- xi (array-ref x j))) (dy (- yi (array-ref y j)))
                                                       (here (isqrt (+ (* dx dx) (* dy dy))))
                                                       ;; Two at one place: apart along x, the later one right.
                                                       (dx (if (= here 0) (if (< i j) -1 1) dx))
                                                       (here (max here 1)))
                                                  (go (+ j 1)
                                                      (+ sx (* w (+ (array-ref x j) (quotient (* want dx) here))))
                                                      (+ sy (* w (+ (array-ref y j) (quotient (* want dy) here))))
                                                      (+ sw w))))))))
                            (begin
                              (if (> (extract pull #:w) 0)
                                  (begin (array-set! x i (quotient (extract pull #:x) (extract pull #:w)))
                                         (array-set! y i (quotient (extract pull #:y) (extract pull #:w))))
                                  #u)
                              (each (+ i 1))))))
                    (held x xcs) (held y ycs)
                    (round (+ k 1)))))
            (product (#:x (listed x)) (#:y (listed y))
                     (#:stress (loop go (maxeff spin (read r)) ((i int 0) (j int 1) (acc int 0)) int
                                 (cond ((>= i n) acc)
                                       ((>= j n) (go (+ i 1) (+ i 2) acc))
                                       (else
                                        (let* ((want (array-ref d (+ (* i n) j)))
                                               (dx (- (array-ref x i) (array-ref x j))) (dy (- (array-ref y i) (array-ref y j)))
                                               (off (- (isqrt (+ (* dx dx) (* dy dy))) want)))
                                          (go i (+ j 1) (+ acc (quotient (* (* off off) 1000) (* want want))))))))))))))))
