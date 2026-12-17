;; Hash-consing AND gates by an eqtable keyed by the frozen list of inputs (by structure),
;; in place of circuit.fx's hashes/buckets/chain/mix/hash-ints/same-ints?/rehash.
(define-type ints (listof int acyclic))
(define gates (the (eqtable ints int @k @t) (make-eqtable (identity-of ints))))
(define count (ref int @t) (new 2))
(define gate! (subr (maxeff spin (read @globals) (read @t) (write @t) (alloc @t) (write @k)) (ints) int)
  (lambda (as)
    (let ((n (eqtable-ref gates as 0)))
      (if (> n 0) n
          (let ((m (get count))) (begin (set count (+ m 1)) (eqtable-set! gates as m) m))))))
(define work (subr (maxeff spin (read @globals) (read @t) (write @t) (alloc @t) (write @k)) (int int) int)
  (lambda (i acc)
    (if (>= i 3000000) acc
        ;; 500000 distinct gates, each asked for three times, by a list made anew each time
        (let ((j (modulo i 500000)))
          (work (+ i 1) (+ acc (gate! (list (+ j 2) (+ j 5) (- 0 (+ j 9))))))))))
(define main (subr (maxeff spin (read @globals) (read @t) (write @t) (alloc @t) (write @k)) () int) (lambda () (if (> (work 0 0) 0) (- (get count) (get count)) 1)))
