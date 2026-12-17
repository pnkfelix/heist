;; The same, keyed by a list of the three ints, by value.
(define-type key3 (listof int acyclic))
(define t (the (eqtable key3 int @k @t) (make-eqtable (identity-of key3))))
(define run (subr (maxeff spin (read @globals) (write @k) (read @t) (write @t) (alloc @t)) (int int) int)
  (lambda (i hits)
    (if (= i 400000) hits
        (let* ((j (modulo i 200000)) (c (modulo j 1009)) (x (modulo j 1013)) (y (+ 100000 (quotient j 997))) (k (the key3 (list c x y))))
          (if (eqtable-has? t k) (run (+ i 1) (+ hits (eqtable-ref t k 0)))
              (begin (eqtable-set! t k 1) (run (+ i 1) hits)))))))
(run 0 0)
