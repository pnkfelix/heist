;; A global mapping keyed by identity, empty when the heap is dumped;
;; `main` sets a key and reads it back: 0 if found.
(define-type slots (arrayof int @r))
(define a slots (make-array 1 7))
(define t (the (mapping slots string @r) (make-mapping (identity-of slots))))
(define main (subr (maxeff spin (read @globals) (read @r) (write @r) (alloc @r)) () int)
  (lambda () (begin (mapping-set! t a "found") (if (string=? (mapping-ref t a "missing") "found") 0 1))))
