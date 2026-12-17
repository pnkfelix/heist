;; The old witness on frozen pairs: what the write of the keys' region is there to refuse.
(define t1 (the (mapping (pairof int int const) int @t) (make-mapping (pair-identity))))
(mapping-set! t1 (the (pairof int int const) (cons 1 2)) 1)
