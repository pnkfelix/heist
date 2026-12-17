;; The new witness on the same keys: compared by structure, so what a compiler shared cannot be seen.
(define t2 (the (mapping (pairof int int const) int @t) (make-mapping (identity-of (pairof int int const)))))
(mapping-set! t2 (the (pairof int int const) (cons 1 2)) 1)
(mapping-ref t2 (the (pairof int int const) (cons 1 2)) 0)
