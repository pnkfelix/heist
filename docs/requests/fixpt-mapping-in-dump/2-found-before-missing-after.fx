;; A global mapping keyed by identity, made and filled when the program
;; is loaded, then looked up by `main`: 0 if the key is found.
(define-type slots (arrayof int @r))
(define a slots (make-array 1 7))
(define t (the (mapping slots string @r) (make-mapping (identity-of slots))))
(mapping-set! t a "found")
(define main (subr (maxeff spin (read @globals) (read @r)) () int)
  (lambda () (if (string=? (mapping-ref t a "missing") "found") 0 1)))
