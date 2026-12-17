;; The same, the witness given by the caller: does this check, and can a caller use it?
(define make-set (poly ((k type)) (subr (alloc @t) ((identity k)) (mapping k bool @t)))
  (lambda (w) (make-mapping w)))
(define add! (poly ((k type)) (subr (maxeff (write @t) (alloc @t)) ((mapping k bool @t) k) unit))
  (lambda (s x) (mapping-set! s x #t)))
(define names (the (mapping symbol bool @t) (make-set (identity-of symbol))))
(add! names 'a)
(mapping-has? names 'a)
