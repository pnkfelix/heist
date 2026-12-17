;; A number that is not to be confused with other numbers, as a key.
(define-generative lam int #:seal as-lam #:unseal lam-number)
(define seen (the (mapping lam int @t) (make-mapping (identity-of lam))))
