;; `equal?` takes data only; a table compares a sum by structure, and `eqv-by?` with its witness does too.
(define-type kind (sumof (#:plain unit) (#:image unit)))
(define a kind (sum #:plain #u))
(eqv-by? (identity-of kind) a (the kind (sum #:plain #u)))
(equal? a a)
