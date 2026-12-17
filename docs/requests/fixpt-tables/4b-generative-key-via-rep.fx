;; The same, the generative type declared to compare as its representation
;; (Fixpt 4fbd1a81, `#:identity-via-rep`).
(define-generative lam int #:seal as-lam #:unseal lam-number #:identity-via-rep)
(define seen (the (mapping lam int @t) (make-mapping (identity-of lam))))
(mapping-set! seen (as-lam 3) 7)
(mapping-ref seen (as-lam 3) 0)
