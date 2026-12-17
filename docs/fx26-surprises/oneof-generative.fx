;; "A term or none", of an abstract type: a union's members need known shapes.
(define m (module (define-generative term int #:seal as-term #:unseal term-number)
                  (define zero term (as-term 0))))
(define-type maybe-term (oneof false (select m term)))
