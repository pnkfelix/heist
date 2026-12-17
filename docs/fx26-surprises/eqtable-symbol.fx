;; A table by identity keyed by symbols: there is no witness that a symbol has identity.
(define t (the (mapping symbol int @t) (make-mapping (symbol-identity))))
