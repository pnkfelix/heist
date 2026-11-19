;; A macro passing a use's description binders to `plambda`, with the
;; body in their scope.
(define-syntax my-plambda
  (macro (_ ((d @ dvar kind) ...) e @ expr) expr (bind (d ...) in e))
  (syntax-rules ((_ ((d k) ...) e) (plambda ((d k) ...) e))))
((proj (my-plambda ((a type)) (lambda ((x a)) x)) int) 5)
