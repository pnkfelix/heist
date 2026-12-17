(define-syntax just
  (macro (_ e @ expr) expr)
  (syntax-rules ((_ e) (begin e))))
