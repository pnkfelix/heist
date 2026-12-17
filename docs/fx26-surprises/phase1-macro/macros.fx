;; A macro whose template names a standard procedure (`null?`), and one whose template names only a form.
(define-syntax empty?
  (macro (_ e @ expr) expr)
  (syntax-rules ((_ e) (null? e))))
(define-syntax just
  (macro (_ e @ expr) expr)
  (syntax-rules ((_ e) (begin e))))
