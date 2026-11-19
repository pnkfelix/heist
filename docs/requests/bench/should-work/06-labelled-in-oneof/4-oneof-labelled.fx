;; A labelled part as a member of a `oneof`.
(define-syntax m
  (macro (_ f @ bvar (oneof g @ bvar (literal #f)) expr) (defn f))
  (syntax-rules ((_ f g e) (define f e))))
(m x #f 1)
