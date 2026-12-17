;; A module file with one macro, the identity: `(same e)` is `e`.
(define-syntax same (macro (_ e @ expr) expr) (syntax-rules ((_ e) e)))
