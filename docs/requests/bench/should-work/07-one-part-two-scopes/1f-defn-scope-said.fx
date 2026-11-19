;; Accepted: the same, `(bind f in op)` said.
(define-syntax m (macro (_ f @ bvar op @ expr) (defn f) (bind f in op)) (syntax-rules ((_ f op) (define f (subr pure (int) int) (lambda (a) (op a 1))))))
(m g +)
(g 3)
