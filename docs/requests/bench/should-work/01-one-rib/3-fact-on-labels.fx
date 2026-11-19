;; One fact of two labels together, `(bind (a b) in body)`: one ring of both.
(define-syntax with2
  (macro (_ (a @ bvar b @ bvar) body @ expr) expr (bind (a b) in body))
  (syntax-rules ((_ (a b) body) (let ((a 1) (b 2)) body))))
(with2 (x y) (+ x y))
