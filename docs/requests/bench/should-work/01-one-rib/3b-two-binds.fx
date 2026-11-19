;; Two facts, `(bind a in body) (bind b in body)`: read as two rings, which
;; `let`'s one rib is not; so the only way to say one rib of two named parts
;; is a named node (2-workaround.fx).
(define-syntax with2
  (macro (_ (a @ bvar b @ bvar) body @ expr) expr (bind a in body) (bind b in body))
  (syntax-rules ((_ (a b) body) (let ((a 1) (b 2)) body))))
(with2 (x y) (+ x y))
