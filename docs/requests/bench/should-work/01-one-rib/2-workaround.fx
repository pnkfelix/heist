;; => 3. The workaround: the pair a named node, its export said there.
(define-syntax with2
  (macro (letrec-shape ((pair (p (a @ bvar b @ bvar) (export a b)))) (_ ps @ pair body @ expr)) expr (bind ps in body))
  (syntax-rules ((_ (a b) body) (let ((a 1) (b 2)) body))))
(with2 (x y) (+ x y))
