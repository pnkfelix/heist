;; The same with the pair's members labelled: the pair binds nothing, as no
;; fact of its own can be written inline (a `letrec-shape` node can).
(define-syntax with2
  (macro (_ ps @ (a @ bvar b @ bvar) body @ expr) expr (bind ps in body))
  (syntax-rules ((_ (a b) body) (let ((a 1) (b 2)) body))))
(with2 (x y) (+ x y))
