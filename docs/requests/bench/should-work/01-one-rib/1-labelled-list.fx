;; A list part labelled, `ps @ (bvar bvar)`, so that a fact may name the pair whole.
(define-syntax with2
  (macro (_ ps @ (bvar bvar) body @ expr) expr (bind ps in body))
  (syntax-rules ((_ (a b) body) (let ((a 1) (b 2)) body))))
(with2 (x y) (+ x y))
