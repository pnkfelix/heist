;; A definition's body inside its own name and a lambda's parameters: the
;; facts must be written innermost first; written the other way it is
;; refused, saying only that `body` is in the scope of other bindings.
(define-type act (subr pure (int) int))
(define-syntax define-act
  (macro (_ name @ bvar (n @ bvar) body @ expr) (defn name) (bind name in body) (bind n in body))
  (syntax-rules ((_ name (n) body) (define* name (subr pure () act) (lambda () (lambda ((n int)) body))))))
(define-act inc (n) (+ n 1))
((inc) 1)
