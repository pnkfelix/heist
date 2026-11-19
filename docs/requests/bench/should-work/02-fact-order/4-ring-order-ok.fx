;; => 2. The facts innermost first: accepted.
;; facts must be written innermost first; written the other way it is
;; refused, saying only that `body` is in the scope of other bindings.
(define-type act (subr pure (int) int))
(define-syntax define-act
  (macro (_ name @ bvar (n @ bvar) body @ expr) (defn name) (bind n in body) (bind name in body))
  (syntax-rules ((_ name (n) body) (define* name (subr pure () act) (lambda () (lambda ((n int)) body))))))
(define-act inc (n) (+ n 1))
((inc) 1)
