;; The same, the definitions in a `begin` of their own: each `init` is
;; then in the scope of the cells defined before it, which the signature
;; cannot say (no fact found for it).
(define-syntax define-resettable
  (macro (_ reset @ bvar (v @ bvar desc (many expr)) ...) (defn reset (v ...)))
  (syntax-rules
    ((_ reset (v t init) ...)
     (begin (begin (define v (ref t @st) (new init)) ...)
            (define* reset (subr (write @st) () unit) (lambda () (begin #u (set v init) ...)))))))
(define-resettable st-reset! (st-count int 0) (st-names (listof string acyclic) nil))
(st-reset!)
