;; Definitions by ellipsis, then one naming them all (`p ... q`).
(define-syntax define-resettable
  (macro (_ reset @ bvar (v @ bvar desc (many expr)) ...) (defn reset (v ...)))
  (syntax-rules
    ((_ reset (v t init) ...)
     (begin (define v (ref t @st) (new init)) ...
            (define* reset (subr (write @st) () unit) (lambda () (begin #u (set v init) ...)))))))
(define-resettable st-reset! (st-count int 0) (st-names (listof string acyclic) nil))
(st-reset!)
