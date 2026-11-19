;; Imports a.fx's `inc` from its parameter, and defines `inc2`.
(module-parameters ((m-a (load-moduleof "a.fx"))))
(hide (import-with-syntax m-a (only inc)))
(define-syntax inc2 (macro (_ e @ expr) expr) (syntax-rules ((_ e) (+ e 2))))
(define two (inc 1))
