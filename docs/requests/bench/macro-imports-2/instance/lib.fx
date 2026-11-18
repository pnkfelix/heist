;; A file with a module parameter, and a macro whose template names a type
;; and a value the file's parameter gives it.
(module-parameters ((m-base (load-moduleof "base.fx"))))
(define-syntax make-thing (macro (_ e @ expr) expr) (syntax-rules ((_ e) (the thing e))))
(define zero (make-thing (product (n 0))))
