;; A macro, in a file of no parameters.
(define-syntax inc (macro (_ e @ expr) expr) (syntax-rules ((_ e) (+ e 1))))
(define one 1)
