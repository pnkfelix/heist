;; The same as fails.fx, the macro defined in the file that uses it.
(define-syntax same (macro (_ e @ expr) expr) (syntax-rules ((_ e) e)))
(define seven (subr pure () int) (same (lambda () 7)))
