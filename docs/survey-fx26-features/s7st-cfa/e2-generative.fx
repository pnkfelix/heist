;; ids of different kinds as generative types, in a plain program file (the CFA's files are not module files)
(define-generative lam int #:seal as-lam #:unseal lam-number)
(define-generative contour int #:seal as-contour #:unseal contour-number)
(define-generative call int #:seal as-call #:unseal call-number)
(define* push (subr pure (call contour lam) contour) (lambda (call c l) c))
(define c0 contour (as-contour 0))
(push (as-call 3) c0 (as-lam 5))
;; a table keyed by a generative id?
(define t (the (eqtable lam int @k @t) (make-eqtable (identity-of lam))))
