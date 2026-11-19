(define-syntax unless (syntax-rules ((_ c e ...) (if c #u (begin e ...)))))
