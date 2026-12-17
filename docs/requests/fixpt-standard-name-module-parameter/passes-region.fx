;; The same with a region for its parameter.
(module-parameters ((r region)))
(define g (subr pure ((inbox int @p)) (addr int @p)) (lambda (b) (self b)))
