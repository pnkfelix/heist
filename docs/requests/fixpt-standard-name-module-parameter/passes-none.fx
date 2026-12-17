;; The same with no parameter.
(define g (subr pure ((inbox int @p)) (addr int @p)) (lambda (b) (self b)))
