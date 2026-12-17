;; A module file whose parameter is a module, names qualified. `self` is a standard procedure.
(module-parameters ((m-low (load-moduleof "low.fx") #:qualified)))
(define g (subr pure ((inbox int @p)) (addr int @p)) (lambda (b) (self b)))
