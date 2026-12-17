;; fails.fx naming only `+`, a standard procedure no file built in gives.
(module-parameters ((m-low (load-moduleof "low.fx") #:qualified)))
(define g (subr pure (int) int) (lambda (b) (+ b 1)))
