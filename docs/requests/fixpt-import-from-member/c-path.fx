;; A client of the bundle: the member imported, its names used by path.
(module-parameters ((m-ab (load-moduleof "ab.fx") #:qualified)))
(hide (import m-ab core))
(define x41 (subr pure () int) (lambda () (extract (extract (core::wrap 41) inner) x)))
