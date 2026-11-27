;; A client of the bundle, taking it as its one parameter.
(module-parameters ((m-ab (load-moduleof "ab.fx") #:qualified)))
(hide (include m-ab::core))
(define x41 (subr pure () int) (lambda () (extract (extract (wrap 41) inner) x)))
