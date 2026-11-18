;;; A module's member named by `(with m x)` and by the path `m::x`: the
;;; same lambda, by name.
(define m (module (define inc (lambda (n) (+ n 1)))))
(define a ((with m inc) 1))
(define b (m::inc 2))
