;; A module file with a type that takes an effect.
(define-type (holder (e effect)) (productof (#:f (subr e (int) int))))
