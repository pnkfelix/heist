;; The same member, reading no field.
(define-type box (productof (#:count int)))
(define* cnt (subr pure (box) int) (lambda (t) 5))
