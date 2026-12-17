;; A module file whose one member reads a field.
(define-type box (productof (#:count int)))
(define* cnt (subr pure (box) int) (lambda (t) (extract t #:count)))
