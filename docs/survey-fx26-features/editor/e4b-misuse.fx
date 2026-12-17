(define-type buffer (productof (#:point int) (#:mark (oneof false int))))
(define region-size (subr pure (buffer) int)
  (lambda (b) (- (extract b #:point) (extract b #:mark))))
