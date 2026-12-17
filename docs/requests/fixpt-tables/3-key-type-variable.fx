;; A set of any key type, as a library would write it once.
(define make-set (poly ((k type)) (subr (alloc @t) () (mapping k bool @t)))
  (lambda () (make-mapping (identity-of k))))
