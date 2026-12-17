(define-type kind (sumof (#:fx26 unit) (#:scheme unit) (#:listing unit) (#:image unit) (#:plain unit)))
(define lisp? (subr pure (kind) bool)
  (lambda (k) (tagcase k (#:fx26 u #t) (#:scheme u #t) (#:listing u #f))))
(define k kind (sum #:fx62 #u))
