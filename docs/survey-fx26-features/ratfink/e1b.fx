(define-type op (sumof (#:const unit) (#:not unit) (#:and unit) (#:add unit)))
(define op-name (subr pure (op) string)
  (lambda (o) (tagcase o (#:const u "const") (#:not u "not") (#:and u "and"))))
(display (op-name (sum #:add #u)))
