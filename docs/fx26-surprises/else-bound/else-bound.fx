;;; A local variable named `else`, and a `cond` in its scope that ends `(else …)`.
(define pick (subr pure (int int) int)
  (lambda (c else)
    (cond ((= c 0) 1)
          ((= c 1) else)
          (else 3))))
