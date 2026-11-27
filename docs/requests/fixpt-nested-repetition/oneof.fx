;; The same with each binding one of two fixed shapes, one label or two.
(define-syntax let-fields
  (macro (_ e @ expr (b @ (oneof (x @ bvar k @ label) (x @ bvar k @ label k2 @ label)) ...) body @ expr) expr
    (bind (x ...) in body))
  (syntax-rules
    ((_ e ((x k) ...) body)
     (let ((p e)) (let ((x (extract p k)) ...) body)))))
(define-type st (productof (#:n int)))
(define a int (let-fields (the st (product (#:n 3))) ((n #:n)) n))
(define main (subr (maxeff (io stdout) (read (globals a))) () int)
  (lambda () (begin (write-out (int->string a)) (write-out "\n") 0)))
