(hide
  (define-type node (productof (v int) (next nodes)))
  (define-type nodes (listof node acyclic)))
(define zero int 0)
