;; The same, nothing hidden: accepted.
(define m (module
  (define-type pairs (listof cell acyclic))
  (define-type cell (productof (a int) (b int)))
  (define none pairs nil)))
(with m none)
