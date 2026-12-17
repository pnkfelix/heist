;; An empty list inside a quote.
(define lib (load-module "lib.fx"))
(import-with-syntax lib (only same))
(define none (listof int acyclic) (same '()))
