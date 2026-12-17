;; The same, with one parameter in place of none.
(define lib (load-module "lib.fx"))
(import-with-syntax lib (only same))
(define seven (subr pure (int) int) (same (lambda (x) 7)))
