;; The imported macro's use holds an empty list, `(lambda () 7)`'s parameters.
(define lib (load-module "lib.fx"))
(import-with-syntax lib (only same))
(define seven (subr pure () int) (same (lambda () 7)))
