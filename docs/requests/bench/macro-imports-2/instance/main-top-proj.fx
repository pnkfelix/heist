;; The same, the instance made with `proj`, as Fixpt's tests make one of a
;; file with a region parameter:
;; => on 7d5ab26d: main-top-proj.fx:5:43: `base` is not a type
(define base (load-module "base.fx"))
(define lib ((proj (load-module "lib.fx") base)))
(import-with-syntax lib (only make-thing))
(extract (make-thing (product (n 7))) n)
