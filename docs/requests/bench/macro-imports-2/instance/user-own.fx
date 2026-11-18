;; Makes an instance of lib.fx itself, and imports its macros.
(module-parameters ((m-base (load-moduleof "base.fx"))))
(define m-lib ((load-module "lib.fx") m-base))
(import-with-syntax m-lib (only make-thing))
(define one (make-thing (product (n 1))))
