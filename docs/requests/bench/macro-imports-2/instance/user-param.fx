;; Takes lib.fx's instance as a parameter, and imports its macros.
(module-parameters ((m-base (load-moduleof "base.fx")) (m-lib (load-moduleof "lib.fx" m-base))))
(import-with-syntax m-lib (only make-thing))
(define one (make-thing (product (n 1))))
