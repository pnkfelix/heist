;; fails.fx as a module file with a parameter, which `compile-file` cannot take for a program's file.
(module-parameters ((r region)))
(hide (define lib (load-module "lib.fx"))
      (import-with-syntax lib (only same)))
(define seven (subr pure () int) (same (lambda () 7)))
