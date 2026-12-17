(hide (define macros (load-module "macros.fx"))
      (import-with-syntax macros (only empty?)))
(define none (subr pure () bool) (lambda () (empty? nil)))
