(hide (define macros (load-module "macros-forms.fx"))
      (import-with-syntax macros (only just)))
(define one (subr pure () int) (lambda () (just 1)))
