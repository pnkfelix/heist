(module-parameters ())
(hide (define base ((load-module "base.fx"))) (define m-c ((load-module "c.fx") base)))
(define all (module (include base::all) (include m-c)))
