(module-parameters ())
(hide (define m-a ((load-module "a.fx"))) (define m-b ((load-module "b.fx") m-a)))
(define all (module (include m-a) (include m-b)))
