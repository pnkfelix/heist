(module-parameters ((base (load-moduleof "base.fx") #:qualified)))
(hide (define m-c ((load-module "c.fx") base)))
(define all (module (include base::all) (include m-c)))
