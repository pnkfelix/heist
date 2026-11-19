(define a ((load-module "a.fx")))
(define b ((load-module "7-macro-before-parameters.fx") a))
(with b x)
