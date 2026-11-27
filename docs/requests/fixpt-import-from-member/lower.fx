;; A bundle as Fixpt's note writes one: the layer's instances, made once.
(module-parameters ())
(define m-a ((load-module "a.fx")))
(define m-b ((load-module "b.fx") m-a))
