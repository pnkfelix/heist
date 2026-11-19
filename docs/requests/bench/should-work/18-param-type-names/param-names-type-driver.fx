(define b ((load-module "base.fx")))
(define cli (module (define pick (subr pure ((listof string acyclic)) string) (lambda (ns) "p"))))
(define c ((load-module "param-names-type.fx") b cli))
((with c go) (list "a"))
