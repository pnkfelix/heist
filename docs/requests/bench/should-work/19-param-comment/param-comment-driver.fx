(define b ((load-module "base.fx")))
(define c ((load-module "param-comment.fx") b b))
((with c two) (list "a" "b"))
