;; => 3 expected. On Fixpt e5a55c09: c.fx is refused, as loading b.fx as
;; c.fx's parameter refuses b.fx's own import from its parameter:
;; "`import-with-syntax` takes a name defined as `(load-module "path")`,
;; and `m-a` is not one".
(define a (load-module "a.fx"))
(define b ((load-module "b.fx") a))
(define c ((load-module "c.fx") a b))
c::three
