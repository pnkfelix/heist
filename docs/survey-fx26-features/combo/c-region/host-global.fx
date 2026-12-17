;; As combo.fx would be: the modules made once, at a region named here.
(define m-sat ((proj (load-module "minisat.fx") @cb)))
(define m-term ((proj (load-module "miniterm.fx") @cb) m-sat))
(import m-sat make-solver sat-solve)
(import m-term make-term)
(make-term)
(sat-solve (make-solver) 1000 0)
