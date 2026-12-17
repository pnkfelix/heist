;; the loop and the procedures in one module file (as propagate! and lit-neg in sat.fx)
(define m (load-module "lits-perturbed.fx"))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (modulo (m::run-inside 0 8 0) 100)))
