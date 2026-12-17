;; the loop in a module file whose literal operations are macros
(define m (load-module "lits-macro.fx"))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (modulo (m::run-inside 0 8 0) 100)))
