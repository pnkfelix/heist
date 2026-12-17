;; 20,000,000 negations of a literal that is a type of its own, through the module's procedure
(define m (load-module "ids.fx"))
(import m lit-of code-of lit-neg (type lit))
(define run (subr (maxeff spin (read @globals)) (int lit) int) (lambda (i l) (if (= i 20000000) (code-of l) (run (+ i 1) (lit-neg l)))))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (run 0 (lit-of 8))))
