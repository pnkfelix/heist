;; the same through a module's procedure over a bare int
(define m (load-module "plainmod.fx"))
(import m lit-neg)
(define run (subr (maxeff spin (read @globals)) (int int) int) (lambda (i l) (if (= i 20000000) l (run (+ i 1) (lit-neg l)))))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (run 0 8)))
