;; A solve with a time limit: the modules are made in an arena of the attempt's own, so nothing it writes
;; outlives it.
(define solve-in-own-region (subr (maxeff spin (read @globals)) (int int) int)
  (lambda (n seed)
    (letrena r
      (let* ((m-sat ((proj (load-module "minisat.fx") r)))
             (m-term ((proj (load-module "miniterm.fx") r) m-sat)))
        (begin (with m-term (make-term))
               (with m-sat (sat-solve (make-solver) n seed)))))))
(define limited (subr (maxeff spin nondet (read @globals)) (int) int)
  (lambda (n) (attempt-within 50 (solve-in-own-region n 0) (lambda ((m string)) -1) (lambda () -2))))
(limited 1000)
(limited 2000000000)
