;; A portfolio: two solvers, each made in an arena of its own, raced; the first to answer is the answer.
(define solve-in-own-region (subr (maxeff spin (read @globals)) (int int) int)
  (lambda (n seed)
    (letrena r
      (let* ((m-sat ((proj (load-module "minisat.fx") r)))
             (m-term ((proj (load-module "miniterm.fx") r) m-sat)))
        (begin (with m-term (make-term))
               (with m-sat (sat-solve (make-solver) n seed)))))))
(define portfolio (subr (maxeff spin nondet (read @globals)) (int int) int)
  (lambda (n1 n2) (race (solve-in-own-region n1 1) (solve-in-own-region n2 2))))
(portfolio 1000 2000000000)
(portfolio 2000000000 1000)
;; and both, under a limit
(attempt-within 50 (race (solve-in-own-region 2000000000 1) (solve-in-own-region 2000000000 2)) (lambda ((m string)) -1) (lambda () -2))
