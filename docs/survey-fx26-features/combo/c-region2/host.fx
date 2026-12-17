;; The program's instance: at a named region, its deadline by the clock, as combo is today.
(define m-sat ((proj (load-module "minisat.fx") @cb (io clock-read))))
(define now-ns (subr (io clock-read) () int) (lambda () (i64->int (clock))))
(define with-deadline (subr (maxeff spin (read @globals) (read @cb) (write @cb) (alloc @cb) (io clock-read)) (int int) int)
  (lambda (n ms)
    (with m-sat
      (let ((s (make-solver)) (d (+ (now-ns) (* ms 1000000))))
        (begin (sat-set-stop! s (lambda () (>= (now-ns) d)))
               (sat-solve s n 0))))))
(with-deadline 1000 50)
(with-deadline 2000000000 50)
;; A portfolio's instances: each in an arena of its own, with no clock (world is pure); the limit is the host's.
(define own (subr (maxeff spin (read @globals)) (int int) int)
  (lambda (n seed)
    (letrena r (let ((m ((proj (load-module "minisat.fx") r pure)))) (with m (sat-solve (make-solver) n seed))))))
(attempt-within 50 (race (own 2000000000 1) (own 3000 2)) (lambda ((m string)) -1) (lambda () -2))
(attempt-within 50 (race (own 2000000000 1) (own 2000000000 2)) (lambda ((m string)) -1) (lambda () -2))
