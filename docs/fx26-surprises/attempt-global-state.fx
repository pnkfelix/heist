;; A search whose state is in a region named in the file, given a time limit.
(define steps (ref int @solver) (new 0))
(define search (subr (maxeff spin (read @globals) (read @solver) (write @solver)) (int) int)
  (lambda (n) (if (= n 0) (get steps) (begin (set steps (+ (get steps) 1)) (search (- n 1))))))
(define main (subr (maxeff spin nondet (read @globals) (read @solver) (write @solver)) () int)
  (lambda () (attempt-within 20 (search 2000000000) (lambda ((m string)) -1) (lambda () -2))))
