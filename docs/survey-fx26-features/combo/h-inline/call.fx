;; sat.fx's small procedures on literals, called: 100,000,000 times each of lit-neg, lit-var, lit-negative?
(define lit-var (subr pure (int) int) (lambda (l) (arithmetic-shift l -1)))
(define lit-neg (subr pure (int) int) (lambda (l) (bitwise-xor l 1)))
(define lit-negative? (subr pure (int) bool) (lambda (l) (= 1 (bitwise-and l 1))))
(define run (subr (maxeff spin (read @globals)) (int int int) int)
  (lambda (i l acc) (if (= i 100000000) acc (run (+ i 1) (lit-neg (+ l 2)) (+ acc (if (lit-negative? l) (lit-var l) 1))))))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (modulo (run 0 8 0) 100)))
