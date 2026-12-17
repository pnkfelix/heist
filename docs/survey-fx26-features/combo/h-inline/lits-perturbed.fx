;;; sat.fx's literal procedures, in a module file as there (define*), and a loop over them in the same file
(define* lit-var (subr pure (int) int) (lambda (l) (arithmetic-shift l -1)))
(define* lit-neg (subr pure (int) int) (lambda (l) (bitwise-xor l 1)))
(define* lit-negative? (subr pure (int) bool) (lambda (l) (= 1 (bitwise-and l 1))))
(define* unused-1 (subr pure (int) int) (lambda (x) (+ x 1)))
(define* run-inside (subr (maxeff spin (read @globals)) (int int int) int)
  (lambda (i l acc) (if (= i 100000000) acc (run-inside (+ i 1) (lit-neg (+ l 2)) (+ acc (if (lit-negative? l) (lit-var l) 1))))))
