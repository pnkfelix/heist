;; the same loop over a bare int
(define lit-neg (subr pure (int) int) (lambda (l) (bitwise-xor l 1)))
(define run (subr (maxeff spin (read @globals)) (int int) int) (lambda (i l) (if (= i 20000000) l (run (+ i 1) (lit-neg l)))))
(run 0 8)
