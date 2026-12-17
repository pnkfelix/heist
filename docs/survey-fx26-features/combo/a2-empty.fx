(define run (subr (maxeff spin (read @globals)) (int int) int) (lambda (i hits) (if (= i 400000) hits (let* ((j (modulo i 200000)) (c (modulo j 1009)) (x (modulo j 1013)) (y (+ 100000 (quotient j 997)))) (run (+ i 1) (+ hits (+ c (+ x y))))))))
(run 0 0)
