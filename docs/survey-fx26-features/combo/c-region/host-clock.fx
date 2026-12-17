;; combo's effect has the clock in it (sat.fx's deadline reads it at restarts): may an attempt's body read it?
(define now-ns (subr (io clock-read) () int) (lambda () (i64->int (clock))))
(define spin-until (subr (maxeff spin (read @globals) (io clock-read)) (int) int)
  (lambda (d) (if (>= (now-ns) d) 1 (spin-until d))))
(attempt-within 50 (spin-until (+ (now-ns) 10000000)) (lambda ((m string)) -1) (lambda () -2))
(attempt-within 50 (spin-until (+ (now-ns) 10000000000)) (lambda ((m string)) -1) (lambda () -2))
