;; A time limit on a wait that does I/O: is it refused?
(define* f (subr (maxeff (io process) spin nondet (read @globals)) (int) string)
  (lambda (pid) (attempt-within 100 (process-output pid) (lambda ((m string)) "failed") (lambda () "timeout"))))
