;; The command table as an eqtable keyed by a name (string), looked up inside a turn (cancellable).
(define-effect turn-eff (maxeff spin nondet (read @globals) (read @ed) (alloc @ed)))
(define-type command (subr turn-eff (int) int))
(define-type found (oneof false command))
(define commands (the (eqtable string found @k @ed) (make-eqtable (identity-of string))))
(eqtable-set! commands "forward-char" (the found (lambda ((p int)) (+ p 1))))
(eqtable-set! commands "backward-char" (the found (lambda ((p int)) (- p 1))))
(define run-named (subr (maxeff turn-eff (write @k)) (string int) int)
  (lambda (name p)
    (let ((c (eqtable-ref commands (string-append "" name) (the found #f))))
      (if (procedure? c) (c p) -1))))
(define main (subr (maxeff turn-eff (write @k) (io stdout)) () int)
  (lambda () (begin
    (write-out (int->string (run-named "forward-char" 10))) (write-out "\n")
    (write-out (int->string (run-named "no-such" 10))) (write-out "\n")
    ;; and within a turn, which must be cancellable:
    (write-out (int->string (attempt (run-named "backward-char" 10) (lambda ((why string)) -99)))) (write-out "\n")
    0)))
