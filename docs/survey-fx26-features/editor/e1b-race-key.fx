;; Can a turn be raced against a key arriving (C-g stopping a turn half way)?
(define-effect turn-eff (maxeff spin nondet (read @globals) (read @ed) (alloc @ed)))
(define forever (subr turn-eff (int) int)
  (lambda (st) (letrec ((go (subr turn-eff (int) int) (lambda (n) (go (+ n 1))))) (go st))))
(define main (subr (maxeff turn-eff (io stdout) (io stdin)) () int)
  (lambda ()
    (let ((r (race (forever 1) (tagcase (read-byte) (#:byte b (- 0 b)) (else y -1000)))))
      (begin (write-out (int->string r)) (write-out "\n") 0))))
