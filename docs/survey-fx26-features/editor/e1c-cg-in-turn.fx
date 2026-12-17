;; C-g inside a turn, with what there is: the turn under attempt-within; when its time is up, look
;; whether a key waits (stdin-ready?: no read, so nothing is consumed); if none, the turn again from
;; its start with twice the time (a turn is cancellable, so it can be run again: at most twice the work).
(define-effect turn-eff (maxeff spin nondet (read @globals) (read @ed) (alloc @ed)))
(define-type outcome (sumof (#:ok int) (#:lost string) (#:quit int)))
(define count-to (subr turn-eff (int) int)
  (lambda (k) (letrec ((go (subr turn-eff (int int) int) (lambda (n acc) (if (= n k) acc (go (+ n 1) (+ acc 1)))))) (go 0 0))))
(define forever (subr turn-eff (int) int)
  (lambda (st) (letrec ((go (subr turn-eff (int) int) (lambda (n) (go (+ n 1))))) (go st))))
(define run-turn (subr (maxeff turn-eff (io stdin-poll)) ((subr turn-eff (int) int) int) outcome)
  (lambda (m st)
    (letrec ((try (subr (maxeff turn-eff (io stdin-poll)) (int int) outcome)
               (lambda (ms tries)
                 (attempt-within ms
                   (the outcome (sum #:ok (m st)))
                   (lambda ((why string)) (the outcome (sum #:lost why)))
                   (lambda () (if (stdin-ready?) (the outcome (sum #:quit tries)) (try (* ms 2) (+ tries 1))))))))
      (try 25 1))))
(define show (subr pure (outcome) string)
  (lambda (o) (tagcase o (#:ok n (string-append "ok " (int->string n)))
                         (#:lost w (string-append "lost: " w))
                         (#:quit n (string-append "given up at a key, after tries: " (int->string n))))))
(define main (subr (maxeff turn-eff (io stdout) (io stdin-poll)) () int)
  (lambda () (begin
    (write-out (show (run-turn count-to 30000000))) (write-out "\n")
    (write-out (show (run-turn forever 1))) (write-out "\n") 0)))
