;; A circuit's value as a type of its own (circuit.fx: "a circuit value is an int, its id").
(define-generative lit int #:seal as-lit #:unseal lit-id)
(define c-true lit (as-lit 1))
(define c-false lit (as-lit -1))
(define c-not (subr pure (lit) lit) (lambda (x) (as-lit (- 0 (lit-id x)))))
(define c-same? (subr pure (lit lit) bool) (lambda (a b) (= (lit-id a) (lit-id b))))
(define c-and2 (subr pure (lit lit) lit)
  (lambda (a b) (cond ((c-same? a c-false) c-false) ((c-same? a c-true) b) ((c-same? b c-true) a) ((c-same? b c-false) c-false)
                      (else (as-lit (+ (* 1000 (lit-id a)) (lit-id b)))))))
