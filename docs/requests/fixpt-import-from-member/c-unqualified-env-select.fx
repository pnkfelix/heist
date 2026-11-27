;; The same, a member's type selected short, `(select m-a t)`.
(module-parameters ((env (load-moduleof "lower.fx") #:unqualified)))
(define t0 (subr pure () (select m-a t)) (lambda () (m-a::mk 0)))
(define x41 (subr pure () int) (lambda () (extract (t0) x)))
