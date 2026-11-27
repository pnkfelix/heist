;; A client taking the bundle #:unqualified, as Fixpt's note does, its members' names imported.
(module-parameters ((env (load-moduleof "lower.fx") #:unqualified)))
(hide (import m-b wrap (type u)))
(define x41 (subr pure () int) (lambda () (extract (extract (wrap 41) inner) x)))
