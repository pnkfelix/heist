;;; A model of combo/term.fx: a module with state of its own (the term store), in the region sat.fx was given.
(module-parameters ((cb region) (m-sat (load-moduleof "minisat.fx" cb) #:unqualified)))
(define count (ref int cb) (new 0))
(define make-term (subr cb-eff () int) (lambda () (begin (set count (+ (get count) 1)) (get count))))
