;;; A model of combo/sat.fx with its region a parameter: the types, the effect and a solver record are of
;;; region `cb`, the caller's, not of a region named here.
(module-parameters ((cb region)))
(define-effect cb-eff (maxeff spin (read @globals) (read cb) (write cb) (alloc cb)))
(define-type ivec (arrayof int cb))
(define-type sat-solver (productof (#:vals (ref ivec cb)) (#:conflicts (ref int cb)) (#:budget (ref int cb))))
(define make-solver (subr cb-eff () sat-solver)
  (lambda () (product (#:vals (new (the ivec (make-array 64 0)))) (#:conflicts (new 0)) (#:budget (new -1)))))
"A search that 'finds' an answer after `n` steps (`seed` stands for a strategy), writing its state at each."
(define sat-solve (subr cb-eff (sat-solver int int) int)
  (lambda (s n seed)
    (let ((vals (get (extract s #:vals))) (conflicts (extract s #:conflicts)))
      (if (>= (get conflicts) n) (+ 10 seed)
          (begin (array-set! vals (modulo (get conflicts) 64) seed)
                 (set conflicts (+ (get conflicts) 1))
                 (sat-solve s n seed))))))
