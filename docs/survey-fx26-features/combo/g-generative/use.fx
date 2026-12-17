;; blast.fx's set-lit!: (blaster term literal). The table by term is indexed by the term's id.
(define m (load-module "ids.fx"))
(import m term-of id-of lit-of code-of lit-neg (type term) (type lit))
(define lits (the (arrayof int @cb) (make-array 16 0)))
(define set-lit! (subr (maxeff spin (read @globals) (write @cb)) (term lit) lit)
  (lambda (t l) (begin (array-set! lits (id-of t) (code-of l)) l)))
(code-of (set-lit! (term-of 3) (lit-neg (lit-of 8))))
;; 20,000,000 negations through the seal, to see what it costs
(define run (subr (maxeff spin (read @globals)) (int lit) int) (lambda (i l) (if (= i 20000000) (code-of l) (run (+ i 1) (lit-neg l)))))
(run 0 (lit-of 8))
