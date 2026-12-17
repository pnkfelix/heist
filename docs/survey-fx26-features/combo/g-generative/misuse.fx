;; the arguments the wrong way round: a literal where a term is wanted
(define m (load-module "ids.fx"))
(import m term-of id-of lit-of code-of lit-neg (type term) (type lit))
(define lits (the (arrayof int @cb) (make-array 16 0)))
(define set-lit! (subr (maxeff spin (read @globals) (write @cb)) (term lit) lit)
  (lambda (t l) (begin (array-set! lits (id-of t) (code-of l)) l)))
(set-lit! (lit-of 8) (term-of 3))
