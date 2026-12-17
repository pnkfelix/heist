;; A lookup with no default at hand: the value's type is the caller's (here a procedure), so "none" must be
;; made up, or the key looked up twice (`mapping-has?`, then `mapping-ref`).
(define-type handler (subr pure (int) int))
(define handlers (the (mapping symbol handler @t) (make-mapping (identity-of symbol))))
(mapping-set! handlers 'inc (lambda ((n int)) (+ n 1)))
(define run (subr (maxeff spin (read @t) (read @globals)) (symbol int) int)
  (lambda (name n)
    (if (mapping-has? handlers name)
        ((mapping-ref handlers name (lambda ((n int)) n)) n)     ; a second lookup, and a default never used
        -1)))
(list (run 'inc 1) (run 'dec 1))
