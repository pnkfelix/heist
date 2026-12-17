(define m (load-module "/tmp/claude-1000/-home-pnkfelix-Dev-LangPlay-heist/46ab960c-d90d-49c1-a62f-76e247c8f855/scratchpad/survey/casing-kit/lit-module.fx"))
(import m c-true c-false c-not c-and2 c-same? (type lit))
;; a matrix: cells of circuit values, one a tuple; its index is an int, and so is a position of a trace
(define-type matrix (productof (#:arity int) (#:cells (arrayof lit @cb))))
(define cells (the (arrayof lit @cb) (make-array 4 c-false)))
(array-set! cells 2 c-true)
(define m-ref (subr (read @cb) (matrix int) lit) (lambda (m i) (array-ref (extract m #:cells) i)))
(define mat matrix (product (#:arity 1) (#:cells cells)))
(c-same? (c-and2 (m-ref mat 2) (c-not c-false)) c-true)
