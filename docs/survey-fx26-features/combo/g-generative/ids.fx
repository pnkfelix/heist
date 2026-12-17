;;; A term and a literal, each a type of its own over an int (combo has both, and sorts, variables and
;;; clause numbers, as `int`). The seal and unseal are the file's alone; what it gives out are procedures.
(define-generative term int #:seal as-term #:unseal term-id)
(define-generative lit int #:seal as-lit #:unseal lit-code)
(define* term-of (subr pure (int) term) (lambda (n) (as-term n)))
(define* id-of (subr pure (term) int) (lambda (t) (term-id t)))
(define* lit-of (subr pure (int) lit) (lambda (n) (as-lit n)))
(define* code-of (subr pure (lit) int) (lambda (l) (lit-code l)))
(define* lit-neg (subr pure (lit) lit) (lambda (l) (as-lit (bitwise-xor (lit-code l) 1))))
