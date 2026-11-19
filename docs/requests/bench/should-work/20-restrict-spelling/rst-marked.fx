(define m (module (define-type t int) (define x int 1)))
(define-type r (restrict (moduleof (desc t int) (val x int)) x (type t)))
