;; => (2 3 4)
;; `define-poly`: a polymorphic definition, its binders written once.
(define-syntax define-poly
  (macro (_ n @ bvar ((d @ dvar kind) ...) t @ desc e @ expr) (defn n)
    (bind (d ...) in t) (bind (d ...) in e))
  (syntax-rules
    ((_ n ((d k) ...) t e) (define n (poly ((d k) ...) t) (plambda ((d k) ...) e)))))
(define-poly my-map ((p place) (a type) (b type) (e effect) (r region))
  (subr (maxeff e (read (acyclic p)) (alloc r)) ((subr e (a) b) (listof a (acyclic p))) (listof b r))
  (lambda (f l)
    (letrec ((go (subr (maxeff e (read (acyclic p)) (alloc r)) ((listof a (acyclic p))) (listof b r))
               (lambda (l) (if (null? l) nil (let ((y (f (car l)))) (cons y (go (cdr l)))))))) (go l))))
(my-map (lambda ((x int)) (+ x 1)) (list 1 2 3))
