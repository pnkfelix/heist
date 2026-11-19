;; A definition's `poly` binders are in scope in what it is defined as
;; (no `plambda`): but not in a macro use's description parts there.
(define-syntax loop
  (syntax-rules
    ((_ go eff ((x t i) ...) r body) (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...)))))
(define count-of
  (poly ((p place) (a type))
    (subr (read (acyclic p)) ((listof a (acyclic p))) int))
  (lambda (l)
    (loop go (read (acyclic p)) ((l (listof a (acyclic p)) l) (n int 0)) int
      (if (null? l) n (go (cdr l) (+ n 1))))))
(count-of (list 1 2 3))
