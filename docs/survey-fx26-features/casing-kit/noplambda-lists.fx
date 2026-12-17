;; kit/lists.fx's map, filter and list-sort's shape, without the plambda (surprises entry 16, fixed).
(hide (define kit-macros (load-module "/home/pnkfelix/Dev/LangPlay/heist/kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(define map
  (poly ((p place) (a type) (b type) (e effect) (r region))
    (subr (maxeff e (read (acyclic p)) (alloc r)) ((subr e (a) b) (listof a (acyclic p))) (listof b r)))
  (lambda (f l)
    (loop go (maxeff e (read (acyclic p)) (alloc r)) ((l (listof a (acyclic p)) l)) (listof b r)
      (if (null? l) nil (let ((y (f (car l)))) (cons y (go (cdr l))))))))
(define filter
  (poly ((p place) (a type) (e effect) (r region))
    (subr (maxeff e (read (acyclic p)) (alloc r)) ((subr e (a) bool) (listof a (acyclic p))) (listof a r)))
  (lambda (keep? l)
    (loop go (maxeff e (read (acyclic p)) (alloc r)) ((l (listof a (acyclic p)) l)) (listof a r)
      (cond ((null? l) nil)
            ((keep? (car l)) (cons (car l) (go (cdr l))))
            (else (go (cdr l)))))))
(define delete
  (poly ((p place) (a type) (e effect) (r region))
    (subr (maxeff e (read (acyclic p)) (alloc r)) (a (listof a (acyclic p)) (subr e (a a) bool)) (listof a r)))
  (lambda (x l same?) (filter (lambda ((y a)) (not (same? x y))) l)))
