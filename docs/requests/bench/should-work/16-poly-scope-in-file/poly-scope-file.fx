(define count-of
  (poly ((p place) (a type))
    (subr (read (acyclic p)) ((listof a (acyclic p))) int))
  (lambda (l)
    (letrec ((go (subr (read (acyclic p)) ((listof a (acyclic p)) int) int)
               (lambda (l n) (if (null? l) n (go (cdr l) (+ n 1))))))
      (go l 0))))
