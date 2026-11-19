;; => 10
;; loop's contract in Herman's form: go scopes over the inits (an import on
;; the whole list) and the body; the xs over the body, inside go's ring.
(define-syntax loop
  (macro/addressed
    (bvar desc
     (import ((export (bvar desc expr) (rho ((path #:a) var))) ...) (rho ((path #:a) var)))
     desc
     (import expr (cage (at (path #:d #:d #:a)) (rho ((path #:a) var)))))
    expr)
  (syntax-rules
    ((_ go eff ((x t i) ...) r body) (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...)))))
(loop go spin ((i int 0) (acc int 0)) int (if (> i 4) acc (go (+ i 1) (+ acc i))))
