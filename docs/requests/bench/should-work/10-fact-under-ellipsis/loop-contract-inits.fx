;; As loop-contract-rings.fx, saying that each init is in the loop name's
;; scope (it is: `(go i ...)` is the letrec's body).
(define-syntax loop
  (macro (_ go @ bvar eff @ desc ((x @ bvar t @ desc i @ expr) ...) r @ desc body @ expr) expr
    (bind go in body) (bind go in i) ... (bind (x ...) in body))
  (syntax-rules
    ((_ go eff ((x t i) ...) r body) (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...)))))
(loop go spin ((i int 0) (acc int 0)) int (if (> i 10) acc (go (+ i 1) (+ acc i))))
