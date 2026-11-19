;; Two definitions from one use, both naming the use's `op`: the second
;; places `op` in the scope of both names. No fact says so: each fact
;; tried is refused (see should-work.md).
(define-syntax def-two
  (macro (_ f @ bvar g @ bvar op @ (many expr)) (defn f g) (bind f in op) (bind g in op))
  (syntax-rules
    ((_ f g op) (begin (define* f (subr pure (int) int) (lambda (a) (op a 1)))
                       (define* g (subr pure (int) int) (lambda (a) (op a 2)))))))
(def-two inc inc2 +)
(inc2 (inc 1))
