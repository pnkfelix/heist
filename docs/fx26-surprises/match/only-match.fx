;; `match` imported without the mark `unquote` its patterns use: nothing is refused, `,a` is read as the
;; list `(unquote a)` to be matched as written, and no clause matches. With `(only match unquote)`: "one".
(define lib (load-module "match-lib.fx"))
(import-with-syntax lib (only match))
(define f (subr pure (datum) string)
  (lambda (d) (match d ((steps ,a) "one") ((steps ,a ,b) "two"))))
(f '(steps 1))
