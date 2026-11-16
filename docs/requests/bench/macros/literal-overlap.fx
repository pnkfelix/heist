;; => a `union`'s members must be told apart by their shapes in the
;;    source; `string-cases`'s signature, inferred, is
;;    `(data ((union (literal else) data) expr) data ...)`
;; `else` is a literal; R7RS tries clauses in order.
;; On f9001a3d, `else` a trailmark (`#:trailmarks (else)`): told apart,
;;    the inferred `(macro (_ data ((oneof (trailmark else) data) expr)
;;    data ...) expr)`, refused as item 3's recursion is; with the
;;    signature `(macro (_ (many expr) (oneof ((trailmark else) expr)
;;    (expr expr)) ...) expr)` written, => B.
(define-syntax-rec
  (string-cases (syntax-rules #:trailmarks (else)
                  ((_ v (else d)) d)
                  ((_ v (k e) c ...) (if (string=? v k) e (string-cases v c ...))))))
(write-out (let ((v "b")) (string-cases v ("a" "A") ("b" "B") (else "?"))))
