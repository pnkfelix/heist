;; => 3
;; A transformer using kit's lists at phase 1.
(begin-for-syntax
  (define kit-lists (load-module "kit-lists-copy.fx"))
  (import kit-lists list-index))
(define-syntax arity-of
  (er-macro-transformer
    (lambda (form rename compare)
      (let ((n (list-index (lambda ((d datum)) (and (symbol? d) (symbol=? d 'end))) (the (listof datum acyclic) (list 'a 'b 'c 'end)))))
        (if (bool? n) 0 n)))))
(arity-of)
