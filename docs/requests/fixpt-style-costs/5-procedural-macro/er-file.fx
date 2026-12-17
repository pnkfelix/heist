;; `product-with`: a product like another but for the fields given.
;; (product-with e (f ...) (g v) ...): the f's are the fields of e's
;; product, in order; each g one of them, given value v; the others e's.
;; `e` runs once, before the v's.
(define-syntax product-with
  (macro (_ e @ expr (data ...) (label v @ expr) ...) expr)
  (er-macro-transformer
    (lambda (form rename compare)
      (let* ((e (car (cdr form)))
             (fields (car (cdr (cdr form))))
             (given (cdr (cdr (cdr form))))
             (o (rename 'o)))
        (letrec ((same? (subr pure (datum datum) bool)
                   (lambda (a b) (and (symbol? a) (symbol? b) (symbol=? a b))))
                 (has? (subr spin (datum datum) bool)
                   (lambda (f fs) (and (pair? fs) (or (same? f (car fs)) (has? f (cdr fs))))))
                 (value-of (subr spin (datum datum) datum)
                   (lambda (f l)
                     (if (pair? l)
                         (let ((gv (car l)))
                           (if (and (pair? gv) (pair? (cdr gv)) (same? (car gv) f))
                               (car (cdr gv))
                               (value-of f (cdr l))))
                         `(,(rename 'extract) ,o ,f))))
                 (check (subr spin (datum) unit)
                   (lambda (l)
                     (if (pair? l)
                         (let ((gv (car l)))
                           (if (and (pair? gv) (has? (car gv) fields)) (check (cdr l))
                               (error "product-with: a field given is not one of the fields listed")))
                         #u)))
                 (each (subr spin (datum) datum)
                   (lambda (fs) (if (pair? fs) (cons `(,(car fs) ,(value-of (car fs) given)) (each (cdr fs))) '()))))
          (begin
            (check given)
            `(,(rename 'let) ((,o ,e)) ,(cons (rename 'product) (each fields)))))))))
(define z int 0)
