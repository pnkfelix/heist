;;; records.fx: kit's macros for copying a record with some fields changed.
;;;
;;;   (define-type settings (productof (count bool) (limit int) (check bool)))
;;;   (define-updater settings-but (count limit check))
;;;   (settings-but s (limit 5))   ; s, but for its limit
;;;
;;; A macro can't read a type's fields, so `define-updater` is told them,
;;; in the type's order, once per type; each use then names only the fields
;;; it changes. A field it names that the record lacks is refused where the
;;; use is expanded.
;;;
;;; `product-with` is a procedural (explicit-renaming) macro, as
;;; `syntax-rules` can't compare field names. A program that loads one pays
;;; about 15 ms once (docs/requests/should-work.md §23), so these are kept
;;; apart from macros.fx, which every program loads. Import in a `hide`:
;;;
;;;   (hide (define kit-records (load-module "../kit/records.fx"))
;;;         (import-with-syntax kit-records (only define-updater)))

"`(product-with e (f ...) (g v) ...)`: the product `e` is, but for each
field `g` given, which is `v`. The `f`s are all of `e`'s fields, in order.
`e` runs once, before the `v`s."
(define-syntax product-with
  (macro (_ e @ expr (data ...) (label v @ expr) ...) expr)
  (er-macro-transformer
    (lambda (form rename compare)
      (let* ((e (car (cdr form)))
             (fields (car (cdr (cdr form))))
             (given (cdr (cdr (cdr form))))
             (o (rename 'o)))
        (letrec ((same? (subr pure (datum datum) bool)
                   (lambda (a b) (or (and (symbol? a) (symbol? b) (symbol=? a b)) (and (keyword? a) (keyword? b) (equal? a b)))))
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
                               (error "product-with: a field given is not one of the record's")))
                         #u)))
                 (each (subr spin (datum) datum)
                   (lambda (fs) (if (pair? fs) (cons `(,(car fs) ,(value-of (car fs) given)) (each (cdr fs))) '()))))
          (begin
            (check given)
            `(,(rename 'let) ((,o ,e)) ,(cons (rename 'product) (each fields)))))))))

"`(define-updater name (f ...))`: defines the macro `name`, which copies a
product of the fields `f ...` (all of them, in order) but for those its use
gives: `(name e (g v) ...)`."
(define-syntax define-updater
  (macro (_ name @ bvar (many (data ...))) (defn (name (macro (_ expr (label expr) ...) expr))))
  (syntax-rules
    ((_ name fs)
     (define-syntax name (macro (_ expr (label expr) (... ...)) expr)
       (syntax-rules ((_ e (g v) (... ...)) (product-with e fs (g v) (... ...))))))))
