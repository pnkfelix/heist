;; A macro-defining macro given a list of field names, `(many (data ...))`,
;; for the macro it defines to hand to one whose signature says `(label ...)`.
(define-syntax field-count
  (macro (_ (data ...)) expr)
  (syntax-rules ((_ ()) 0) ((_ (f . r)) (+ 1 (field-count r)))))
(define-syntax def-counter
  (macro (_ bvar (many (data ...))) defn)
  (syntax-rules
    ((_ name fs) (define-syntax name (syntax-rules ((_) (field-count fs)))))))
(def-counter three (x y z))
(three)
