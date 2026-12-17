;; casing's formulas made as data: with list/cons/sym as written today, and with quasiquote.
(define-type datums (listof datum acyclic))
(define sym (subr pure (string) datum) (lambda (s) (string->symbol s)))
(define fn datum 'f) (define o datum 'Owner) (define this-f datum '(join this f)) (define n string "S")
(define cols datums (list 'A '(col B #:lone))) (define args datums (list 'x 'y)) (define fact datum '(some this))
;; model.fx:1310, #:apart
(define a1 datum (the datum (list (sym "all") (list (list (sym "this") (sym "that") o (the datum #:disj)))
                                  (list (sym "no") (list (sym "inter") this-f (list (sym "join") (sym "that") fn))))))
(define a2 datum (the datum `(all ((this that ,o #:disj)) (no (inter ,this-f (join that ,fn))))))
;; model.fx:1304, a field within its columns, owner by owner
(define b1 datum (the datum (list (sym "in") fn (the datum (cons (sym "->") (cons o cols))))))
(define b2 datum (the datum `(in ,fn (-> ,o ,@cols))))
;; model.fx:1286, a sig's fact of each atom
(define c1 datum (the datum (list (sym "all") (list (list (sym "this") (sym n))) fact)))
(define c2 datum (the datum `(all ((this ,(sym n))) ,fact)))
;; model.fx:1160, != as not =
(define d1 datum (the datum (cons (sym "=") args)))
(define d2 datum (the datum `(= ,@args)))
(list (equal? a1 a2) (equal? b1 b2) (equal? c1 c2) (equal? d1 d2))
