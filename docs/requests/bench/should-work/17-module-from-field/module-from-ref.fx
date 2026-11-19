;; A module of an abstract type kept in a record's field, opened where it is
;; read: the field's type says the module type, but `with` asks for it again.
(define-type sig (moduleof (abs st type) (val state st) (val peek (subr (read @heap) (st) int))))
(define m sig (module (define-type st (ref int @heap)) (define state st (new 7))
                      (define peek (subr (read @heap) (st) int) (lambda ((s st)) (get s)))))
(define-type holder (productof (th (ref sig @heap))))
(define h holder (product (th (new m))))
(let ((th (get (extract h th)))) (with th (peek state)))
