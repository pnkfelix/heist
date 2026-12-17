;; A table keyed by strings (by contents: nothing compared by identity), read inside an `attempt`.
(define ages (the (mapping string int @t) (make-mapping (identity-of string))))
(mapping-set! ages "ada" 36)
(define age (subr (maxeff spin (read @t) (read @globals)) (string) int)
  (lambda (name) (mapping-ref ages name -1)))
(age "ada")
(attempt (age "ada") (lambda ((why string)) -99))
