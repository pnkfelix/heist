;; As blast.fx's ite gates today: a table keyed by the text "c x y". 400,000 lookups, 200,000 distinct keys.
(define tables (load-module "fx26:table.fx"))
(import tables make-table table-ref table-set! table-has? (type table))
(define t (the (table string int @t) (make-table string-hash string=?)))
(define key (subr pure (int int int) string)
  (lambda (c x y) (string-append (int->string c) (string-append " " (string-append (int->string x) (string-append " " (int->string y)))))))
(define run (subr (maxeff spin (read @globals) (read @t) (write @t) (alloc @t)) (int int) int)
  (lambda (i hits)
    (if (= i 400000) hits
        (let* ((j (modulo i 200000)) (c (modulo j 1009)) (x (modulo j 1013)) (y (+ 100000 (quotient j 997))) (k (key c x y)))
          (if (table-has? t k) (run (+ i 1) (+ hits (table-ref t k 0)))
              (begin (table-set! t k 1) (run (+ i 1) hits)))))))
(run 0 0)
