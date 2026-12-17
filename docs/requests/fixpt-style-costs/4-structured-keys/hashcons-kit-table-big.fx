;; The same work by kit's table (kit/tables.fx): casing's layout as a library, the hash and
;; equality given as procedures and kept in the table; nothing of the key's type in the library.
(define tables (load-module "../../../../kit/tables.fx"))
(import tables make-htable htable-ref htable-set! htable-count ints-hash (type htable))
(define-type ints (listof int acyclic))
(define-effect ef (maxeff spin (read @globals) (read @t) (write @t) (alloc @t)))
(define* same-ints? (subr spin (ints ints) bool)
  (lambda (a b) (cond ((null? a) (null? b)) ((null? b) #f) ((= (car a) (car b)) (same-ints? (cdr a) (cdr b))) (else #f))))
(define gates (the (htable ints int (maxeff spin (read @globals)) @t)
  (make-htable (lambda ((l ints)) (ints-hash l)) same-ints? (the ints nil) 0)))
(define count (ref int @t) (new 2))
(define gate! (subr ef (ints) int)
  (lambda (as)
    (let ((n (htable-ref gates as 0)))
      (if (> n 0) n
          (let ((m (get count))) (begin (set count (+ m 1)) (htable-set! gates as m) m))))))
(define work (subr ef (int int) int)
  (lambda (i acc)
    (if (>= i 3000000) acc
        (let ((j (modulo i 500000)))
          (work (+ i 1) (+ acc (gate! (list (+ j 2) (+ j 5) (- 0 (+ j 9))))))))))
(define main (subr ef () int) (lambda () (if (and (> (work 0 0) 0) (= (htable-count gates) 500000)) 0 1)))
