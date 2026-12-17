;; The term store with hash-consing by a table keyed by value: a term's key is a frozen product of what makes
;; it (operator, parameters, arguments, sort), and `(make-eqtable (identity-of key))` finds it. No buckets, no
;; chain, no `mix`, no `rehash!`, no stored hash.
(define-effect cb-eff (maxeff spin (read @globals) (read @cb) (write @cb) (alloc @cb) (write @k)))
(define-type ints (listof int acyclic))
(define-type key (productof (#:op string) (#:params ints) (#:args ints) (#:sort int)))
(define-type term-info (productof (#:key key) (#:name string)))
(define no-info term-info (product (#:key (the key (product (#:op "") (#:params nil) (#:args nil) (#:sort 0)))) (#:name "")))
(define infos (ref (arrayof term-info @cb) @cb) (new (the (arrayof term-info @cb) (make-array 1024 no-info))))
(define count (ref int @cb) (new 0))
(define ids (the (eqtable key int @k @cb) (make-eqtable (identity-of key))))
(define term-count (subr cb-eff () int) (lambda () (get count)))
(define make-app* (subr cb-eff (string ints string ints int) int)
  (lambda (op params name args sort)
    (let* ((k (the key (product (#:op op) (#:params params) (#:args args) (#:sort sort))))
           (found (eqtable-ref ids k -1)))
      (if (>= found 0) found
          (let ((t (get count)))
            (begin
              (if (>= t (array-length (get infos)))
                  (let ((n (* 2 (array-length (get infos)))) (old (get infos)))
                    (let ((w (the (arrayof term-info @cb) (make-array n no-info))))
                      (letrec ((copy (subr cb-eff (int) unit) (lambda (k) (if (>= k t) #u (begin (array-set! w k (array-ref old k)) (copy (+ k 1)))))))
                        (begin (copy 0) (set infos w)))))
                  #u)
              (array-set! (get infos) t (product (#:key k) (#:name name)))
              (eqtable-set! ids k t)
              (set count (+ t 1))
              t))))))
(define make-app (subr cb-eff (string ints ints int) int)
  (lambda (op params args sort) (make-app* op params "" args sort)))

;; 300,000 makings, 150,000 distinct: (and a b) over earlier ids, each made twice.
(define run (subr cb-eff (int int) int)
  (lambda (i acc)
    (if (= i 300000) acc
        (let* ((j (modulo i 150000)) (a (modulo (* j 7919) (+ j 2))) (b (modulo (* j 104729) (+ j 3))))
          (run (+ i 1) (+ acc (make-app (if (= 0 (modulo j 3)) "and" (if (= 1 (modulo j 3)) "or" "bvadd")) nil (list a b) -1)))))))
(run 0 0)
(term-count)

