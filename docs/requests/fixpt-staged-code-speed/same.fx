;; Request to Fixpt, docs/requests/fixpt-staged-code-speed.md: one piece of code compiled by `stage` twelve
;; times in one process, each copy timed when it is staged, and then all twelve timed again. Nothing
;; differs between the copies but when (and so where) they were compiled. One copy runs 40% slower.
;;   fixpt run same.fx
;; The code is what alibi generates for the queens program's four rules, staged in one list as alibi does;
;; the third (a diagonal rule) is timed:
;;   (never (queen r1 c1) (queen r2 c2) (!= r1 r2) (= (- r1 c1) (- r2 c2)))
;; The module stands in for alibi's grounder: N atoms, each with two numeric arguments.
(define-effect e (maxeff spin stage (read @globals) (read @g) (write @g) (alloc @g) (io clock) (io stdout)))
(define N int 3000)
(define count (ref int @g) (new 0))
(define args (arrayof (listof int acyclic) @g) (make-array 3000 (the (listof int acyclic) nil)))
(define-type fn (subr e ((subr e ((listof int acyclic) (listof int acyclic)) unit)) unit))
(define-type fns (listof fn acyclic))
(define rt
  (module
    (define-effect rt-eff e)
    (define rt-nil (listof int acyclic) nil)
    (define rt-dom (subr e (int) int) (lambda (key) 2))
    (define rt-each (subr e (int (subr e (int int) unit)) unit)
      (lambda (dom f) (letrec ((go (subr e (int) unit) (lambda (i) (if (>= i N) #u (begin (f i i) (go (+ i 1))))))) (go 0))))
    (define rt-index (subr e (int int) int) (lambda (dom mask) 0))
    (define rt-mix (subr e (int int) int) (lambda (h x) (+ (* h 31) x)))
    (define rt-each-at (subr e (int int (subr e (int int) unit)) unit) (lambda (ix h f) #u))
    (define rt-args (subr e (int) (listof int acyclic)) (lambda (s) (array-ref args s)))
    (define rt-num? (subr e (int) bool) (lambda (s) #t))
    (define rt-val (subr e (int) int) (lambda (s) s))
    (define rt-fact? (subr e (int) bool) (lambda (a) #f))
    (define rt-never (subr e ((listof int acyclic)) unit) (lambda (body) (set count (+ (get count) 1))))))
(define say (subr e (string) unit) (lambda (s) (tagcase (write-out (string-append s "\n")) (#:done u #u) (#:failed x #u))))
(define code-0 datum
  '(list (lambda ((k (subr rt-eff ((listof int acyclic) (listof int acyclic)) unit))) (let* ((t6 (rt-dom 2))) (let ((acc rt-nil)) (rt-each t6 (lambda ((t1 int) (t2 int)) (let ((t3 (rt-args t2))) (let ((t4 (car t3))) (let ((t5 (cdr t3))) (let ((v1 t4)) (let ((acc (if (rt-fact? t1) acc (cons (* 3 t1) acc)))) (k (list v1 -1) acc))))))))))) (lambda ((k (subr rt-eff ((listof int acyclic) (listof int acyclic)) unit))) (let* ((t15 (rt-dom 3)) (t16 (rt-index t15 2)) (t17 (rt-dom 3))) (let ((acc rt-nil)) (rt-each t17 (lambda ((t1 int) (t2 int)) (let ((t3 (rt-args t2))) (let ((t4 (car t3))) (let ((t5 (cdr t3))) (let ((v1 t4)) (let ((b1 (rt-num? v1))) (let ((n1 (if b1 (rt-val v1) 0))) (let ((t6 (car t5))) (let ((t7 (cdr t5))) (let ((v2 t6)) (let ((acc (if (rt-fact? t1) acc (cons (* 3 t1) acc)))) (rt-each-at t16 (rt-mix 0 v2) (lambda ((t8 int) (t9 int)) (let ((t10 (rt-args t9))) (let ((t11 (car t10))) (let ((t12 (cdr t10))) (let ((v3 t11)) (let ((b3 (rt-num? v3))) (let ((n3 (if b3 (rt-val v3) 0))) (let ((t13 (car t12))) (let ((t14 (cdr t12))) (if (= v2 t13) (let ((acc (if (rt-fact? t8) acc (cons (* 3 t8) acc)))) (if (not (= v1 v3)) (rt-never acc) #u)) #u)))))))))))))))))))))))))) (lambda ((k (subr rt-eff ((listof int acyclic) (listof int acyclic)) unit))) (let* ((t15 (rt-dom 3)) (t16 (rt-dom 3))) (let ((acc rt-nil)) (rt-each t16 (lambda ((t1 int) (t2 int)) (let ((t3 (rt-args t2))) (let ((t4 (car t3))) (let ((t5 (cdr t3))) (let ((v1 t4)) (let ((b1 (rt-num? v1))) (let ((n1 (if b1 (rt-val v1) 0))) (let ((t6 (car t5))) (let ((t7 (cdr t5))) (let ((v2 t6)) (let ((b2 (rt-num? v2))) (let ((n2 (if b2 (rt-val v2) 0))) (let ((acc (if (rt-fact? t1) acc (cons (* 3 t1) acc)))) (rt-each t15 (lambda ((t8 int) (t9 int)) (let ((t10 (rt-args t9))) (let ((t11 (car t10))) (let ((t12 (cdr t10))) (let ((v3 t11)) (let ((b3 (rt-num? v3))) (let ((n3 (if b3 (rt-val v3) 0))) (let ((t13 (car t12))) (let ((t14 (cdr t12))) (let ((v4 t13)) (let ((b4 (rt-num? v4))) (let ((n4 (if b4 (rt-val v4) 0))) (let ((acc (if (rt-fact? t8) acc (cons (* 3 t8) acc)))) (if (not (= v1 v3)) (if b1 (if b2 (if b3 (if b4 (if (= (- n1 n2) (- n3 n4)) (rt-never acc) #u) #u) #u) #u) #u) #u)))))))))))))))))))))))))))))))) (lambda ((k (subr rt-eff ((listof int acyclic) (listof int acyclic)) unit))) (let* ((t15 (rt-dom 3)) (t16 (rt-dom 3))) (let ((acc rt-nil)) (rt-each t16 (lambda ((t1 int) (t2 int)) (let ((t3 (rt-args t2))) (let ((t4 (car t3))) (let ((t5 (cdr t3))) (let ((v1 t4)) (let ((b1 (rt-num? v1))) (let ((n1 (if b1 (rt-val v1) 0))) (let ((t6 (car t5))) (let ((t7 (cdr t5))) (let ((v2 t6)) (let ((b2 (rt-num? v2))) (let ((n2 (if b2 (rt-val v2) 0))) (let ((acc (if (rt-fact? t1) acc (cons (* 3 t1) acc)))) (rt-each t15 (lambda ((t8 int) (t9 int)) (let ((t10 (rt-args t9))) (let ((t11 (car t10))) (let ((t12 (cdr t10))) (let ((v3 t11)) (let ((b3 (rt-num? v3))) (let ((n3 (if b3 (rt-val v3) 0))) (let ((t13 (car t12))) (let ((t14 (cdr t12))) (let ((v4 t13)) (let ((b4 (rt-num? v4))) (let ((n4 (if b4 (rt-val v4) 0))) (let ((acc (if (rt-fact? t8) acc (cons (* 3 t8) acc)))) (if (not (= v1 v3)) (if b1 (if b2 (if b3 (if b4 (if (= (+ n1 n2) (+ n3 n4)) (rt-never acc) #u) #u) #u) #u) #u) #u))))))))))))))))))))))))))))))))))
(define kept (ref (listof fn acyclic) @g) (new nil))
(define timed (subr e (string fn) unit)
  (lambda (name f)
    (letrec ((best (subr e (int int) int)
               (lambda (k m)
                 (if (= k 0) m
                     (let ((t0 (i64->int (clock))))
                       (begin (f (lambda ((vals (listof int acyclic)) (body (listof int acyclic))) #u))
                              (best (- k 1) (min m (- (i64->int (clock)) t0)))))))))
      (say (string-append name ": " (int->string (quotient (best 5 1000000000000) 1000000)) " ms for " (int->string (* N N)) " pairs")))))
(define try (subr e (string datum) unit)
  (lambda (name code)
    (stage rt pure fns code
      (p (let ((f (car (cdr (cdr (p)))))) (begin (set kept (cons f (get kept))) (timed name f))))
      (why (say (string-append name " refused: " (extract why #:message)))))))
(define main (subr e () int)
  (lambda ()
    (begin
      (letrec ((fill (subr e (int) unit) (lambda (i) (if (>= i N) #u (begin (array-set! args i (list (quotient i 60) (remainder i 60))) (fill (+ i 1)))))))
        (fill 0))
      (try "copy  1, when staged" code-0)
      (try "copy  2, when staged" code-0)
      (try "copy  3, when staged" code-0)
      (try "copy  4, when staged" code-0)
      (try "copy  5, when staged" code-0)
      (try "copy  6, when staged" code-0)
      (try "copy  7, when staged" code-0)
      (try "copy  8, when staged" code-0)
      (try "copy  9, when staged" code-0)
      (try "copy 10, when staged" code-0)
      (try "copy 11, when staged" code-0)
      (try "copy 12, when staged" code-0)
      (say "the same twelve procedures, timed again (the last staged first):")
      (letrec ((again (subr e ((listof fn acyclic) int) unit)
                 (lambda (l k) (if (null? l) #u (begin (timed (string-append "copy " (int->string k) ", again") (car l)) (again (cdr l) (- k 1)))))))
        (again (get kept) 12))
      0)))
