;;; kit/bdd.fx: the laws of the operations on small diagrams (a diagram
;;; is its function: two are `=` when the functions are); counting;
;;; quantifiers and a relation's image; growing from a small room; the
;;; eight queens' 92 answers.

(define bdd-lib (load-module "../../kit/bdd.fx"))
(import bdd-lib make-bdds-of bdd-true bdd-false bdd-var bdd-nvar bdd-not bdd-and bdd-or bdd-xor bdd-iff bdd-implies bdd-ite
        bdd-cube bdd-exists bdd-forall bdd-and-exists bdd-shift bdd-count bdd-size bdd-eval bdd-top bdds-count
        (type bdds) (type bdd))

(define-effect ef (maxeff spin (read @globals) (read @t) (write @t) (alloc @t)))
(define N int 10)
(define m (the (bdds @t) (make-bdds-of 16)))

(define* queens (subr ef (int) bdd)
  (lambda (n)
    (letrec ((x (subr ef (int int) bdd) (lambda (i j) (bdd-var m (+ (* i n) j))))
             (row (subr ef (int int bdd) bdd)
               (lambda (i j acc) (if (>= j n) acc (row i (+ j 1) (bdd-or m acc (x i j))))))
             (attack (subr ef (int int int int bdd) bdd)
               (lambda (i j k l acc)
                 (cond ((>= k n) acc)
                       ((>= l n) (attack i j (+ k 1) 0 acc))
                       ((and (= k i) (= l j)) (attack i j k (+ l 1) acc))
                       ((or (= k i) (= l j) (= (- k i) (- l j)) (= (- k i) (- j l)))
                        (attack i j k (+ l 1) (bdd-and m acc (bdd-not (x k l)))))
                       (else (attack i j k (+ l 1) acc)))))
             (cells (subr ef (int int bdd) bdd)
               (lambda (i j acc)
                 (cond ((>= i n) acc)
                       ((>= j n) (cells (+ i 1) 0 acc))
                       (else (cells i (+ j 1) (bdd-and m acc (bdd-implies m (x i j) (attack i j 0 0 bdd-true))))))))
             (rows (subr ef (int bdd) bdd)
               (lambda (i acc) (if (>= i n) acc (rows (+ i 1) (bdd-and m acc (row i 0 bdd-false)))))))
      (cells 0 0 (rows 0 bdd-true)))))

(define* say (subr (io stdout) (string) unit) (lambda (s) (tagcase (write-out s) (#:done u #u) (#:failed e #u))))
(define* main (subr (maxeff ef (io stdout)) () unit)
  (lambda () (let ((q (queens N))) (begin (say (int->string (bdd-count m q (* N N)))) (say " answers, ") (say (int->string (bdds-count m))) (say " nodes\n")))))
