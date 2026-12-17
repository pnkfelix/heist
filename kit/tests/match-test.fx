;;; kit/match.fx: patterns matched in order, `,x` a binder, literals as themselves, rests, quasiquote in a
;;; body, the matched expression evaluated once, and the macro's own names no one's but its template's.

(define kit-match (load-module "../match.fx"))
(import-with-syntax kit-match (only match unquote))

(define count (ref int @heap) (new 0))
(define-effect eff (maxeff spin (read @heap) (write @heap) (read @globals)))
(define next (subr eff () datum)
  (lambda () (begin (set count (+ (get count) 1)) (the datum '(add 1 2)))))
(define kind (subr eff (datum) string)
  (lambda (d)
    (match d
      ((steps ,a) "one") ((steps ,a ,b) "two") ((-> . ,cols) "arrow") ((#:k ,x) "key")
      (("ab" 2.5) "string and float") (() "empty") (7 "seven") ((,h . ,r) "headed") (,z "other"))))
(define swap (subr eff (datum) datum)
  (lambda (d)
    (match d
      ((add ,a ,b) (the datum `(plus ,b ,a)))
      ((neg ,a) (the datum `(minus ,(swap a))))
      (,z z))))
(define v 'outer-v)
(define g 'outer-g)

(define check (subr eff () unit)
  (lambda ()
    (begin
      (assert (string=? (kind '(steps 1)) "one"))
      (assert (string=? (kind '(steps 1 2)) "two"))
      (assert (string=? (kind '(steps 1 2 3)) "headed"))
      (assert (string=? (kind '(-> a b c)) "arrow"))
      (assert (string=? (kind '(#:k 9)) "key"))
      (assert (string=? (kind (the datum (list (the datum (string-append "a" "b")) (the datum 2.5)))) "string and float"))
      (assert (string=? (kind '()) "empty"))
      (assert (string=? (kind 7) "seven"))
      (assert (string=? (kind 'steps) "other"))
      (assert (string=? (kind "steps") "other"))
      (assert (equal? (swap '(add 1 2)) '(plus 2 1)))
      (assert (equal? (swap '(neg (add 3 4))) '(minus (plus 4 3))))
      (assert (equal? (swap '(add 1)) '(add 1)))
      ;; the expression matched is evaluated once, however many clauses are tried
      (assert (equal? (match (next) ((sub ,a ,b) a) ((add ,a 3) a) ((add ,a ,b) b) (,z z)) 2))
      (assert (= (get count) 1))
      ;; the template's `v` and `g` are not the program's
      (assert (equal? (match (the datum '(add 1 2)) ((add ,x ,y) (the datum (list v g x))) (,z z)) '(outer-v outer-g 1))))))

(check)
(write-out "match: ok\n")
