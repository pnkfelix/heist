;;; kit/macros.fx: let-fields binds each field once, evaluating its
;;; product once, and its own `p` is no one's but the template's.

(define kit-macros (load-module "../macros.fx"))
(import-with-syntax kit-macros (only let-fields))

(define-type pt (productof (#:x int) (#:y int)))
(define p pt (product (#:x 3) (#:y 4)))
(define made (ref int @heap) (new 0))
(define fresh-pt (subr (maxeff (read @heap) (write @heap) (read (globals made))) () pt)
  (lambda () (begin (set made (+ (get made) 1)) (product (#:x 10) (#:y 20)))))

(define check (subr (maxeff (read @heap) (write @heap) (read (globals p made fresh-pt))) () unit)
  (lambda ()
    (begin
      (assert (= (let-fields p ((a #:x) (b #:y)) (+ a b)) 7))
      ;; The template's `p` does not capture the program's `p`.
      (assert (= (let-fields (product (#:x 1) (#:y 2)) ((x #:x) (q #:y)) (+ x (+ q (extract p #:x)))) 6))
      ;; The product's expression is evaluated once, however many fields.
      (assert (= (let-fields (fresh-pt) ((a #:x) (b #:y)) (+ a b)) 30))
      (assert (= (get made) 1)))))

(check)
(write-out "macros: ok\n")
