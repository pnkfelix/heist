;;; Macro uses (not expanded), kit's loop, and a module given away.
(define-syntax twice-of
  (macro (_ f @ expr) expr)
  (syntax-rules ((_ f) (lambda (x) (f (f x))))))
(define inc (lambda (n) (+ n 1)))
(define g (twice-of inc))
(define r (g 1))
(define count (lambda (k) (loop go spin ((i int 0)) int (if (< i k) (go (+ i 1)) i))))
(define c (count 3))
(define api (module (define hook (lambda (h) (h 0)))))
(define s (make-session api))
(define-syntax define-twice
  (macro (_ (name @ bvar f @ expr)) (defn name))
  (syntax-rules ((_ (name f)) (define name (lambda (x) (f (f x)))))))
(define-twice (twice2 inc))
(define r2 (twice2 (lambda (y) y)))
;; Keyword labels: the same as bare ones.
(define-type kopt (sumof (#:none unit) (#:some (productof (#:v int)))))
(define kv (lambda (n) (sum #:some (product (#:v n)))))
(define kget (lambda (o) (tagcase o (#:some p (extract p #:v)) (else y 0))))
(define kr (kget (kv 5)))
