;; machine.fx's fused comparisons (s7-flt/s7-flt? ... 5 pairs) from one macro
(define-type value (sumof (#:int int) (#:bool bool) (#:other unit)))
(define-type global (ref value @sc))
(define-effect eff (maxeff spin (read @globals) (read @sc)))
(define intact (ref bool @sc) (new #t))
(define* gcall2 (subr eff (global value value) value) (lambda (c a b) (sum #:other #u)))
(define* true? (subr pure (value) bool) (lambda (v) (tagcase v (#:bool b b) (else x #t))))
(define-syntax define-fused-compare
  (macro (_ name @ bvar name? @ bvar op @ expr) (defn name name?) (bind name in op) (bind name name? in op))
  (syntax-rules
    ((_ name name? op)
     (begin
       (define* name (subr eff (global value value) value)
         (lambda (c a b)
           (tagcase a
             (#:int i (tagcase b (#:int j (if (get intact) (sum #:bool (op i j)) (gcall2 c a b))) (else y (gcall2 c a b))))
             (else y (gcall2 c a b)))))
       (define* name? (subr eff (global value value) bool)
         (lambda (c a b)
           (tagcase a
             (#:int i (tagcase b (#:int j (if (get intact) (op i j) (true? (gcall2 c a b)))) (else y (true? (gcall2 c a b)))))
             (else y (true? (gcall2 c a b))))))))))
(define-fused-compare flt flt? <)
(define-fused-compare fge fge? >=)
(define g global (new (sum #:other #u)))
(flt? g (sum #:int 1) (sum #:int 2))
(fge g (sum #:int 1) (sum #:int 2))
