;; A library's typed `match`: `(match e (pat body) ...)`, the first clause
;; whose pattern matches; `,x` binds `x` in that clause's body.
(define-syntax unquote (trailmark))
(define-syntax pat
  (syntax-type
    (mu pat (oneof (export () (cage)) (export atom (cage))
                   (export ((trailmark unquote) bvar) (cage (rho ((path #:d #:a) var))))
                   (export (pat . (import pat (cage (at (path #:a)))))
                           (cage (at (path #:d)) (at (path #:a))))))))
(define-syntax-rec
  (m1
   (macro/addressed (expr pat (import expr (cage (at (path #:d #:a)))) expr) expr)
   (syntax-rules #:trailmarks (unquote)
     ((_ t () k f) (if (null? t) k (f)))
     ((_ t (unquote x) k f) (let ((x t)) k))
     ((_ t (p . r) k f)
      (let ((v t) (g f)) (if (pair? v) (m1 (car v) p (m1 (cdr v) r k g) g) (g))))
     ((_ t a k f) (if (let ((u t) (q (the datum 'a))) (if (symbol? u) (if (symbol? q) (symbol=? u q) #f) (equal? u q))) k (f)))))
  (match
   (macro/addressed (expr (pat (import expr (cage (at (path #:a #:a))))) ...) expr)
   (syntax-rules
     ((_ t) (error "match: no clause matched"))
     ((_ t (p k) c ...) (let ((v t)) (m1 v p k (lambda () (match v c ...))))))))
