;;; match.fx: kit's `match`, a datum taken apart by patterns (Fixpt 799d0ed5's syntax types, its TODO §319;
;;; the macro is Fixpt's `macros/match-quasi.fx`).
;;;
;;; A file of its own, not in macros.fx: it defines `unquote` as a mark of its patterns, and a file that
;;; imports `match` must import `unquote` with it (without it `,x` is read as the list `(unquote x)`, to be
;;; matched as written: nothing is refused, and no clause matches; docs/fx26-surprises.md, entry 37):
;;;
;;;   (hide (define kit-match (load-module "../kit/match.fx"))
;;;         (import-with-syntax kit-match (only match unquote)))
;;;
;;; Quasiquote is as it was in such a file: `(plus ,b ,a) in a clause's body makes a datum.

"`(match e (pattern body) ...)`: `e`, a datum, against each pattern in order; the value of the first clause's
`body` whose pattern it is of; an error if none (so end with `(,x …)`). A pattern is `,x` (anything, bound
to `x` in the body, a datum), `()`, a literal (a symbol, keyword, string, number: matched as itself), or
`(pattern . pattern)`, so `(add ,a ,b)` is a list of three headed `add`, and `(-> . ,cols)` a list headed
`->` with its rest. The bodies are of one type. A variable is bound once; `e` is evaluated once."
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
     ((_ t a k f) (if (equal? t (the datum 'a)) k (f)))))
  (match
   (macro/addressed (expr (pat (import expr (cage (at (path #:a #:a))))) ...) expr)
   (syntax-rules
     ((_ t) (error "match: no clause matched"))
     ((_ t (p k) c ...) (let ((v t)) (m1 v p k (lambda () (match v c ...))))))))
