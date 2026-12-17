;;; macros.fx: kit's macros -- the ones Heist's module files each defined
;;; for themselves, one copy a file, until Fixpt 6e8aa8a4 let a module file
;;; import a file's macros (docs/macros.md).
;;;
;;; `loop` and `iterate` are one macro by two names: a file where `loop` is
;;; already a name (a field, a tag, a variable whose list it heads) takes
;;; `iterate`. Each has its contract written: what each part is, and which
;;; binder is in scope where.
;;;
;;; A module file of no state, imported in a `hide`, so that the file does
;;; not give the macros on to its own importers:
;;;
;;;   (hide (define kit-macros (load-module "../kit/macros.fx"))
;;;         (import-with-syntax kit-macros (only loop unless)))

"`(loop go E ((x T init) ...) R body)`: a named loop, typed. Its
variables, each with its type and first value, then the type of its
result; the body calls `go` (of effect E) to loop again. The facts are
innermost scope first: `go` is in scope of the first values and of the
body, the variables of the body alone."
(define-syntax loop
  (macro (_ go @ bvar desc cs @ ((x @ bvar desc expr) ...) desc body @ expr) expr
    (bind go in cs) (bind go (x ...) in body))
  (syntax-rules
    ((_ go eff ((x t i) ...) r body) (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...)))))

"`loop` by another name, for a file where `loop` is a name already."
(define-syntax iterate
  (macro (_ go @ bvar desc cs @ ((x @ bvar desc expr) ...) desc body @ expr) expr
    (bind go in cs) (bind go (x ...) in body))
  (syntax-rules
    ((_ go eff ((x t i) ...) r body) (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...)))))

"`(when c e ...)`: `e ...` if `c`, else nothing."
(define-syntax when
  (macro (_ c @ expr e @ expr ...) expr)
  (syntax-rules ((_ c e ...) (if c (begin e ...) #u))))

"`(unless c e ...)`: `e ...` unless `c`."
(define-syntax unless
  (macro (_ c @ expr e @ expr ...) expr)
  (syntax-rules ((_ c e ...) (if c #u (begin e ...)))))

"`(let-fields e ((x k) ...) body)`: `body` with each `x` the field `k` of
the product `e` (Fixpt's suggestion, 2026-11-27): `e` is evaluated once,
the fields read in order, `(let ((x (extract p k)) ...) body)` of it."
(define-syntax let-fields
  (macro (_ e @ expr ((x @ bvar k @ label) ...) body @ expr) expr
    (bind (x ...) in body))
  (syntax-rules
    ((_ e ((x k) ...) body)
     (let ((p e)) (let ((x (extract p k)) ...) body)))))

"`(do-each E (l T list) body)`: `body` for each place in `list`, in order: `l` is the list from that place
on (`(car l)` its element), of type T, a list's. `body` is of effect E and is done for what it does. It is
`(loop go E ((l T list)) unit (if (null? l) #u (begin body (go (cdr l)))))`, the commonest loop of all,
with nothing to name and no way to forget the step. (One body: a macro's signature cannot yet say that a
binder is in scope of each of several, Fixpt's TODO §289; write `(begin ...)`.)"
(define-syntax do-each
  (macro (_ desc (l @ bvar desc expr) body @ expr) expr
    (bind l in body))
  (syntax-rules
    ((_ eff (l t init) body)
     (letrec ((go (subr eff (t) unit) (lambda (l) (if (null? l) #u (begin body (go (cdr l))))))) (go init)))))

"`(map-each E (l T list) R body)`: the list, of type R, of `body`'s values for each place in `list`, in
order; `l` as in `do-each`. It is `(loop go E ((l T list)) R (if (null? l) nil (cons body (go (cdr
l)))))`."
(define-syntax map-each
  (macro (_ desc (l @ bvar desc expr) desc body @ expr) expr
    (bind l in body))
  (syntax-rules
    ((_ eff (l t init) r body)
     (letrec ((go (subr eff (t) r) (lambda (l) (if (null? l) nil (cons body (go (cdr l))))))) (go init)))))
