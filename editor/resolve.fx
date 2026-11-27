;;; resolve.fx: what each name in an FX-26 text refers to, as the text
;;; shows (cahoots' `(yank actor scope)`, yank's `binder-at`; the first
;;; stage of docs/fx26-analysis.md).
;;;
;;; A walk over the reader's syntax -- not Fixpt's parser's trees, whose
;;; binders have no spans -- with an environment of the local binders in
;;; scope, innermost first, each with its span. A symbol that is a use is
;;; resolved to the innermost local binder of its name, else to a
;;; definition of the file's (at the top level, or an item of a `module`),
;;; else to nothing known here (a standard name, or another file's). Types
;;; and values are looked up alike: FX-26 keeps them apart, but a name's
;;; binder is what M-. wants either way.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)))
(hide (import m-lower m-base m-buffer))
(hide (import m-base directory-of (type syn)))
(hide (import m-buffer clean-path (type binder binders reference references links link macro-sig macro-sigs files-macros)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member? find last list-sort))


(define-type syns-a (listof syn acyclic))

;; The symbol an atom is, or "".
(hide (define* atom-symbol (subr spin (syn) string)
  (lambda (x)
    (tagcase x
      (#:atom (d a b xpn) (typecase d (symbol s (symbol->string s)) (else y "")))
      (else y "")))))

(hide (define* syn-start (subr pure (syn) int)
  (lambda (x) (tagcase x (#:atom (d a b xpn) a) (#:lst (i d a b xpn) a) (#:dotted (i t d a b xpn) a) (#:vec (i d a b xpn) a)))))
(hide (define* syn-end (subr pure (syn) int)
  (lambda (x) (tagcase x (#:atom (d a b xpn) b) (#:lst (i d a b xpn) b) (#:dotted (i t d a b xpn) b) (#:vec (i d a b xpn) b)))))

(define* items-of (subr pure (syn) syns-a)
  (lambda (x) (tagcase x (#:lst (i d a b xpn) i) (else y nil))))

;; The binder an atom names, if it is a symbol.
(hide (define* binder-of (subr spin (syn binders) binders)
  (lambda (x acc)
    (let ((n (atom-symbol x)))
      (if (string=? n "") acc (cons (product (#:name n) (#:start (syn-start x)) (#:end (syn-end x))) acc))))))

;; A parameter: `x`, or `(x type)`.
(hide (define* param-binder (subr spin (syn binders) binders)
  (lambda (p acc)
    (tagcase p
      (#:lst (items d a b xpn) (if (pair? items) (binder-of (car items) acc) acc))
      (else y (binder-of p acc))))))

(hide (define* params-binders (subr spin (syns-a binders) binders)
  (lambda (ps acc) (if (null? ps) acc (params-binders (cdr ps) (param-binder (car ps) acc))))))

;; The first of `xs`'s items that is a list, its items; or nil.
(define* second (subr pure (syns-a) syns-a)
  (lambda (xs) (if (and (pair? xs) (pair? (cdr xs))) (cdr xs) nil)))

(define* lookup (subr spin (string binders) (sumof (#:none unit) (#:found binder)))
  (lambda (n env)
    (tagcase (find (lambda ((b binder)) (string=? (extract b #:name) n)) env)
      (#:some b (sum #:found b))
      (#:none u (sum #:none #u)))))

"The names a definition-like form defines, onto `acc`: `(define x …)`,
`(define* x …)`, `(define-type t …)` or `(define-type (t p …) …)`,
`(define-effect e …)`, `(define-generative t …)`, a `define-datatype`'s type
and each variant's constructor, `define-rec`'s names, and `import`'s; and
the names `define-frame-command` (frame.fx), `define-buffer-command` and
`define-buffer-msg` (buffer.fx) and `define-updater` (kit) define."
(hide (define* defined-binders (subr spin (syn binders) binders)
  (lambda (form acc)
    (let* ((items (items-of form))
           (head (if (pair? items) (atom-symbol (car items)) ""))
           (rest (if (pair? items) (cdr items) nil)))
      (cond ((member? head (list "define" "define*" "define-type" "define-effect" "define-generative"
                                  "define-frame-command" "define-buffer-command" "define-buffer-msg"
                                  "define-updater") string=?)
             (if (pair? rest)
                 (tagcase (car rest)
                   (#:lst (is d a b xpn) (if (pair? is) (binder-of (car is) acc) acc))
                   (else y (binder-of (car rest) acc)))
                 acc))
            ((string=? head "define-datatype")
             (if (pair? rest)
                 (loop variants spin ((vs syns-a (cdr rest)) (acc binders (tagcase (car rest)
                                                                            (#:lst (is d a b xpn) (if (pair? is) (binder-of (car is) acc) acc))
                                                                            (else y (binder-of (car rest) acc))))) binders
                   (if (null? vs) acc
                       (variants (cdr vs)
                                 (let ((is (items-of (car vs))))
                                   (if (pair? is) (binder-of (car is) acc) acc)))))
                 acc))
            ((string=? head "define-rec")
             (loop go spin ((bs syns-a rest) (acc binders acc)) binders
               (if (null? bs) acc
                   (go (cdr bs) (let ((is (items-of (car bs))))
                                  (if (pair? is) (binder-of (car is) acc) acc))))))
            ((string=? head "import")
             ;; `(import m name … (type t …) (effect e …))`: the names, the
             ;; marked groups' too.
             (loop go spin ((xs syns-a (if (pair? rest) (cdr rest) nil)) (acc binders acc)) binders
               (if (null? xs) acc
                   (go (cdr xs)
                       (tagcase (car xs)
                         (#:lst (is d a b xpn) (go (if (pair? is) (cdr is) nil) acc))
                         (else y (binder-of (car xs) acc)))))))
            ((string=? head "hide")
             (loop go spin ((xs syns-a rest) (acc binders acc)) binders
               (if (null? xs) acc (go (cdr xs) (defined-binders (car xs) acc)))))
            (else acc))))))

"The binders the forms `xs` define, as items in one scope."
(hide (define* items-binders (subr spin ((listof syn acyclic) binders) binders)
  (lambda (xs acc) (if (null? xs) acc (items-binders (cdr xs) (defined-binders (car xs) acc))))))

(define-type names (listof string acyclic))
;; A part of a pattern matched: its name ("" if none), its kind (`expr`,
;; `bvar`, `label`, `_`, …), the use's syntax it matched, and the names
;; of the parts it lies in.
(hide (define-type mpart (productof (#:name string) (#:kind string) (#:node syn) (#:within names))))
(hide (define-type mparts (listof mpart acyclic)))
;; A pattern's element: `name @ kind`, or a bare kind; repeated if `...`
;; follows it.
(hide (define-type elem (productof (#:name string) (#:kind syn) (#:rep bool))))
(hide (define-type elems (listof elem acyclic)))
;; `(bind A … in C)`: the binders of the parts named A in the part C.
(hide (define-type fact (productof (#:names names) (#:scope string))))
(hide (define-type facts (listof fact acyclic)))

"The signature of macro `n` in `sigs`, as a list of none or one."
(define* macro-sig-of (subr spin (string macro-sigs) syns-a)
  (lambda (n sigs)
    (cond ((string=? n "") nil)
          ((null? sigs) nil)
          ((string=? (extract (car sigs) #:name) n) (list (extract (car sigs) #:form)))
          (else (macro-sig-of n (cdr sigs))))))

"The signatures of the macros text `xs` defines, `(define-syntax n (macro
…) …)`, at its top level or in a `hide` or `module`."
(define* text-macro-sigs (subr spin (syns-a macro-sigs) macro-sigs)
  (lambda (xs acc)
    (if (null? xs) acc
        (text-macro-sigs (cdr xs)
          (let* ((is (items-of (car xs))) (h (if (pair? is) (atom-symbol (car is)) "")))
            (cond ((member? h (list "hide" "module") string=?) (text-macro-sigs (cdr is) acc))
                  ((and (string=? h "define-syntax") (pair? (cdr is)) (pair? (cdr (cdr is)))
                        (not (string=? (atom-symbol (car (cdr is))) ""))
                        (let ((f (items-of (car (cdr (cdr is)))))) (and (pair? f) (string=? (atom-symbol (car f)) "macro"))))
                   (cons (product (#:name (atom-symbol (car (cdr is)))) (#:form (car (cdr (cdr is))))) acc))
                  (else acc)))))))

;; A pattern's items as elements.
(hide (define* elements (subr spin (syns-a) elems)
  (lambda (ps)
    (if (null? ps) nil
        (let* ((named (and (not (string=? (atom-symbol (car ps)) "")) (pair? (cdr ps))
                           (string=? (atom-symbol (car (cdr ps))) "@") (pair? (cdr (cdr ps)))))
               (name (if named (atom-symbol (car ps)) ""))
               (kind (if named (car (cdr (cdr ps))) (car ps)))
               (more (if named (cdr (cdr (cdr ps))) (cdr ps)))
               (rep (and (pair? more) (string=? (atom-symbol (car more)) "..."))))
          (cons (product (#:name name) (#:kind kind) (#:rep rep)) (elements (if rep (cdr more) more))))))))

(hide (define* singles (subr spin (elems) int)
  (lambda (es) (cond ((null? es) 0) ((extract (car es) #:rep) (singles (cdr es))) (else (+ 1 (singles (cdr es))))))))

;; Elements `es` matched against a use's items: a repeated element takes
;; as many items as the elements after it leave.
(define-rec
  (match-elems (->* (elems syns-a names mparts) (sumof (#:none unit) (#:some mparts)))
    (lambda (es items ws acc)
      (cond ((null? es) (if (null? items) (sum #:some acc) (sum #:none #u)))
            ((extract (car es) #:rep)
             (loop take spin ((n int (- (length items) (singles (cdr es)))) (items syns-a items) (acc mparts acc))
                   (sumof (#:none unit) (#:some mparts))
               (cond ((< n 0) (sum #:none #u))
                     ((= n 0) (match-elems (cdr es) items ws acc))
                     (else (tagcase (match-one (car es) (car items) ws acc)
                             (#:none u (sum #:none #u))
                             (#:some acc (take (- n 1) (cdr items) acc)))))))
            ((null? items) (sum #:none #u))
            (else (tagcase (match-one (car es) (car items) ws acc)
                    (#:none u (sum #:none #u))
                    (#:some acc (match-elems (cdr es) (cdr items) ws acc)))))))
  (match-one (->* (elem syn names mparts) (sumof (#:none unit) (#:some mparts)))
    (lambda (e item ws acc)
      (let-fields e ((name #:name) (kind #:kind))
        (let ((k (atom-symbol kind)) (ks (items-of kind)))
          (cond ((not (string=? k "")) (sum #:some (cons (product (#:name name) (#:kind k) (#:node item) (#:within ws)) acc)))
                ;; A union of shapes: not looked into; walked as an expression.
                ((and (pair? ks) (string=? (atom-symbol (car ks)) "oneof"))
                 (sum #:some (cons (product (#:name name) (#:kind "expr") (#:node item) (#:within ws)) acc)))
                (else (tagcase item
                        (#:lst (is d a b xpn) (match-elems (elements ks) is (if (string=? name "") ws (cons name ws)) acc))
                        (else y (sum #:none #u))))))))))

"A pattern's items matched against a use's items: the parts, or none if
the use is not of the pattern's shape."
(define* match-parts (subr spin (syns-a syns-a names) (sumof (#:none unit) (#:some mparts)))
  (lambda (ps items ws) (match-elems (elements ps) items ws nil)))

;; The symbols of `x`, a name or a list of names, `...` left out.
(hide (define* fact-names (subr spin (syn names) names)
  (lambda (x acc)
    (let ((n (atom-symbol x)))
      (cond ((string=? n "...") acc)
            ((not (string=? n "")) (cons n acc))
            (else (loop go spin ((l syns-a (items-of x)) (acc names acc)) names
                    (if (null? l) acc (go (cdr l) (fact-names (car l) acc))))))))))

;; A signature's facts: each `(bind A … in C)`.
(hide (define* bind-facts (subr spin (syns-a) facts)
  (lambda (fs)
    (if (null? fs) nil
        (let ((is (items-of (car fs))))
          (if (and (pair? is) (string=? (atom-symbol (car is)) "bind"))
              (loop go spin ((l syns-a (cdr is)) (ns names nil)) facts
                (cond ((null? l) (bind-facts (cdr fs)))
                      ((and (string=? (atom-symbol (car l)) "in") (pair? (cdr l)))
                       (cons (product (#:names ns) (#:scope (atom-symbol (car (cdr l))))) (bind-facts (cdr fs))))
                      (else (go (cdr l) (fact-names (car l) ns)))))
              (bind-facts (cdr fs))))))))

;; The binders part `pt` sees: those of the `bvar` parts each fact names,
;; whose scope is `pt` or a part it lies in.
(hide (define* seen-by (subr spin (mpart mparts facts binders) binders)
  (lambda (pt parts fs env)
    (if (null? fs) env
        (seen-by pt parts (cdr fs)
          (let-fields (car fs) ((ns #:names) (scope #:scope))
            (if (or (string=? scope (extract pt #:name)) (member? scope (extract pt #:within) string=?))
                (loop add spin ((ps mparts parts) (env binders env)) binders
                  (cond ((null? ps) env)
                        ((and (string=? (extract (car ps) #:kind) "bvar") (member? (extract (car ps) #:name) ns string=?))
                         (add (cdr ps) (binder-of (extract (car ps) #:node) env)))
                        (else (add (cdr ps) env))))
                env)))))))

;; The binders `new` has that `old` has not (those a scope binds, in front),
;; each a reference to itself onto `acc`: a binding site, which syntax.fx
;; colours, and which is no use of its binder (buffer.fx's `uses-of`).
(hide (define* introduced (subr spin (binders binders references) references)
  (lambda (new old acc)
    (loop go spin ((l binders new) (k int (- (length new) (length old))) (acc references acc)) references
      (if (or (<= k 0) (null? l)) acc
          (let-fields (car l) ((start #:start) (end #:end))
            (go (cdr l) (- k 1) (cons (product (#:start start) (#:end end) (#:binder-start start) (#:binder-end end)) acc))))))))
;; The walk: forms `xs` in environment `env` (locals, innermost first,
;; then the definitions in scope), references found onto `acc`, newest
;; first.
(define-rec
  (resolve-all (->* (macro-sigs (listof syn acyclic) binders references) references)
    (lambda (sigs xs env acc) (if (null? xs) acc (resolve-all sigs (cdr xs) env (resolve-syn sigs (car xs) env acc)))))
  (resolve-syn (->* (macro-sigs syn binders references) references)
    (lambda (sigs x env acc)
      (tagcase x
        (#:atom (d a b xpn)
          (let ((n (atom-symbol x)))
            (if (string=? n "")
                acc
                (tagcase (lookup n env)
                  (#:found bd (let-fields bd ((start #:start) (end #:end)) (cons (product (#:start a) (#:end b) (#:binder-start start) (#:binder-end end))
                                  acc)))
                  (#:none u (cons (product (#:start a) (#:end b) (#:binder-start -1) (#:binder-end -1)) acc))))))
        (#:dotted (items tail d a b xpn) (resolve-syn sigs tail env (resolve-all sigs items env acc)))
        (#:vec (items d a b xpn) acc)
        (#:lst (items d a b xpn)
          (let ((head (if (pair? items) (atom-symbol (car items)) ""))
                (rest (if (pair? items) (cdr items) nil)))
            (resolve-form sigs head rest items env acc))))))
  ;; A list whose head is the symbol `head` ("" if it is not one).
  (resolve-form (->* (macro-sigs string (listof syn acyclic) (listof syn acyclic) binders references) references)
    (lambda (sigs head rest items env acc)
      (cond
        ;; Quoted data refers to nothing.
        ((member? head (list "quote" "quasiquote") string=?) acc)
        ;; `(lambda (p …) body …)`, `(rlambda r (p …) body …)`: the
        ;; parameters' types in `env`, the body in it and the parameters.
        ((string=? head "lambda")
         (if (pair? rest)
             (let ((ps (items-of (car rest))))
               (let ((inner (params-binders ps env))) (resolve-all sigs (cdr rest) inner (introduced inner env (resolve-param-types sigs ps env acc)))))
             acc))
        ((string=? head "vlambda")
         (if (pair? rest) (let ((inner (param-binder (car rest) env))) (resolve-all sigs (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(plambda ((t kind) …) body)`: type binders.
        ((string=? head "plambda")
         (if (pair? rest) (let ((inner (params-binders (items-of (car rest)) env))) (resolve-all sigs (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(let ((x e) …) body …)`: each `e` outside; the body inside.
        ((string=? head "let")
         (if (pair? rest)
             (let ((bs (items-of (car rest))))
               (let ((inner (bindings-binders bs env))) (resolve-all sigs (cdr rest) inner (introduced inner env (resolve-binding-values sigs bs env acc)))))
             acc))
        ;; `(let* …)`: each binding sees those before it.
        ((string=? head "let*")
         (if (pair? rest)
             (loop go spin ((bs (listof syn acyclic) (items-of (car rest))) (env binders env) (acc references acc)) references
               (if (null? bs)
                   (resolve-all sigs (cdr rest) env acc)
                   (let ((inner (bindings-binders (the syns-a (list (car bs))) env)))
                     (go (cdr bs) inner (introduced inner env (resolve-binding-values sigs (the syns-a (list (car bs))) env acc))))))
             acc))
        ;; `(letrec ((x T e) …) body …)`: every name in scope everywhere.
        ((string=? head "letrec")
         (if (pair? rest)
             (let* ((bs (items-of (car rest))) (inner (bindings-binders bs env)))
               (resolve-all sigs (cdr rest) inner (resolve-binding-values sigs bs inner (introduced inner env acc))))
             acc))
        ;; `(letregion r body …)` and its kin: the region named.
        ((member? head (list "letregion" "letrena" "letreap" "letfreeze") string=?)
         (if (pair? rest) (let ((inner (param-binder (car rest) env))) (resolve-all sigs (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(tagcase e (tag x body) (tag (x y) body) (else y body))`.
        ((string=? head "tagcase")
         (if (pair? rest)
             (loop arms spin ((as (listof syn acyclic) (cdr rest)) (acc references (resolve-syn sigs (car rest) env acc))) references
               (if (null? as) acc
                   (let ((is (items-of (car as))))
                     (arms (cdr as)
                           (if (and (pair? is) (pair? (cdr is)))
                               (let ((names (tagcase (car (cdr is))
                                              (#:lst (ns d a b xpn) (params-binders ns env))
                                              (else y (binder-of (car (cdr is)) env)))))
                                 (resolve-all sigs (cdr (cdr is)) names (introduced names env acc)))
                               acc)))))
             acc))
        ;; `(typecase e (shape x body) … (else x body))`.
        ((string=? head "typecase")
         (if (pair? rest)
             (loop arms spin ((as (listof syn acyclic) (cdr rest)) (acc references (resolve-syn sigs (car rest) env acc))) references
               (if (null? as) acc
                   (let ((is (items-of (car as))))
                     (arms (cdr as)
                           (if (and (pair? is) (pair? (cdr is)))
                               (let ((inner (binder-of (car (cdr is)) env))) (resolve-all sigs (cdr (cdr is)) inner (introduced inner env acc)))
                               acc)))))
             acc))
        ;; `(case key ((datum …) e …) … (else e …))`: the data are not uses.
        ((string=? head "case")
         (if (pair? rest)
             (loop clauses spin ((cs (listof syn acyclic) (cdr rest)) (acc references (resolve-syn sigs (car rest) env acc))) references
               (if (null? cs) acc
                   (let ((is (items-of (car cs))))
                     (clauses (cdr cs) (if (pair? is) (resolve-all sigs (cdr is) env acc) acc)))))
             acc))
        ;; `(product (label e) …)`: the labels are not uses.
        ((string=? head "product")
         (loop fields spin ((fs (listof syn acyclic) rest) (acc references acc)) references
           (if (null? fs) acc
               (let ((is (items-of (car fs))))
                 (fields (cdr fs) (if (pair? is) (resolve-all sigs (cdr is) env acc) acc))))))
        ;; `(extract e label)`, `(sum tag e)`: the label and tag are not uses.
        ((string=? head "extract") (if (pair? rest) (resolve-syn sigs (car rest) env acc) acc))
        ((string=? head "sum") (resolve-all sigs (second rest) env acc))
        ;; `(define-frame-command (name (x T) …) (fr f) body)` (frame.fx's
        ;; macro), and `define-buffer-command` and `define-buffer-msg` of
        ;; `(b)` (buffer.fx's): the types outside; the body in the `x`s and
        ;; the frame's or buffer's names.
        ((member? head (list "define-frame-command" "define-buffer-command" "define-buffer-msg") string=?)
         (if (and (pair? rest) (pair? (cdr rest)))
             (let ((xs (let ((is (items-of (car rest)))) (if (pair? is) (cdr is) nil))))
               (let ((inner (params-binders (items-of (car (cdr rest))) (params-binders xs env))))
                 (resolve-all sigs (cdr (cdr rest)) inner (introduced inner env (resolve-param-types sigs xs env acc)))))
             acc))
        ;; `(frame-lambda (fr f) body)` (frame.fx's macro).
        ((string=? head "frame-lambda")
         (if (pair? rest) (let ((inner (params-binders (items-of (car rest)) env))) (resolve-all sigs (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(define-updater name (f …))` (kit/records.fx): field names, not uses.
        ((string=? head "define-updater") acc)
        ;; A definition: its name is a binder, not a use; the rest is walked.
        ((member? head (list "define" "define*" "define-type" "define-effect" "define-generative") string=?)
         (resolve-all sigs (second rest) env acc))
        ((string=? head "define-datatype") acc)
        ((string=? head "define-rec")
         (loop go spin ((bs (listof syn acyclic) rest) (acc references acc)) references
           (if (null? bs) acc
               (go (cdr bs) (resolve-all sigs (second (items-of (car bs))) env acc)))))
        ((string=? head "import") (if (pair? rest) (resolve-syn sigs (car rest) env acc) acc))
        ;; A module: its items' names in scope in all its items.
        ((string=? head "module") (resolve-all sigs rest (items-binders rest env) acc))
        ((string=? head "hide") (resolve-all sigs rest env acc))
        ;; A macro whose signature is known (the text's own, or the index's):
        ;; its binders by the signature's `bvar` parts, in scope where its
        ;; `bind` facts say (`resolve-macro-use`).
        ((pair? (macro-sig-of head sigs))
         (resolve-macro-use sigs (car (macro-sig-of head sigs)) items env acc))
        ;; Anything else: each item, the head included.
        (else (resolve-all sigs items env acc)))))
  ;; A use `items` of a macro of signature `form`, `(macro PATTERN RESULT
  ;; FACT …)`: matched part by part (`match-parts`); each `bvar` part a
  ;; binding site; each part a `(bind A … in C)` fact puts in C (or under
  ;; it), walked with A's binders; `label` parts no names; the rest walked.
  ;; A use the pattern does not match, walked as any form.
  (resolve-macro-use (->* (macro-sigs syn (listof syn acyclic) binders references) references)
    (lambda (sigs form items env acc)
      (let* ((fs (items-of form))
             (pat (if (and (pair? fs) (pair? (cdr fs))) (car (cdr fs)) form))
             (facts (if (and (pair? fs) (pair? (cdr fs)) (pair? (cdr (cdr fs)))) (cdr (cdr (cdr fs))) nil))
             (got (match-parts (items-of pat) items nil)))
        (tagcase got
          (#:none u (resolve-all sigs items env acc))
          (#:some parts
            (let ((binds (bind-facts facts)))
              (loop go spin ((ps (listof mpart acyclic) parts) (acc references acc)) references
                (if (null? ps) acc
                    (let ((pt (car ps)))
                      (go (cdr ps)
                          (cond ((string=? (extract pt #:kind) "bvar")
                                 (let ((inner (binder-of (extract pt #:node) env))) (introduced inner env acc)))
                                ((member? (extract pt #:kind) (list "_" "label" "defn" "dvar") string=?) acc)
                                (else (resolve-syn sigs (extract pt #:node) (seen-by pt parts binds env) acc)))))))))))))
  ;; `((x e) …)`'s values, each `e` (the last item: `(x T e)` has a type).
  (resolve-binding-values (->* (macro-sigs (listof syn acyclic) binders references) references)
    (lambda (sigs bs env acc)
      (if (null? bs) acc
          (resolve-binding-values sigs (cdr bs) env (resolve-all sigs (cdr (if (pair? (items-of (car bs))) (items-of (car bs)) (the syns-a (list (car bs)))))
                                                            env acc)))))
  ;; The types of parameters `((x T) …)`, in `env`.
  (resolve-param-types (->* (macro-sigs (listof syn acyclic) binders references) references)
    (lambda (sigs ps env acc)
      (if (null? ps) acc
          (resolve-param-types sigs (cdr ps) env
                               (let ((is (items-of (car ps))))
                                 (if (pair? is) (resolve-all sigs (cdr is) env acc) acc))))))
  (bindings-binders (->* ((listof syn acyclic) binders) binders)
    (lambda (bs env) (if (null? bs) env (bindings-binders (cdr bs) (param-binder (car bs) env))))))

"The signatures of the macros a text in file `file` imports (its links'
names, `links`) from the files in `known`, the index's."
(define* imported-macro-sigs (subr spin (string links files-macros) macro-sigs)
  (lambda (file links known)
    (loop go spin ((ls links links) (acc macro-sigs nil)) macro-sigs
      (if (null? ls) acc
          (let-fields (car ls) ((name #:name) (f #:file))
            (go (cdr ls)
                (if (and (> (string-length f) 5) (string=? (substring f 0 5) "fx26:")) acc
                    (let ((path (clean-path (string-append (directory-of file) f))))
                      (loop files spin ((ks files-macros known)) macro-sigs
                        (cond ((null? ks) acc)
                              ((string=? (extract (car ks) #:file) path)
                               (let ((found (macro-sig-of name (extract (car ks) #:macros))))
                                 (if (pair? found) (cons (product (#:name name) (#:form (car found))) acc) acc)))
                              (else (files (cdr ks)))))))))))))

"The references of a text's top-level forms `xs`: each use of a name, and
its binder (-1 if not in the text). The text's definitions are in scope
everywhere in it."
(define* resolve-text (subr spin ((listof syn acyclic) macro-sigs) references)
  (lambda (xs sigs)
    ;; In the text's order: a scope's binders are found after what it
    ;; reads first (a parameter's type), so sorted, by where each starts.
    (the references (list-sort (lambda ((a reference) (b reference)) (< (extract a #:start) (extract b #:start)))
                               (resolve-all (text-macro-sigs xs sigs) xs (items-binders xs nil) nil)))))

"The file a module expression loads: the string of the first
`(load-module \"f\")`, `(load-moduleof \"f\" …)` or `(load-input \"f\")`
in it, or \"\"."
(hide (define* loaded-file (subr spin (syn) string)
  (lambda (x)
    (let ((is (items-of x)))
      (if (and (pair? is) (member? (atom-symbol (car is)) (list "load-module" "load-moduleof" "load-input") string=?)
               (pair? (cdr is)))
          (tagcase (car (cdr is))
            (#:atom (d a b xpn) (typecase d (string s s) (else y "")))
            (else y ""))
          (loop go spin ((xs (listof syn acyclic) is)) string
            (if (null? xs) ""
                (let ((f (loaded-file (car xs)))) (if (string=? f "") (go (cdr xs)) f)))))))))

"A text's links: each module it names by loading a file, at its binder
-- `(define m (… (load-module \"f\") …))`, or `(m (load-moduleof \"f\" …))`
in its `module-parameters` -- to the file, so that M-. on `m` visits it;
and each name its `import`s and `import-with-syntax`es bring in from such
a module, to the module's file. At the top level, or in a `hide`."
(define* import-links (subr spin ((listof syn acyclic)) links)
  (lambda (xs)
    (letrec ((tops (subr spin ((listof syn acyclic)) (listof syn acyclic))
               ;; The top-level forms, those in a `hide` among them.
               (lambda (xs)
                 (if (null? xs) nil
                     (let ((is (items-of (car xs))))
                       (if (and (pair? is) (string=? (atom-symbol (car is)) "hide"))
                           (append (tops (cdr is)) (tops (cdr xs)))
                           (cons (car xs) (tops (cdr xs))))))))
             (binder (subr spin (syn string) links)
               ;; The module named by atom `x`, of file `f`, as a link.
               (lambda (x f)
                 (tagcase x
                   (#:atom (d a b xpn)
                     (let ((n (atom-symbol x)))
                       (if (or (string=? n "") (string=? f "")) nil (list (product (#:name n) (#:start a) (#:end b) (#:file f))))))
                   (else y nil))))
             (modules (subr spin ((listof syn acyclic)) links)
               (lambda (xs)
                 (if (null? xs) nil
                     (let ((is (items-of (car xs))))
                       (append
                        (cond ((and (pair? is) (string=? (atom-symbol (car is)) "define")
                                    (pair? (cdr is)) (pair? (cdr (cdr is))))
                               ;; `(define m init)` or `(define m T init)`: the file of `init`.
                               (binder (car (cdr is)) (loaded-file (last (cdr (cdr is))))))
                              ((and (pair? is) (string=? (atom-symbol (car is)) "module-parameters") (pair? (cdr is)))
                               (loop each spin ((ps (listof syn acyclic) (items-of (car (cdr is))))) links
                                 (if (null? ps) nil
                                     (let ((p (items-of (car ps))))
                                       (append (if (and (pair? p) (pair? (cdr p))) (binder (car p) (loaded-file (car (cdr p)))) nil)
                                               (each (cdr ps)))))))
                              (else nil))
                        (modules (cdr xs)))))))
             (file-of (subr spin (string links) string)
               (lambda (m ms) (cond ((null? ms) "")
                                    ((string=? (extract (car ms) #:name) m) (extract (car ms) #:file))
                                    (else (file-of m (cdr ms))))))
             (names (subr spin ((listof syn acyclic) string links) links)
               (lambda (xs f acc)
                 (if (null? xs) acc
                     (names (cdr xs) f
                            (tagcase (car xs)
                              (#:lst (is d a b xpn) (names (if (pair? is) (cdr is) nil) f acc))
                              (#:atom (d a b xpn)
                                (let ((n (atom-symbol (car xs))))
                                  (if (string=? n "") acc (cons (product (#:name n) (#:start a) (#:end b) (#:file f)) acc))))
                              (else y acc))))))
             (imports (subr spin ((listof syn acyclic) links links) links)
               (lambda (xs ms acc)
                 (if (null? xs) acc
                     (let ((is (items-of (car xs))))
                       (imports (cdr xs) ms
                                (if (and (pair? is) (member? (atom-symbol (car is)) (list "import" "import-with-syntax") string=?)
                                         (pair? (cdr is)))
                                    (let ((f (file-of (atom-symbol (car (cdr is))) ms)))
                                      (if (string=? f "") acc (names (cdr (cdr is)) f acc)))
                                    acc)))))))
      (let* ((ts (tops xs)) (ms (modules ts)))
        (append ms (imports ts ms nil))))))
