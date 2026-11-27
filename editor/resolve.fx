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
(hide (import m-base (type syn)))
(hide (import m-buffer (type binder binders reference references links)))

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
  (resolve-all (->* ((listof syn acyclic) binders references) references)
    (lambda (xs env acc) (if (null? xs) acc (resolve-all (cdr xs) env (resolve-syn (car xs) env acc)))))
  (resolve-syn (->* (syn binders references) references)
    (lambda (x env acc)
      (tagcase x
        (#:atom (d a b xpn)
          (let ((n (atom-symbol x)))
            (if (string=? n "")
                acc
                (tagcase (lookup n env)
                  (#:found bd (let-fields bd ((start #:start) (end #:end)) (cons (product (#:start a) (#:end b) (#:binder-start start) (#:binder-end end))
                                  acc)))
                  (#:none u (cons (product (#:start a) (#:end b) (#:binder-start -1) (#:binder-end -1)) acc))))))
        (#:dotted (items tail d a b xpn) (resolve-syn tail env (resolve-all items env acc)))
        (#:vec (items d a b xpn) acc)
        (#:lst (items d a b xpn)
          (let ((head (if (pair? items) (atom-symbol (car items)) ""))
                (rest (if (pair? items) (cdr items) nil)))
            (resolve-form head rest items env acc))))))
  ;; A list whose head is the symbol `head` ("" if it is not one).
  (resolve-form (->* (string (listof syn acyclic) (listof syn acyclic) binders references) references)
    (lambda (head rest items env acc)
      (cond
        ;; Quoted data refers to nothing.
        ((member? head (list "quote" "quasiquote") string=?) acc)
        ;; `(lambda (p …) body …)`, `(rlambda r (p …) body …)`: the
        ;; parameters' types in `env`, the body in it and the parameters.
        ((string=? head "lambda")
         (if (pair? rest)
             (let ((ps (items-of (car rest))))
               (let ((inner (params-binders ps env))) (resolve-all (cdr rest) inner (introduced inner env (resolve-param-types ps env acc)))))
             acc))
        ((string=? head "vlambda")
         (if (pair? rest) (let ((inner (param-binder (car rest) env))) (resolve-all (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(plambda ((t kind) …) body)`: type binders.
        ((string=? head "plambda")
         (if (pair? rest) (let ((inner (params-binders (items-of (car rest)) env))) (resolve-all (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(let ((x e) …) body …)`: each `e` outside; the body inside.
        ((string=? head "let")
         (if (pair? rest)
             (let ((bs (items-of (car rest))))
               (let ((inner (bindings-binders bs env))) (resolve-all (cdr rest) inner (introduced inner env (resolve-binding-values bs env acc)))))
             acc))
        ;; `(let* …)`: each binding sees those before it.
        ((string=? head "let*")
         (if (pair? rest)
             (loop go spin ((bs (listof syn acyclic) (items-of (car rest))) (env binders env) (acc references acc)) references
               (if (null? bs)
                   (resolve-all (cdr rest) env acc)
                   (let ((inner (bindings-binders (the syns-a (list (car bs))) env)))
                     (go (cdr bs) inner (introduced inner env (resolve-binding-values (the syns-a (list (car bs))) env acc))))))
             acc))
        ;; `(letrec ((x T e) …) body …)`: every name in scope everywhere.
        ((string=? head "letrec")
         (if (pair? rest)
             (let* ((bs (items-of (car rest))) (inner (bindings-binders bs env)))
               (resolve-all (cdr rest) inner (resolve-binding-values bs inner (introduced inner env acc))))
             acc))
        ;; `(letregion r body …)` and its kin: the region named.
        ((member? head (list "letregion" "letrena" "letreap" "letfreeze") string=?)
         (if (pair? rest) (let ((inner (param-binder (car rest) env))) (resolve-all (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(tagcase e (tag x body) (tag (x y) body) (else y body))`.
        ((string=? head "tagcase")
         (if (pair? rest)
             (loop arms spin ((as (listof syn acyclic) (cdr rest)) (acc references (resolve-syn (car rest) env acc))) references
               (if (null? as) acc
                   (let ((is (items-of (car as))))
                     (arms (cdr as)
                           (if (and (pair? is) (pair? (cdr is)))
                               (let ((names (tagcase (car (cdr is))
                                              (#:lst (ns d a b xpn) (params-binders ns env))
                                              (else y (binder-of (car (cdr is)) env)))))
                                 (resolve-all (cdr (cdr is)) names (introduced names env acc)))
                               acc)))))
             acc))
        ;; `(typecase e (shape x body) … (else x body))`.
        ((string=? head "typecase")
         (if (pair? rest)
             (loop arms spin ((as (listof syn acyclic) (cdr rest)) (acc references (resolve-syn (car rest) env acc))) references
               (if (null? as) acc
                   (let ((is (items-of (car as))))
                     (arms (cdr as)
                           (if (and (pair? is) (pair? (cdr is)))
                               (let ((inner (binder-of (car (cdr is)) env))) (resolve-all (cdr (cdr is)) inner (introduced inner env acc)))
                               acc)))))
             acc))
        ;; `(case key ((datum …) e …) … (else e …))`: the data are not uses.
        ((string=? head "case")
         (if (pair? rest)
             (loop clauses spin ((cs (listof syn acyclic) (cdr rest)) (acc references (resolve-syn (car rest) env acc))) references
               (if (null? cs) acc
                   (let ((is (items-of (car cs))))
                     (clauses (cdr cs) (if (pair? is) (resolve-all (cdr is) env acc) acc)))))
             acc))
        ;; `(product (label e) …)`: the labels are not uses.
        ((string=? head "product")
         (loop fields spin ((fs (listof syn acyclic) rest) (acc references acc)) references
           (if (null? fs) acc
               (let ((is (items-of (car fs))))
                 (fields (cdr fs) (if (pair? is) (resolve-all (cdr is) env acc) acc))))))
        ;; `(extract e label)`, `(sum tag e)`: the label and tag are not uses.
        ((string=? head "extract") (if (pair? rest) (resolve-syn (car rest) env acc) acc))
        ((string=? head "sum") (resolve-all (second rest) env acc))
        ;; `(define-frame-command (name (x T) …) (fr f) body)` (frame.fx's
        ;; macro), and `define-buffer-command` and `define-buffer-msg` of
        ;; `(b)` (buffer.fx's): the types outside; the body in the `x`s and
        ;; the frame's or buffer's names.
        ((member? head (list "define-frame-command" "define-buffer-command" "define-buffer-msg") string=?)
         (if (and (pair? rest) (pair? (cdr rest)))
             (let ((xs (let ((is (items-of (car rest)))) (if (pair? is) (cdr is) nil))))
               (let ((inner (params-binders (items-of (car (cdr rest))) (params-binders xs env))))
                 (resolve-all (cdr (cdr rest)) inner (introduced inner env (resolve-param-types xs env acc)))))
             acc))
        ;; `(frame-lambda (fr f) body)` (frame.fx's macro).
        ((string=? head "frame-lambda")
         (if (pair? rest) (let ((inner (params-binders (items-of (car rest)) env))) (resolve-all (cdr rest) inner (introduced inner env acc))) acc))
        ;; `(define-updater name (f …))` (kit/records.fx): field names, not uses.
        ((string=? head "define-updater") acc)
        ;; A definition: its name is a binder, not a use; the rest is walked.
        ((member? head (list "define" "define*" "define-type" "define-effect" "define-generative") string=?)
         (resolve-all (second rest) env acc))
        ((string=? head "define-datatype") acc)
        ((string=? head "define-rec")
         (loop go spin ((bs (listof syn acyclic) rest) (acc references acc)) references
           (if (null? bs) acc
               (go (cdr bs) (resolve-all (second (items-of (car bs))) env acc)))))
        ((string=? head "import") (if (pair? rest) (resolve-syn (car rest) env acc) acc))
        ;; A module: its items' names in scope in all its items.
        ((string=? head "module") (resolve-all rest (items-binders rest env) acc))
        ((string=? head "hide") (resolve-all rest env acc))
        ;; Anything else: each item, the head included.
        (else (resolve-all items env acc)))))
  ;; `((x e) …)`'s values, each `e` (the last item: `(x T e)` has a type).
  (resolve-binding-values (->* ((listof syn acyclic) binders references) references)
    (lambda (bs env acc)
      (if (null? bs) acc
          (resolve-binding-values (cdr bs) env (resolve-all (cdr (if (pair? (items-of (car bs))) (items-of (car bs)) (the syns-a (list (car bs)))))
                                                            env acc)))))
  ;; The types of parameters `((x T) …)`, in `env`.
  (resolve-param-types (->* ((listof syn acyclic) binders references) references)
    (lambda (ps env acc)
      (if (null? ps) acc
          (resolve-param-types (cdr ps) env
                               (let ((is (items-of (car ps))))
                                 (if (pair? is) (resolve-all (cdr is) env acc) acc))))))
  (bindings-binders (->* ((listof syn acyclic) binders) binders)
    (lambda (bs env) (if (null? bs) env (bindings-binders (cdr bs) (param-binder (car bs) env))))))

"The references of a text's top-level forms `xs`: each use of a name, and
its binder (-1 if not in the text). The text's definitions are in scope
everywhere in it."
(define* resolve-text (subr spin ((listof syn acyclic)) references)
  (lambda (xs)
    ;; In the text's order: a scope's binders are found after what it
    ;; reads first (a parameter's type), so sorted, by where each starts.
    (the references (list-sort (lambda ((a reference) (b reference)) (< (extract a #:start) (extract b #:start)))
                               (resolve-all xs (items-binders xs nil) nil)))))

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
