;;; ground.fx: alibi's grounder: a program as read (read.fx) made ground,
;;; its variables replaced by every symbol that could matter. ratso's
;;; ground.rs is the model, to a simpler plan (docs/alibi.md):
;;;
;;;   - Pools are expanded first: one in a head makes several rules, one in
;;;     a body several literals.
;;;   - A rule is instantiated by joining its body's positive literals with
;;;     the atoms derived so far, comparisons tested (and `X = term`
;;;     binding X) as soon as their variables are bound; aggregates and
;;;     conditional literals last.
;;;   - Predicates are taken a component of their dependency graph at a
;;;     time. A component's rules are instantiated in rounds until a round
;;;     derives no new atom: whole in the first, and after it from what the
;;;     round before derived ("Rounds", in `ground-part!`), as ratso does.
;;;     A literal with an argument that has a value finds its atoms by an
;;;     index (`index`).
;;;   - Because a rule is instantiated before all atoms are known, what
;;;     ranges over atoms (an aggregate's elements, a conditional literal's
;;;     instances, a choice's bounds) is a definition kept by a made-up
;;;     atom, to which later rounds add: never a list fixed in a rule.
;;;   - A positive body literal that is a fact is left out; `not a` is
;;;     kept whatever is known of `a` (ratso drops what it can tell).
;;;
;;; The ground program: rules over atoms (each a number; its symbol is
;;; kept), aggregates (each the definition of a made-up atom), what to
;;; minimize, and what to show. A body literal is 3 * atom + 0 (the atom),
;;; 1 (`not` it) or 2 (`not not` it). A made-up atom's name begins `#`.
;;;
;;; What is not taken: a condition in a disjunction, @-terms. (The
;;; comments here name statements as clingo does, `#show`, `#program`:
;;; alibi's notation for each is in read.fx.)
;;;
;;; State: the ground program, in region @al.

(module-parameters ((m-sym (load-moduleof "symbol.fx") #:unqualified)
                    (m-read (load-moduleof "read.fx") #:unqualified)))

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop do-each map-each)))

"A ground rule: its heads (none: a constraint; several, not a choice: a
disjunction), whether they are a choice, and its body."
(define-type grule (productof (#:heads ints) (#:choice bool) (#:body ints)))
(define-type grules (listof grule acyclic))
"One thing an aggregate ranges over: a tuple (a symbol) and the literals
under which it counts. A tuple counts once, when any of its conditions
holds; its weight is its first part."
(define-type gelem (productof (#:tuple int) (#:cond ints)))
(define-type gelems (listof gelem acyclic))
"AGGREGATE rel bound (a symbol)."
(define-type gguard (productof (#:rel string) (#:bound int)))
(define-type gguards (listof gguard acyclic))
"An aggregate: `head` (a made-up atom) is so exactly when the `fun`
(count, sum, sum+, min, max) of the elements meets every guard."
(define-type gagg (productof (#:head int) (#:fun string) (#:guards gguards) (#:elems gelems)))
"What costs: `weight` at priority `prio`, once for its tuple, when `cond` holds."
(define-type gmin (productof (#:prio int) (#:weight int) (#:tuple int) (#:cond ints)))
"A term shown when `cond` holds (`#show t : body.`)."
(define-type gshow (productof (#:sym int) (#:cond ints)))
"A signature (to show, or to project on): a name, how many arguments, and whether negated."
(define-type sig (productof (#:name string) (#:arity int) (#:neg bool)))

;; A variable's value: the variable by its number in its rule (`prepared`), and a symbol.
(hide (define-type binding (productof (#:v int) (#:s int))))
(hide (define-type env (listof binding acyclic)))
(hide (define-type envs (listof env acyclic)))
(hide (define-effect g-eff (maxeff spin stage (read @al) (write @al) (alloc @al))))
(hide (define-type ivec (arrayof int @al)))

;; The atoms: each one's symbol; whether it is a fact, is derived (so a positive literal can be it), is
;; external; its definition's number (-1: none); and each symbol's atom (-1: none).
(hide (define atom-count (ref int @al) (new 0)))
(hide (define atom-syms (ref ivec @al) (new (the ivec (make-array 1024 0)))))
(hide (define atom-facts (ref ivec @al) (new (the ivec (make-array 1024 0)))))
(hide (define atom-in (ref ivec @al) (new (the ivec (make-array 1024 0)))))
(hide (define atom-ext (ref ivec @al) (new (the ivec (make-array 1024 0)))))
;; The round (by its number, `serial`) in which each atom was last put among its predicate's `new`.
(hide (define atom-new (ref ivec @al) (new (the ivec (make-array 1024 0)))))
(hide (define serial (ref int @al) (new 1)))
(hide (define atom-def (ref ivec @al) (new (the ivec (make-array 1024 -1)))))
(hide (define atom-of (ref ivec @al) (new (the ivec (make-array 1024 -1)))))
(hide (define rules (ref grules @al) (new nil)))
;; The rules written, found by their numbers (heads, body, whether a choice): those that hash alike.
(hide (define rule-count (ref int @al) (new 0)))
(hide (define rule-table (ref (arrayof grules @al) @al) (new (the (arrayof grules @al) (make-array 4096 (the grules nil))))))
;; A definition, to which rounds add: an aggregate's (or `and`: a rule whose body is the elements'
;; literals; or `base`: only a place where an aggregate's elements are gathered).
(hide (define-type def (productof (#:head int) (#:fun string) (#:guards gguards) (#:elems (ref gelems @al)))))
(hide (define def-count (ref int @al) (new 0)))
(hide (define defs (ref (arrayof def @al) @al)
  (new (the (arrayof def @al)
            (make-array 256 (product (#:head 0) (#:fun "") (#:guards (the gguards nil)) (#:elems (the (ref gelems @al) (new (the gelems nil))))))))))
(hide (define minimize (ref (listof gmin acyclic) @al) (new nil)))
(hide (define shows (ref (listof gshow acyclic) @al) (new nil)))
;; Each predicate's atoms derived so far (its key: name/arity, `-` before it if negated), and whether that
;; is all of them (its rules, and those of what they need, have been instantiated to the end).
;; `ixs`: its indexes (each by its number among `indexes`). `new`: those derived, or found to be facts, in
;; the round that is running; `delta`: those of the round before it (while the predicate's component is
;; being instantiated: "rounds", in `ground-part!`).
(hide (define-type domain (productof (#:key string) (#:id symbol) (#:atoms (ref ints @al)) (#:done (ref bool @al)) (#:ixs (ref ints @al))
                                        (#:new (ref ints @al)) (#:delta (ref ints @al)))))
;; The predicates, each by a number: found by its key as a symbol (the same key is the same symbol, so
;; that two are compared by what they are, not letter by letter; FX-26's table by identity, `eqtable`, is
;; of things that are made, a pair or a ref, and a symbol is not one). `pred-buckets`: the numbers of those
;; whose symbols hash alike. A rule's atoms are given their predicates' numbers when it is read
;; (`prepared`), and code its predicates' when it starts: neither asks by key at each atom.
(hide (define pred-count (ref int @al) (new 0)))
(hide (define preds (ref (arrayof (listof domain acyclic) @al) @al)
  (new (the (arrayof (listof domain acyclic) @al) (make-array 64 (the (listof domain acyclic) nil))))))
(hide (define pred-buckets (ref (arrayof ints @al) @al) (new (the (arrayof ints @al) (make-array 256 (the ints nil))))))
;; An index of a predicate's atoms by some of their arguments (`mask`: bit i for argument i), so that a
;; literal some of whose arguments have values is tried with the atoms that could match, not with all.
;; `b`: the atoms, each in the list of those whose arguments there hash alike. So a list may hold atoms of
;; other arguments too (who reads one matches each atom as it would any); and each list is in the order of
;; the predicate's own, so that what is found comes in the order it would without the index. `n`: how many.
;; An index may be by a number worked out from the arguments instead (`expr`, in a list of one: sums,
;; differences and products of numbers and of the variables that are the arguments `vars`; then `mask` is
;; -1): for a literal joined to what is before it by `expr = something known` ("same diagonal": R1-C1 =
;; R2-C2). An atom for which it has no value (an argument is not a number) is not in it.
(hide (define-type index (productof (#:mask int) (#:n (ref int @al)) (#:b (ref (arrayof ints @al) @al)) (#:vars nodes) (#:expr nodes))))
(hide (define index-count (ref int @al) (new 0)))
(hide (define indexes (ref (arrayof index @al) @al)
  (new (the (arrayof index @al)
            (make-array 64 (product (#:mask 0) (#:n (the (ref int @al) (new 0)))
                                    (#:b (the (ref (arrayof ints @al) @al) (new (the (arrayof ints @al) (make-array 1 (the ints nil))))))
                                    (#:vars (the nodes nil)) (#:expr (the nodes nil))))))))
;; What has been written so far (rules, elements, ...), each by a string: each is written once.
(hide (define seen (ref (arrayof strings @al) @al) (new (the (arrayof strings @al) (make-array 16384 (the strings nil))))))
(hide (define-type const (productof (#:name string) (#:value int))))
(hide (define consts (ref (listof const acyclic) @al) (new nil)))
(hide (define shown (ref (listof sig acyclic) @al) (new nil)))
(hide (define projected (ref (listof sig acyclic) @al) (new nil)))
(hide (define show-given (ref bool @al) (new #f)))
;; What went wrong (the first thing), and whether an atom was derived in this round.
(hide (define trouble (ref string @al) (new "")))
(hide (define changed (ref bool @al) (new #f)))
;; Rules made on the way (each a head and its body), and how many things have been made up.
(hide (define extra-rules (ref (listof nodes acyclic) @al) (new nil)))
(hide (define aux-count (ref int @al) (new 0)))
;; Whether the statements of the whole program (constants, what is shown) have been taken.
(hide (define globals-done (ref bool @al) (new #f)))
;; Whether rules' bodies are made FX-26 code (`body-code`): 0 never (all are done by `join`), 1 when a rule
;; is about to be much work, 2 always.
(hide (define compiling (ref int @al) (new 1)))

(hide (define* fail! (subr g-eff (string) unit) (lambda (why) (if (string=? (get trouble) "") (set trouble why) #u))))
(hide (define* next-site! (subr g-eff () int) (lambda () (let ((n (get aux-count))) (begin (set aux-count (+ n 1)) n)))))

(hide (define* widen (subr g-eff (ivec int int) ivec)
  (lambda (a m fill)
    (let ((b (the ivec (make-array m fill))))
      (loop go g-eff ((i int 0)) ivec
        (if (>= i (array-length a)) b (begin (array-set! b i (array-ref a i)) (go (+ i 1)))))))))

(hide (define* ints-text (subr spin (ints) string)
  (lambda (l) (apply string-append (loop go spin ((l ints l)) strings (if (null? l) nil (cons (int->string (car l)) (cons "," (go (cdr l))))))))))

;; Whether `key` is new (it is not, from now).
(hide (define* fresh? (subr g-eff (string) bool)
  (lambda (key)
    (let ((h (remainder (let ((v (string-hash key))) (if (< v 0) (- 0 v) v)) 16384)))
      (if (loop in g-eff ((l strings (array-ref (get seen) h))) bool (cond ((null? l) #f) ((string=? (car l) key) #t) (else (in (cdr l)))))
          #f
          (begin (array-set! (get seen) h (cons key (array-ref (get seen) h))) #t))))))

"Everything forgotten: as before any program was made ground. (Symbols are kept: they are symbol.fx's.)"
(define* reset-ground! (subr g-eff () unit)
  (lambda ()
    (begin
      (set atom-count 0)
      (set atom-syms (the ivec (make-array 1024 0))) (set atom-facts (the ivec (make-array 1024 0)))
      (set atom-in (the ivec (make-array 1024 0))) (set atom-ext (the ivec (make-array 1024 0)))
      (set atom-new (the ivec (make-array 1024 0))) (set serial 1)
      (set atom-def (the ivec (make-array 1024 -1))) (set atom-of (the ivec (make-array 1024 -1)))
      (set rules nil) (set rule-count 0) (set rule-table (the (arrayof grules @al) (make-array 4096 (the grules nil)))) (set def-count 0) (set minimize nil) (set shows nil) (set pred-count 0) (set pred-buckets (the (arrayof ints @al) (make-array 256 (the ints nil)))) (set index-count 0) (set special-count 0) (set cond-stack nil)
      (set seen (the (arrayof strings @al) (make-array 16384 (the strings nil))))
      (set consts nil) (set shown nil) (set projected nil) (set show-given #f) (set trouble "")
      (set extra-rules nil) (set aux-count 0) (set globals-done #f))))
"When rules' bodies are compiled: 0 never, 1 when a rule is about to be much work (so it is, unless this
says otherwise), 2 always. (A program made ground many times, as incremental mode does, would pay for the
compiling each time.)"
(define* ground-compile! (subr (write @al) (int) unit) (lambda (when) (set compiling when)))
"A constant's value (a symbol), as `#const` or the command line gave it; -1 if none did."
(define* ground-const (subr (maxeff spin (read @al)) (string) int)
  (lambda (name)
    (loop find (maxeff spin (read @al)) ((l (listof const acyclic) (get consts))) int
      (cond ((null? l) -1) ((string=? (extract (car l) #:name) name) (extract (car l) #:value)) (else (find (cdr l)))))))

"How many atoms there are; an atom's symbol; whether it is a fact, is
external (`#external`); and a symbol's atom (-1: none)."
(define* ground-atoms (subr (read @al) () int) (lambda () (get atom-count)))
(define* atom-symbol (subr (read @al) (int) int) (lambda (a) (array-ref (get atom-syms) a)))
(define* atom-fact? (subr (read @al) (int) bool) (lambda (a) (= (array-ref (get atom-facts) a) 1)))
(define* atom-external? (subr (read @al) (int) bool) (lambda (a) (= (array-ref (get atom-ext) a) 1)))
"Atom `a` is external no more (it is so only if a rule says so)."
(define* ground-release-external! (subr (maxeff (read @al) (write @al)) (int) unit) (lambda (a) (array-set! (get atom-ext) a 0)))
(define* atom-of-symbol (subr (read @al) (int) int)
  (lambda (s) (if (>= s (array-length (get atom-of))) -1 (array-ref (get atom-of) s))))
"The ground rules, in the order they were made."
(define* ground-rules (subr (maxeff spin (read @al)) () grules) (lambda () (reverse (get rules))))
"The aggregates."
(define* ground-aggs (subr (maxeff spin (read @al)) () (listof gagg acyclic))
  (lambda ()
    (loop go (maxeff spin (read @al)) ((i int (- (get def-count) 1)) (acc (listof gagg acyclic) nil)) (listof gagg acyclic)
      (if (< i 0) acc
          (let ((d (array-ref (get defs) i)))
            (go (- i 1)
                (if (or (string=? (extract d #:fun) "and") (string=? (extract d #:fun) "base")) acc
                    (cons (product (#:head (extract d #:head)) (#:fun (extract d #:fun)) (#:guards (extract d #:guards)) (#:elems (reverse (get (extract d #:elems)))))
                          acc))))))))
"What is to be minimized, and the terms to show."
(define* ground-minimize (subr (maxeff spin (read @al)) () (listof gmin acyclic)) (lambda () (reverse (get minimize))))
(define* ground-shows (subr (maxeff spin (read @al)) () (listof gshow acyclic)) (lambda () (reverse (get shows))))
"What is to be shown: whether any `#show` was given, and the signatures;
and the signatures of `#project`."
(define* show-given? (subr (read @al) () bool) (lambda () (get show-given)))
(define* shown-sigs (subr (read @al) () (listof sig acyclic)) (lambda () (get shown)))
(define* project-sigs (subr (read @al) () (listof sig acyclic)) (lambda () (get projected)))
"What went wrong in grounding (\"\": nothing)."
(define* ground-trouble (subr (read @al) () string) (lambda () (get trouble)))

;; The atom of symbol `s`: found, or made.
(hide (define* atom! (subr g-eff (int) int)
  (lambda (s)
    (begin
      (if (>= s (array-length (get atom-of))) (set atom-of (widen (get atom-of) (* 2 (max s 1024)) -1)) #u)
      (let ((a (array-ref (get atom-of) s)))
        (if (>= a 0) a
            (let ((id (get atom-count)))
              (begin
                (if (>= id (array-length (get atom-syms)))
                    (begin (set atom-syms (widen (get atom-syms) (* 2 id) 0)) (set atom-facts (widen (get atom-facts) (* 2 id) 0))
                           (set atom-in (widen (get atom-in) (* 2 id) 0)) (set atom-ext (widen (get atom-ext) (* 2 id) 0))
                           (set atom-new (widen (get atom-new) (* 2 id) 0))
                           (set atom-def (widen (get atom-def) (* 2 id) -1)))
                    #u)
                (array-set! (get atom-syms) id s) (array-set! (get atom-of) s id) (set atom-count (+ id 1))
                id))))))))
(hide (define* atom-known (subr (read @al) (int) int)
  (lambda (s) (if (>= s (array-length (get atom-of))) -1 (array-ref (get atom-of) s)))))

(hide (define* key-of (subr (maxeff spin (read @al)) (int) string)
  (lambda (s) (string-append (if (sym-neg? s) "-" "") (sym-name s) "/" (int->string (length (sym-args s)))))))
;; The number of the predicate of `key`: found, or made.
(hide (define* pred! (subr g-eff (string) int)
  (lambda (key)
    (let* ((id (string->symbol key))
           (h (remainder (let ((v (symbol-name-hash id))) (if (< v 0) (- 0 v) v)) 256))
           (found (loop go g-eff ((l ints (array-ref (get pred-buckets) h))) int
                    (cond ((null? l) -1)
                          ((symbol=? (extract (car (array-ref (get preds) (car l))) #:id) id) (car l))
                          (else (go (cdr l)))))))
      (if (>= found 0) found
          (let ((n (get pred-count))
                (d (product (#:key key) (#:id id) (#:atoms (the (ref ints @al) (new (the ints nil)))) (#:done (the (ref bool @al) (new #f))) (#:ixs (the (ref ints @al) (new (the ints nil))))
                            (#:new (the (ref ints @al) (new (the ints nil)))) (#:delta (the (ref ints @al) (new (the ints nil)))))))
            (begin
              (if (>= n (array-length (get preds)))
                  (let ((b (the (arrayof (listof domain acyclic) @al) (make-array (* 2 n) (the (listof domain acyclic) nil)))))
                    (begin (loop go g-eff ((j int 0)) unit (if (>= j n) #u (begin (array-set! b j (array-ref (get preds) j)) (go (+ j 1)))))
                           (set preds b)))
                  #u)
              (array-set! (get preds) n (list d))
              (array-set! (get pred-buckets) h (cons n (array-ref (get pred-buckets) h)))
              (set pred-count (+ n 1))
              n)))))))
(hide (define* pred-at (subr (read @al) (int) domain) (lambda (n) (car (array-ref (get preds) n)))))
(hide (define* domain-rec (subr g-eff (string) domain) (lambda (key) (pred-at (pred! key)))))
(hide (define* domain-of (subr g-eff (string) (ref ints @al)) (lambda (key) (extract (domain-rec key) #:atoms))))
;; Whether the predicate of this key is finished: every atom of it that can be so is derived.
(hide (define* pred-done? (subr g-eff (string) bool) (lambda (key) (get (extract (domain-rec key) #:done)))))

;; Two hashes made one (of the arguments an index is by, the first first).
(hide (define* mix (subr pure (int int) int) (lambda (h s) (remainder (+ (+ (* h 31) s) 1) 1000003))))
;; The hash of a number an index is by.
(hide (define* number-hash (subr pure (int) int) (lambda (v) (mix 0 (remainder (if (< v 0) (- 0 v) v) 1000003)))))
;; The number expression `t` is, with the variables that are the arguments `vars` given the symbols `args`
;; (in a list of one; none, if one of them is not a number).
(hide (define* expr-value (subr (maxeff spin (read @al)) (node nodes ints) ints)
  (lambda (t vars args)
    (let ((c (extract t #:c)))
      (cond ((= c 1) (list (extract t #:n)))
            ((= c 5)
             (loop find (maxeff spin (read @al)) ((v nodes vars) (a ints args)) ints
               (cond ((or (null? v) (null? a)) nil)
                     ((and (= (extract (car v) #:c) 5) (= (extract (car v) #:n) (extract t #:n)))
                      (if (sym-num? (car a)) (list (sym-num-value (car a))) nil))
                     (else (find (cdr v) (cdr a))))))
            ((= c 9)
             (let ((x (expr-value (part t 0) vars args)) (y (expr-value (part t 1) vars args)) (op (extract t #:n)))
               (cond ((or (null? x) (null? y)) nil)
                     ((= op 1) (list (+ (car x) (car y))))
                     ((= op 2) (list (- (car x) (car y))))
                     ((= op 3) (list (* (car x) (car y))))
                     (else nil))))
            (else nil))))))
(hide (define* index-put! (subr g-eff (index int) unit)
  (lambda (x a)
    (let* ((b (get (extract x #:b)))
           (h (if (null? (extract x #:expr))
                  (loop go (maxeff spin (read @al)) ((as ints (sym-args (atom-symbol a))) (m int (extract x #:mask)) (h int 0)) int
                    (if (or (null? as) (= m 0)) h (go (cdr as) (quotient m 2) (if (= (remainder m 2) 1) (mix h (car as)) h))))
                  (let ((v (expr-value (car (extract x #:expr)) (extract x #:vars) (sym-args (atom-symbol a)))))
                    (if (null? v) -1 (number-hash (car v)))))))
      (if (< h 0) #u
          (let ((i (remainder h (array-length b)))) (array-set! b i (cons a (array-ref b i)))))))))
;; Index `x` made of `atoms` (a predicate's: the last derived first).
(hide (define* index-fill! (subr g-eff (index ints) unit)
  (lambda (x atoms)
    (let ((n (length atoms)))
      (begin
        (set (extract x #:b) (the (arrayof ints @al) (make-array (max 64 (* 2 n)) (the ints nil))))
        (set (extract x #:n) n)
        (do-each g-eff (l ints (reverse atoms)) (index-put! x (car l))))))))
;; The index of predicate `dr` by the arguments of `mask`: its number; made if there is none. (`mask` -1:
;; the one by `expr` of `vars`.)
;; Whether two expressions (or lists of arguments) are the same: the same numbers, variables (by their
;; numbers in their rules) and operations in the same places. Two rules that number their variables
;; alike so share an index; two that do not have one each, of the same atoms.
(hide (define* same-expr? (subr spin (nodes nodes) bool)
  (lambda (x y)
    (cond ((null? x) (null? y))
          ((null? y) #f)
          ((and (= (extract (car x) #:c) (extract (car y) #:c)) (= (extract (car x) #:n) (extract (car y) #:n))
                (same-expr? (extract (car x) #:kids) (extract (car y) #:kids)))
           (same-expr? (cdr x) (cdr y)))
          (else #f)))))
(hide (define* index-of! (subr g-eff (domain int nodes nodes) int)
  (lambda (dr mask vars expr)
    (let ((unused 0))
      (loop find g-eff ((l ints (get (extract dr #:ixs)))) int
        (cond ((null? l)
               (let ((n (get index-count))
                     (x (product (#:mask mask) (#:n (the (ref int @al) (new 0)))
                                 (#:b (the (ref (arrayof ints @al) @al) (new (the (arrayof ints @al) (make-array 1 (the ints nil))))))
                                 (#:vars vars) (#:expr expr))))
                 (begin
                   (if (>= n (array-length (get indexes)))
                       (let ((b (the (arrayof index @al) (make-array (* 2 n) x))))
                         (begin (loop go g-eff ((j int 0)) unit (if (>= j n) #u (begin (array-set! b j (array-ref (get indexes) j)) (go (+ j 1)))))
                                (set indexes b)))
                       #u)
                   (index-fill! x (get (extract dr #:atoms)))
                   (array-set! (get indexes) n x) (set index-count (+ n 1))
                   (set (extract dr #:ixs) (cons n (get (extract dr #:ixs))))
                   n)))
              ((and (= (extract (array-ref (get indexes) (car l)) #:mask) mask)
                    (or (>= mask 0)
                        (and (same-expr? (extract (array-ref (get indexes) (car l)) #:expr) expr)
                             (same-expr? (extract (array-ref (get indexes) (car l)) #:vars) vars))))
               (car l))
              (else (find (cdr l)))))))))
(hide (define* index-for (subr g-eff (domain int) int) (lambda (dr mask) (index-of! dr mask nil nil))))
;; The index of predicate `dr` by the number `expr` is of the arguments `vars`: its number; made if there is none.
(hide (define* index-by-expr! (subr g-eff (domain nodes node) int) (lambda (dr vars expr) (index-of! dr -1 vars (list expr)))))
;; Of index `ix`, the atoms whose arguments hash to `h` (and maybe others).
(hide (define* index-at (subr (read @al) (int int) ints)
  (lambda (ix h) (let ((b (get (extract (array-ref (get indexes) ix) #:b)))) (array-ref b (remainder h (array-length b)))))))

;; Symbol `s` derived: its atom, put among its predicate's if it is new (and then something has changed).
(hide (define* derive-in! (subr g-eff (int (listof domain acyclic)) int)
  (lambda (s known)
    (let ((a (atom! s)))
      (begin
        (if (= (array-ref (get atom-in) a) 1) #u
            (let* ((dr (if (null? known) (domain-rec (key-of s)) (car known))) (d (extract dr #:atoms)))
              (begin (array-set! (get atom-in) a 1) (set d (cons a (get d))) (set changed #t)
                     (set (extract dr #:new) (cons a (get (extract dr #:new)))) (array-set! (get atom-new) a (get serial))
                     (loop each g-eff ((l ints (get (extract dr #:ixs)))) unit
                       (if (null? l) #u
                           (let* ((x (array-ref (get indexes) (car l))) (n (+ (get (extract x #:n)) 1)))
                             (begin
                               ;; (one list for each atom or so: all of it made again, larger, when not)
                               (if (> n (array-length (get (extract x #:b)))) (index-fill! x (get d)) (begin (index-put! x a) (set (extract x #:n) n)))
                               (each (cdr l)))))))))
        a)))))

(hide (define* derive! (subr g-eff (int) int) (lambda (s) (derive-in! s nil))))

;; A rule written, if it has not been. Its body is put in one order (the literals' numbers'), whatever
;; order its literals were found in: a rule is found in more than one (a later round begins from another
;; literal), and is to be known as the same.
(hide (define* emit! (subr g-eff (ints bool ints) unit)
  (lambda (heads choice body0)
    (let ((body (loop sort spin ((l ints body0) (acc ints nil)) ints
                  (if (null? l) acc
                      (sort (cdr l)
                            (loop put spin ((a ints acc)) ints
                              (cond ((null? a) (list (car l))) ((<= (car l) (car a)) (cons (car l) a)) (else (cons (car a) (put (cdr a)))))))))))
      (if (let* ((hash (lambda ((hs ints) (b ints) (c bool))
                         (loop go spin ((l ints b) (h int (loop go spin ((l ints hs) (h int (if c 7 3))) int (if (null? l) h (go (cdr l) (remainder (+ (* h 31) (+ (car l) 1)) 1000003)))))) int
                           (if (null? l) h (go (cdr l) (remainder (+ (* h 37) (+ (car l) 1)) 1000003))))))
                 (same? (lambda ((x ints) (y ints))
                          (loop go spin ((x ints x) (y ints y)) bool
                            (cond ((null? x) (null? y)) ((null? y) #f) ((= (car x) (car y)) (go (cdr x) (cdr y))) (else #f)))))
                 (t (get rule-table))
                 (i (remainder (hash heads body choice) (array-length t))))
            ;; whether it is new (it is not, from now)
            (if (loop in spin ((l grules (array-ref t i))) bool
                  (cond ((null? l) #f)
                        ((and (if choice (extract (car l) #:choice) (not (extract (car l) #:choice)))
                              (same? (extract (car l) #:heads) heads) (same? (extract (car l) #:body) body))
                         #t)
                        (else (in (cdr l)))))
                #f
                (let ((r (product (#:heads heads) (#:choice choice) (#:body body))))
                  (begin
                    (set rule-count (+ (get rule-count) 1))
                    (if (> (get rule-count) (* 2 (array-length t)))
                        (let ((nt (the (arrayof grules @al) (make-array (* 4 (array-length t)) (the grules nil)))))
                          (begin
                            (loop each g-eff ((l grules (cons r (get rules)))) unit
                              (if (null? l) #u
                                  (let ((k (remainder (hash (extract (car l) #:heads) (extract (car l) #:body) (extract (car l) #:choice)) (array-length nt))))
                                    (begin (array-set! nt k (cons (car l) (array-ref nt k))) (each (cdr l))))))
                            (set rule-table nt)))
                        (array-set! t i (cons r (array-ref t i))))
                    #t))))
          (begin
            (set rules (cons (product (#:heads heads) (#:choice choice) (#:body body)) (get rules)))
            ;; A rule of one head and no body, not a choice: a fact. That an atom derived before is now
            ;; a fact is news for the next round, as a new atom is: rules with it are written without it.
            (if (and (not choice) (null? body) (pair? heads) (null? (cdr heads)))
                (let ((h (car heads)))
                  (begin
                    (if (and (= (array-ref (get atom-facts) h) 0) (= (array-ref (get atom-in) h) 1) (not (= (array-ref (get atom-new) h) (get serial))))
                        (let ((dr (domain-rec (key-of (atom-symbol h)))))
                          (begin (set (extract dr #:new) (cons h (get (extract dr #:new)))) (array-set! (get atom-new) h (get serial)) (set changed #t)))
                        #u)
                    (array-set! (get atom-facts) h 1)))
                #u))
          #u)))))

;; The definition kept by atom `head`: found, or made (of this function and these guards). Its number.
;; `like`: the number of a definition whose elements it is to share (-1: its own).
(hide (define* def-like! (subr g-eff (int string gguards int) int)
  (lambda (head fun guards like)
    (let ((i (array-ref (get atom-def) head)))
      (if (>= i 0) i
          (let ((n (get def-count)))
            (begin
              (if (>= n (array-length (get defs)))
                  (let ((b (the (arrayof def @al) (make-array (* 2 n) (array-ref (get defs) 0)))))
                    (begin (loop go g-eff ((j int 0)) unit (if (>= j n) #u (begin (array-set! b j (array-ref (get defs) j)) (go (+ j 1)))))
                           (set defs b)))
                  #u)
              (array-set! (get defs) n (product (#:head head) (#:fun fun) (#:guards guards)
                                                (#:elems (if (< like 0) (the (ref gelems @al) (new (the gelems nil))) (extract (array-ref (get defs) like) #:elems)))))
              (array-set! (get atom-def) head n) (set def-count (+ n 1))
              n)))))))
(hide (define* def! (subr g-eff (int string gguards) int) (lambda (head fun guards) (def-like! head fun guards -1))))
;; An element added to definition `d`, if it is not there.
(hide (define* def-add! (subr g-eff (int int ints) unit)
  (lambda (d tuple cond)
    (if (fresh? (string-append "E" (int->string d) ":" (int->string tuple) ":" (ints-text cond)))
        (let ((r (extract (array-ref (get defs) d) #:elems))) (set r (cons (product (#:tuple tuple) (#:cond cond)) (get r))))
        #u))))

;;; ------------------------------------------------------------ terms

(hide (define* lookup (subr spin (env int) int)
  (lambda (e v) (cond ((null? e) -1) ((= (extract (car e) #:v) v) (extract (car e) #:s)) (else (lookup (cdr e) v))))))
;; The numbers of the operations and the comparisons (kept in a `bin` node, a `link` node, by `prepared`).
(hide (define* op-code (subr pure (string) int)
  (lambda (op) (cond ((string=? op "+") 1) ((string=? op "-") 2) ((string=? op "*") 3) ((string=? op "/") 4) ((string=? op "\\") 5)
                     ((string=? op "**") 6) ((string=? op "&") 7) ((string=? op "?") 8) ((string=? op "^") 9) (else 10)))))
(hide (define* rel-code (subr pure (string) int)
  (lambda (r) (cond ((string=? r "=") 1) ((string=? r "!=") 2) ((string=? r "<") 3) ((string=? r "<=") 4) ((string=? r ">") 5) (else 6)))))
;; A link's comparison, as a number.
(hide (define* link-code (subr pure (node) int)
  (lambda (l) (if (= (extract l #:n) 0) (rel-code (extract l #:s)) (extract l #:n)))))

;; Every way of taking one from each list, in order.
(hide (define* cross (subr spin ((listof ints acyclic)) (listof ints acyclic))
  (lambda (lists)
    (if (null? lists) (list (the ints nil))
        (let ((rest (cross (cdr lists))))
          (loop each spin ((l ints (car lists))) (listof ints acyclic)
            (if (null? l) nil
                (append (map-each spin (r (listof ints acyclic) rest) (listof ints acyclic) (cons (car l) (car r)))
                        (each (cdr l))))))))))

(hide (define* power (subr spin (int int) int) (lambda (a b) (if (<= b 0) 1 (* a (power a (- b 1)))))))
;; a op b on numbers: none if it has no value (a division by nothing, a negative power).
(hide (define* arith (subr spin (int int int) ints)
  (lambda (op a b)
    (cond ((= op 1) (list (+ a b)))
          ((= op 2) (list (- a b)))
          ((= op 3) (list (* a b)))
          ;; As C divides: towards nothing; the remainder has the dividend's sign.
          ((= op 4) (if (= b 0) nil (list (quotient a b))))
          ((= op 5) (if (= b 0) nil (list (remainder a b))))
          ((= op 6) (if (< b 0) nil (list (power a b))))
          ((= op 7) (list (bitwise-and a b)))
          ((= op 8) (list (bitwise-ior a b)))
          ((= op 9) (list (bitwise-xor a b)))
          (else nil)))))

"The symbols term `t` is, with variables as `e` has them: several for an
interval or a pool, none if it has no value (and `unbound` is set if that
is because a variable has none)."
(hide (define* values (subr g-eff (node env) ints)
  (lambda (t e)
    (let ((k (extract t #:k)) (c (extract t #:c)))
      (cond ((= c 1) (list (sym-num (extract t #:n))))
            ;; (a constant's value, put where its name was: `with-constants`)
            ((= c 13) (list (extract t #:n)))
            ((= c 2) (list (sym-str (extract t #:s))))
            ((= c 3) (list (sym-inf)))
            ((= c 4) (list (sym-sup)))
            ((= c 5) (let ((s (lookup e (extract t #:n)))) (if (< s 0) nil (list s))))
            ((= c 6) nil)
            ((or (= c 7) (= c 8))
             (let ((name (if (= c 8) "" (extract t #:s))))
               (if (and (null? (extract t #:kids)) (= c 7))
                   ;; A name: a constant's value, if one was given it. (So `(const n 8)` makes `#:n` 8 as well as
                   ;; the bare `n`: ratso's meaning, where a constant is a name given a value, in whatever file,
                   ;; or on the command line, and a name given none is itself.)
                   (loop find g-eff ((l (listof const acyclic) (get consts))) ints
                     (cond ((null? l) (list (sym-id name #f))) ((string=? (extract (car l) #:name) name) (list (extract (car l) #:value))) (else (find (cdr l)))))
                   (let ((args (cross (map-each g-eff (l nodes (extract t #:kids)) (listof ints acyclic) (values (car l) e)))))
                     (map-each g-eff (l (listof ints acyclic) args) ints (sym-fun name (car l) #f))))))
            ((= c 9)
             (let ((ls (values (part t 0) e)) (rs (values (part t 1) e)) (op (if (= (extract t #:n) 0) (op-code (extract t #:s)) (extract t #:n))))
               (loop each g-eff ((l ints ls)) ints
                 (if (null? l) nil
                     (append (loop zip g-eff ((r ints rs)) ints
                               (cond ((null? r) nil)
                                     ((and (sym-num? (car l)) (sym-num? (car r)))
                                      (let ((v (arith op (sym-num-value (car l)) (sym-num-value (car r)))))
                                        (if (null? v) (zip (cdr r)) (cons (sym-num (car v)) (zip (cdr r))))))
                                     (else (zip (cdr r)))))
                             (each (cdr l)))))))
            ((= c 10)
             (let ((op (extract t #:s)))
               (loop each g-eff ((l ints (values (part t 0) e))) ints
                 (if (null? l) nil
                     (let ((s (car l)))
                       (cond ((string=? op "-") (let ((f (sym-flip s))) (if (< f 0) (each (cdr l)) (cons f (each (cdr l))))))
                             ((not (sym-num? s)) (each (cdr l)))
                             ((string=? op "~") (cons (sym-num (bitwise-not (sym-num-value s))) (each (cdr l))))
                             (else (cons (sym-num (let ((v (sym-num-value s))) (if (< v 0) (- 0 v) v))) (each (cdr l))))))))))
            ((= c 11)
             (let ((ls (values (part t 0) e)) (rs (values (part t 1) e)))
               (loop each g-eff ((l ints ls)) ints
                 (if (null? l) nil
                     (append (loop zip g-eff ((r ints rs)) ints
                               (cond ((null? r) nil)
                                     ((and (sym-num? (car l)) (sym-num? (car r)))
                                      (append (loop up g-eff ((i int (sym-num-value (car l)))) ints (if (> i (sym-num-value (car r))) nil (cons (sym-num i) (up (+ i 1)))))
                                              (zip (cdr r))))
                                     (else (zip (cdr r)))))
                             (each (cdr l)))))))
            ((= c 12) (loop each g-eff ((l nodes (extract t #:kids))) ints (if (null? l) nil (append (values (car l) e) (each (cdr l))))))
            (else (begin (fail! (string-append "a term of kind `" k "` is not taken yet")) nil)))))))

;; Whether every variable of `t` has a value in `e`.
(hide (define* bound? (subr spin (node env) bool)
  (lambda (t e)
    (let ((k (extract t #:k)) (c (extract t #:c)))
      (cond ((= c 5) (>= (lookup e (extract t #:n)) 0))
            ((= c 6) #f)
            (else (loop all spin ((l nodes (extract t #:kids))) bool (cond ((null? l) #t) ((bound? (car l) e) (all (cdr l))) (else #f)))))))))

"Term `t` matched with symbol `s`: `e` with the variables of `t` given
values so that it is `s` (in a list of one), or no way (an empty list)."
(hide (define* matched (subr g-eff (node int env) envs)
  (lambda (t s e)
    (let ((k (extract t #:k)) (c (extract t #:c)))
      (cond ((= c 5)
             (let ((v (lookup e (extract t #:n))))
               (cond ((< v 0) (list (cons (product (#:v (extract t #:n)) (#:s s)) e))) ((= v s) (list e)) (else nil))))
            ((= c 6) (list e))
            ((and (or (= c 7) (= c 8)) (pair? (extract t #:kids)))
             (let ((name (if (= c 8) "" (extract t #:s))))
               (if (and (= (sym-tag s) tag-fun) (string=? (sym-name s) name) (not (sym-neg? s)) (= (length (sym-args s)) (length (extract t #:kids))))
                   (loop each g-eff ((ps nodes (extract t #:kids)) (as ints (sym-args s)) (e env e)) envs
                     (if (null? ps) (list e)
                         (let ((m (matched (car ps) (car as) e))) (if (null? m) nil (each (cdr ps) (cdr as) (car m))))))
                   nil)))
            ;; -X is s where X is s with its sign flipped.
            ((and (= c 10) (string=? (extract t #:s) "-") (not (bound? t e)))
             (let ((f (sym-flip s))) (if (< f 0) nil (matched (part t 0) f e))))
            ;; X+c, c+X, X-c and c-X are a number where X is one that makes it so.
            ((and (= c 9) (not (bound? t e)) (sym-num? s)
                  (or (string=? (extract t #:s) "+") (string=? (extract t #:s) "-"))
                  (or (bound? (part t 0) e) (bound? (part t 1) e)))
             (let* ((left-known (bound? (part t 0) e))
                    (c (values (if left-known (part t 0) (part t 1)) e))
                    (plus (string=? (extract t #:s) "+")))
               (if (or (null? c) (not (sym-num? (car c)))) nil
                   (let ((n (sym-num-value s)) (cv (sym-num-value (car c))))
                     (matched (if left-known (part t 1) (part t 0))
                              (sym-num (cond (plus (- n cv)) (left-known (- cv n)) (else (+ n cv))))
                              e)))))
            (else
             ;; Anything else must have its value already: s is one of what it is.
             (let ((vs (values t e)))
               (if (loop in spin ((l ints vs)) bool (cond ((null? l) #f) ((= (car l) s) #t) (else (in (cdr l))))) (list e) nil))))))))

;; Whether `t` can be matched with a symbol under `e`: its variables that have no value can be given one.
(hide (define* matchable? (subr spin (node env) bool)
  (lambda (t e)
    (let ((k (extract t #:k)) (c (extract t #:c)))
      (cond ((or (= c 5) (= c 6)) #t)
            ((bound? t e) #t)
            ((or (= c 7) (= c 8))
             (loop all spin ((l nodes (extract t #:kids))) bool (cond ((null? l) #t) ((matchable? (car l) e) (all (cdr l))) (else #f))))
            ((and (= c 10) (string=? (extract t #:s) "-")) (matchable? (part t 0) e))
            ((and (= c 9) (or (string=? (extract t #:s) "+") (string=? (extract t #:s) "-")))
             (or (and (bound? (part t 0) e) (matchable? (part t 1) e)) (and (bound? (part t 1) e) (matchable? (part t 0) e))))
            (else #f))))))

;;; ------------------------------------------------------------ pools

;; `t` with no pool in it, every way: each alternative of each pool, and of an atom with several argument lists.
(hide (define* alternatives (subr spin (node) nodes)
  (lambda (t)
    (let ((k (extract t #:k)) (kids (extract t #:kids)))
      (cond ((string=? k "pool") (loop each spin ((l nodes kids)) nodes (if (null? l) nil (append (alternatives (car l)) (each (cdr l))))))
            ((and (string=? k "atom") (pair? kids) (pair? (cdr kids)))
             (loop each spin ((l nodes kids)) nodes
               (if (null? l) nil (append (alternatives (mk "atom" (extract t #:s) (extract t #:n) (list (car l)))) (each (cdr l))))))
            ((null? kids) (list t))
            (else
             (map-each spin (ways (listof nodes acyclic) (loop combine spin ((l nodes kids)) (listof nodes acyclic)
                                  (if (null? l) (list (the nodes nil))
                                      (let ((rest (combine (cdr l))))
                                        (loop one spin ((a nodes (alternatives (car l)))) (listof nodes acyclic)
                                          (if (null? a) nil
                                              (append (map-each spin (r (listof nodes acyclic) rest) (listof nodes acyclic) (cons (car a) (car r)))
                                                      (one (cdr a))))))))) nodes
               (mk k (extract t #:s) (extract t #:n) (car ways)))))))))

;;; ------------------------------------------------------------ bodies

;; `x` made ready for instantiating: each variable given its number in its rule (`names`: the rule's
;; variables so far, the last first; a variable's number is its place from the end, from 1), each
;; operation and comparison its number. (Values are looked up, and operations chosen, a great many times.)
(hide (define* prepared (subr g-eff (node (ref strings @al)) node)
  (lambda (x names)
    (let ((c (extract x #:c)))
      (cond ((= c 5)
             (let* ((all (get names)) (count (length all))
                    (found (loop find spin ((l strings all) (i int count)) int
                             (cond ((null? l) 0) ((string=? (car l) (extract x #:s)) i) (else (find (cdr l) (- i 1)))))))
               (if (> found 0) (mk-of "var" 5 (extract x #:s) found nil)
                   (begin (set names (cons (extract x #:s) all)) (mk-of "var" 5 (extract x #:s) (+ count 1) nil)))))
            ;; an atom: each of its lists of arguments is given its predicate's number, and one more (0: none)
            ((= c 20)
             (mk-of "atom" 20 (extract x #:s) (extract x #:n)
                    (loop each g-eff ((l nodes (extract x #:kids))) nodes
                      (if (null? l) nil
                          (let* ((y (car l))
                                 (z (if (kind? y "args")
                                        (mk-of "args" (extract y #:c) ""
                                               (+ 1 (pred! (string-append (if (= (extract x #:n) 1) "-" "") (extract x #:s) "/" (int->string (length (extract y #:kids))))))
                                               (loop args g-eff ((k nodes (extract y #:kids))) nodes (if (null? k) nil (let ((w (prepared (car k) names))) (cons w (args (cdr k)))))))
                                        (prepared y names))))
                            (cons z (each (cdr l))))))))
            ((null? (extract x #:kids)) x)
            (else
             (mk-of (extract x #:k) c (extract x #:s)
                    (cond ((= c 9) (op-code (extract x #:s))) ((= c 21) (rel-code (extract x #:s))) (else (extract x #:n)))
                    (loop each g-eff ((l nodes (extract x #:kids))) nodes (if (null? l) nil (let ((y (prepared (car l) names))) (cons y (each (cdr l)))))))))))))

;; `x` with each bare name that is a constant's (of `(const name value)`, the command line, or a part's
;; parameter) made its value: a bare name is a variable unless it has been given a value so.
(hide (define* with-constants (subr g-eff (node) node)
  (lambda (x)
    (if (kind? x "var")
        (loop find g-eff ((l (listof const acyclic) (get consts))) node
          (cond ((null? l) x) ((string=? (extract (car l) #:name) (extract x #:s)) (mk "sym" "" (extract (car l) #:value) nil)) (else (find (cdr l)))))
        (mk (extract x #:k) (extract x #:s) (extract x #:n)
            (loop each g-eff ((l nodes (extract x #:kids))) nodes (if (null? l) nil (let ((y (with-constants (car l)))) (cons y (each (cdr l)))))))))))

(hide (define* has-anon? (subr spin (node) bool)
  (lambda (t) (or (string=? (extract t #:k) "anon")
                  (loop any spin ((l nodes (extract t #:kids))) bool (cond ((null? l) #f) ((has-anon? (car l)) #t) (else (any (cdr l)))))))))
;; The variables of `t` (each once), before `acc`.
(hide (define* vars-of (subr spin (node nodes) nodes)
  (lambda (t acc)
    (if (string=? (extract t #:k) "var")
        (if (loop in spin ((l nodes acc)) bool (cond ((null? l) #f) ((= (extract (car l) #:n) (extract t #:n)) #t) (else (in (cdr l))))) acc (cons t acc))
        (loop each spin ((l nodes (extract t #:kids)) (acc nodes acc)) nodes (if (null? l) acc (each (cdr l) (vars-of (car l) acc))))))))
;; The values `e` gives those of the variables `vs` that have one.
(hide (define* bound-values (subr spin (nodes env) ints)
  (lambda (vs e)
    (loop go spin ((l nodes vs)) ints
      (if (null? l) nil
          (let ((s (lookup e (extract (car l) #:n)))) (if (< s 0) (go (cdr l)) (cons s (go (cdr l))))))))))

;; A body's literals made plain, once, when a rule is read: no pool and no chain of comparisons (a pool makes
;; several literals, all to hold; a chain `a < b < c` one for each link); `not p(X,_)` by a made-up predicate;
;; each aggregate and conditional literal given a number (its site), and their own conditions made plain.
;; (A `wrap` node has its parts, the elements of a head or an aggregate, made plain.)
(hide (define* plain-body (subr g-eff (nodes) nodes)
  (lambda (lits)
    (let ((elems (lambda ((kids nodes))
                   (loop each g-eff ((l nodes kids)) nodes
                     (if (null? l) nil
                         (let* ((x (car l)) (k (extract x #:k)))
                           (cons (cond ((string=? k "elem") (mk "elem" "" 0 (list (part x 0) (mk "cond" "" 0 (plain-body (extract (part x 1) #:kids))))))
                                       ((string=? k "helem") (mk "helem" "" 0 (list (part x 0) (part x 1) (mk "cond" "" 0 (plain-body (extract (part x 2) #:kids))))))
                                       ((string=? k "cond") (mk "cond" "" 0 (cons (part x 0) (plain-body (cdr (extract x #:kids))))))
                                       (else x))
                                 (each (cdr l)))))))))
      (loop each g-eff ((l nodes lits)) nodes
        (if (null? l) nil
            (let* ((x (car l)) (k (extract x #:k)))
              (cond ((and (string=? k "rel") (= (extract x #:n) 1) (pair? (cdr (cdr (extract x #:kids)))))
                     (append (alternatives x) (each (cdr l))))
                    ((and (string=? k "pred") (> (extract x #:n) 0) (has-anon? x))
                     ;; `not p(X,_)`: not for any value of `_`. So `not aux(X)`, where aux(X) :- p(X,_).
                     (append (loop alts g-eff ((as nodes (alternatives x))) nodes
                               (if (null? as) nil
                                   (let ((head (mk "atom" (string-append "#p" (int->string (next-site!))) 0 (list (mk "args" "" 0 (vars-of (car as) nil))))))
                                     (begin
                                       (set extra-rules (cons (list (mk "disj" "" 0 (list (mk "cond" "" 0 (list (mk "pred" "" 0 (list head))))))
                                                                    (mk "pred" "" 0 (extract (car as) #:kids)))
                                                              (get extra-rules)))
                                       (cons (mk "pred" "" (extract x #:n) (list head)) (alts (cdr as)))))))
                             (each (cdr l))))
                    ((string=? k "rel")
                     (append (loop links g-eff ((left node (part x 0)) (ls nodes (cdr (extract x #:kids)))) nodes
                               (if (null? ls) nil
                                   (append (alternatives (mk "rel" "" (extract x #:n) (list left (car ls))))
                                           (links (part (car ls) 0) (cdr ls)))))
                             (each (cdr l))))
                    ((or (string=? k "pred") (string=? k "true") (string=? k "false"))
                     (append (alternatives x) (each (cdr l))))
                    ((string=? k "agg")
                     (let ((site (next-site!)))
                       (cons (mk "agg" (extract x #:s) (extract x #:n) (cons (mk "site" "" site nil) (elems (extract x #:kids)))) (each (cdr l)))))
                    ((string=? k "cond")
                     (let ((site (next-site!)))
                       (cons (mk "cond" "" site (cons (part x 0) (plain-body (cdr (extract x #:kids))))) (each (cdr l)))))
                    ((string=? k "wrap") (cons (mk "wrap" "" 0 (elems (extract x #:kids))) (each (cdr l))))
                    (else (begin (fail! (string-append "in a body, `" k "` is not taken")) (each (cdr l))))))))))))

;; An atom (as read) as a term to match or to value.
(hide (define* atom-term (subr spin (node) node)
  (lambda (a) (mk-of "fun" 7 (extract a #:s) 0 (extract (part a 0) #:kids)))))

;; An atom's (as read) predicate's key.
(hide (define* atom-key (subr spin (node) string)
  (lambda (a) (string-append (if (= (extract a #:n) 1) "-" "") (extract a #:s) "/" (int->string (length (extract (part a 0) #:kids)))))))
;; An atom's (as read) predicate: by the number `prepared` gave it (in a list of one; none, if it has no
;; number, or is several atoms, a pool); and found by its key if it has none.
(hide (define* atom-doms (subr (read @al) (node) (listof domain acyclic))
  (lambda (a)
    (let ((ks (extract a #:kids)))
      (if (and (pair? ks) (null? (cdr ks)) (> (extract (car ks) #:n) 0)) (array-ref (get preds) (- (extract (car ks) #:n) 1)) nil)))))
(hide (define* atom-dom (subr g-eff (node) domain)
  (lambda (a) (let ((d (atom-doms a))) (if (null? d) (domain-rec (atom-key a)) (car d))))))
;; Whether every predicate named in `x` is finished.
(hide (define* node-done? (subr g-eff (node) bool)
  (lambda (x)
    (if (string=? (extract x #:k) "atom") (get (extract (atom-dom x) #:done))
        (loop all g-eff ((l nodes (extract x #:kids))) bool (cond ((null? l) #t) ((node-done? (car l)) (all (cdr l))) (else #f)))))))
;; The predicates' keys named in `x`, before `acc`.
(hide (define* keys-in (subr spin (node strings) strings)
  (lambda (x acc)
    (if (string=? (extract x #:k) "atom") (cons (atom-key x) acc)
        (loop each spin ((l nodes (extract x #:kids)) (acc strings acc)) strings (if (null? l) acc (each (cdr l) (keys-in (car l) acc))))))))

;; The symbols atom `a` is under `e` (several, for an interval in it); negated if it is.
(hide (define* atom-values (subr g-eff (node env) ints)
  (lambda (a e)
    (map-each g-eff (l ints (values (atom-term a) e)) ints
      (if (= (extract a #:n) 1) (sym-flip (car l)) (car l))))))

;; a rel b on symbols, by clingo's order.
(hide (define* holds? (subr (maxeff spin (read @al)) (string int int) bool)
  (lambda (r a b)
    (let ((c (sym-compare a b)))
      (cond ((string=? r "=") (= c 0)) ((string=? r "!=") (not (= c 0))) ((string=? r "<") (< c 0))
            ((string=? r "<=") (<= c 0)) ((string=? r ">") (> c 0)) (else (>= c 0)))))))

;; a rel b on symbols, the comparison by its number (`rel-code`).
(hide (define* holds-code? (subr (maxeff spin (read @al)) (int int int) bool)
  (lambda (r a b)
    (if (= r 1) (= a b)
        (if (= r 2) (not (= a b))
            (let ((c (sym-compare a b)))
              (cond ((= r 3) (< c 0)) ((= r 4) (<= c 0)) ((= r 5) (> c 0)) (else (>= c 0)))))))))

;; Whether comparison `x` (one link or a chain; under `not` if its number is 1) is so under `e`, which gives
;; every variable of it a value. A link holds if it does for some value of each side (an interval has several).
(hide (define* rel-true? (subr g-eff (node env) bool)
  (lambda (x e)
    (let ((all (loop links g-eff ((left node (part x 0)) (ls nodes (cdr (extract x #:kids)))) bool
                 (if (null? ls) #t
                     (let ((as (values left e)) (bs (values (part (car ls) 0) e)) (r (link-code (car ls))))
                       (if (loop a g-eff ((x ints as)) bool
                             (cond ((null? x) #f)
                                   ((loop b g-eff ((y ints bs)) bool (cond ((null? y) #f) ((holds-code? r (car x) (car y)) #t) (else (b (cdr y))))) #t)
                                   (else (a (cdr x)))))
                           (links (part (car ls) 0) (cdr ls))
                           #f))))))
      (if (= (extract x #:n) 1) (not all) all)))))

;; A ground literal's opposite.
(hide (define* negate (subr pure (int) int)
  (lambda (b) (if (= (remainder b 3) 2) (- b 1) (+ b 1)))))
;; An atom that is never so.
(hide (define* false-atom! (subr g-eff () int) (lambda () (atom! (sym-id "#false" #f)))))

;; Literal `lit` (as read) under `e`, which gives its variables values: for each symbol it is (an interval
;; gives several), -1 if it is known to be so, -2 if known not to be, else the ground literal.
(hide (define* ground-literal (subr g-eff (node env) ints)
  (lambda (lit e)
    (let ((k (extract lit #:k)) (sign (extract lit #:n)))
      (cond ((string=? k "true") (list -1))
            ((string=? k "false") (list -2))
            ((string=? k "rel") (list (if (rel-true? lit e) -1 -2)))
            ((string=? k "pred")
             (let ((done (get (extract (atom-dom (part lit 0)) #:done))))
               (loop each g-eff ((l ints (atom-values (part lit 0) e))) ints
                 (if (null? l) nil
                     (let* ((known (atom-known (car l)))
                            ;; of a finished predicate and not derived: it is not so
                            (absent (and done (or (< known 0) (= (array-ref (get atom-in) known) 0)))))
                       (cons (if absent (if (= sign 1) -1 -2)
                                 (let* ((id (atom! (car l))) (fact (atom-fact? id)))
                                   (cond ((= sign 1) (if fact -2 (+ (* 3 id) 1)))
                                         (fact -1)
                                         (else (+ (* 3 id) sign)))))
                             (each (cdr l))))))))
            (else (begin (fail! (string-append "a literal of kind `" k "` is not taken here")) nil)))))))

;; The guards among `kids` (`lo`: t rel AGG; `hi`: AGG rel t) whose terms have values under `e`.
(hide (define* guards-of (subr g-eff (nodes env) gguards)
  (lambda (kids e)
    (loop go g-eff ((l nodes kids)) gguards
      (if (null? l) nil
          (let* ((x (car l)) (k (extract x #:k)))
            (if (and (or (string=? k "lo") (string=? k "hi")) (bound? (part x 0) e))
                (let ((vs (values (part x 0) e)) (r (extract x #:s)))
                  (if (null? vs) (begin (fail! "a bound has no value") (go (cdr l)))
                      (cons (product (#:rel (if (string=? k "hi") r
                                                (cond ((string=? r "<") ">") ((string=? r "<=") ">=") ((string=? r ">") "<") ((string=? r ">=") "<=") (else r))))
                                     (#:bound (car vs)))
                            (go (cdr l)))))
                (go (cdr l)))))))))
(hide (define* guard-syms (subr spin (gguards) ints)
  (lambda (gs) (map-each spin (l gguards gs) ints (extract (car l) #:bound)))))

;; The values an aggregate `fun` of `elems` can have (symbols), given that an element with no condition counts.
(hide (define* candidates (subr g-eff (string gelems) ints)
  (lambda (fun elems)
    (let* ((member? (lambda ((x int) (l ints)) (loop in spin ((l ints l)) bool (cond ((null? l) #f) ((= (car l) x) #t) (else (in (cdr l)))))))
           ;; the tuples that count for sure, and the others (each once)
           (sure (loop go spin ((l gelems elems) (acc ints nil)) ints
                   (cond ((null? l) acc)
                         ((and (null? (extract (car l) #:cond)) (not (member? (extract (car l) #:tuple) acc))) (go (cdr l) (cons (extract (car l) #:tuple) acc)))
                         (else (go (cdr l) acc)))))
           (maybe (loop go spin ((l gelems elems) (acc ints nil)) ints
                    (cond ((null? l) acc)
                          ((or (member? (extract (car l) #:tuple) sure) (member? (extract (car l) #:tuple) acc)) (go (cdr l) acc))
                          (else (go (cdr l) (cons (extract (car l) #:tuple) acc))))))
           ;; a tuple's weight (its first part), as a symbol (-1: it has none)
           (weight (lambda ((t int)) (if (null? (sym-args t)) -1 (car (sym-args t)))))
           (num-weight (lambda ((t int))
                         (let ((w (if (null? (sym-args t)) -1 (car (sym-args t)))))
                           (if (and (>= w 0) (sym-num? w)) (if (and (string=? fun "sum+") (< (sym-num-value w) 0)) 0 (sym-num-value w)) 0)))))
      (cond ((string=? fun "count")
             (loop up g-eff ((i int (length sure))) ints (if (> i (+ (length sure) (length maybe))) nil (cons (sym-num i) (up (+ i 1))))))
            ((or (string=? fun "sum") (string=? fun "sum+"))
             (let ((base (loop go g-eff ((l ints sure) (v int 0)) int (if (null? l) v (go (cdr l) (+ v (num-weight (car l))))))))
               (map-each g-eff (sums ints (loop each g-eff ((l ints maybe) (set ints (list base))) ints
                                            (if (null? l) set
                                                (each (cdr l)
                                                      (loop add g-eff ((s ints set) (acc ints set)) ints
                                                        (if (null? s) acc
                                                            (let ((v (+ (car s) (num-weight (car l)))))
                                                              (add (cdr s) (if (member? v acc) acc (cons v acc)))))))))) ints
                 (sym-num (car sums)))))
            (else
             ;; min (max): the least (greatest) of the sure ones, or #sup (#inf) if none; and any of the others below (above) it.
             (let* ((min? (string=? fun "min"))
                    (limit (loop go g-eff ((l ints sure) (best int (if min? (sym-sup) (sym-inf)))) int
                             (if (null? l) best
                                 (let ((w (weight (car l))))
                                   (go (cdr l) (if (and (>= w 0) (if min? (sym<? w best) (sym<? best w))) w best)))))))
               (cons limit
                     (loop go g-eff ((l ints maybe) (acc ints nil)) ints
                       (if (null? l) acc
                           (let ((w (weight (car l))))
                             (go (cdr l) (if (and (>= w 0) (if min? (sym<? w limit) (sym<? limit w)) (not (member? w acc))) (cons w acc) acc)))))))))))))

;; Whether an aggregate `fun` of `elems` meets `guards`: 1 it does, 0 it does not, -1 that is not known (it
;; rests on elements whose conditions are not certain). `final`: the elements are all there will be. If
;; not (the aggregate ranges over predicates of the component being instantiated), more may come, and only
;; what more cannot undo is said: a #count or #sum+ that is already enough is (1), one already too much is
;; not (0); and 2: it does not yet, but may (its rule is instantiated again when more atoms are derived).
(hide (define* decided (subr g-eff (string gguards gelems bool) int)
  (lambda (fun guards elems final)
    (let* ((member? (lambda ((x int) (l ints)) (loop in spin ((l ints l)) bool (cond ((null? l) #f) ((= (car l) x) #t) (else (in (cdr l)))))))
           (sure (loop go spin ((l gelems elems) (acc ints nil)) ints
                   (cond ((null? l) acc)
                         ((and (null? (extract (car l) #:cond)) (not (member? (extract (car l) #:tuple) acc))) (go (cdr l) (cons (extract (car l) #:tuple) acc)))
                         (else (go (cdr l) acc)))))
           (maybe (loop go spin ((l gelems elems) (acc ints nil)) ints
                    (cond ((null? l) acc)
                          ((or (member? (extract (car l) #:tuple) sure) (member? (extract (car l) #:tuple) acc)) (go (cdr l) acc))
                          (else (go (cdr l) (cons (extract (car l) #:tuple) acc))))))
           (num-weight (lambda ((t int))
                         (cond ((string=? fun "count") 1)
                               ((null? (sym-args t)) 0)
                               ((sym-num? (car (sym-args t)))
                                (let ((w (sym-num-value (car (sym-args t))))) (if (and (string=? fun "sum+") (< w 0)) 0 w)))
                               (else 0))))
           ;; whether every guard holds of value v; whether some guard fails of it
           (holds-all (lambda ((v int))
                        (loop all g-eff ((g gguards guards)) bool
                          (cond ((null? g) #t) ((holds? (extract (car g) #:rel) v (extract (car g) #:bound)) (all (cdr g))) (else #f))))))
      (cond
        ((and (not final) (not (string=? fun "count")) (not (string=? fun "sum+"))) -1)
        ((not final)
         ;; at least `lo` for sure; `hi` if every element now known counts; more may come
         (let* ((lo (loop go g-eff ((l ints sure) (v int 0)) int (if (null? l) v (go (cdr l) (+ v (num-weight (car l)))))))
                (hi (loop go g-eff ((l ints maybe) (v int lo)) int (if (null? l) v (go (cdr l) (+ v (num-weight (car l))))))))
           (loop each g-eff ((g gguards guards) (verdict int 1)) int
             (if (null? g) verdict
                 (let* ((r (extract (car g) #:rel)) (bs (extract (car g) #:bound)))
                   (if (not (sym-num? bs)) -1
                       (let ((b (sym-num-value bs)))
                         (cond
                           ;; enough already, whatever comes
                           ((or (and (string=? r ">=") (>= lo b)) (and (string=? r ">") (> lo b))) (each (cdr g) verdict))
                           ;; too much already
                           ((or (and (string=? r "<=") (> lo b)) (and (string=? r "<") (>= lo b)) (and (string=? r "=") (> lo b))) 0)
                           ;; not enough yet
                           ((or (and (or (string=? r ">=") (string=? r "=")) (< hi b)) (and (string=? r ">") (<= hi b))) (each (cdr g) (if (= verdict 0) 0 2)))
                           (else (each (cdr g) (if (= verdict 1) -1 verdict)))))))))))
        ((or (string=? fun "min") (string=? fun "max"))
          ;; known when no element is uncertain
          (if (pair? maybe) -1
              (let* ((min? (string=? fun "min"))
                     (v (loop go g-eff ((l ints sure) (best int (if min? (sym-sup) (sym-inf)))) int
                          (if (null? l) best
                              (let ((w (if (null? (sym-args (car l))) -1 (car (sym-args (car l))))))
                                (go (cdr l) (if (and (>= w 0) (if min? (sym<? w best) (sym<? best w))) w best)))))))
                (if (holds-all v) 1 0))))
        (else
          ;; a sum: between the least and the greatest it can be
          (let* ((base (loop go g-eff ((l ints sure) (v int 0)) int (if (null? l) v (go (cdr l) (+ v (num-weight (car l)))))))
                 (lo (loop go g-eff ((l ints maybe) (v int base)) int (if (null? l) v (go (cdr l) (let ((w (num-weight (car l)))) (if (< w 0) (+ v w) v))))))
                 (hi (loop go g-eff ((l ints maybe) (v int base)) int (if (null? l) v (go (cdr l) (let ((w (num-weight (car l)))) (if (> w 0) (+ v w) v)))))))
            (if (= lo hi) (if (holds-all (sym-num lo)) 1 0)
                ;; each guard: so for every value in lo..hi, for none, or neither
                (loop each g-eff ((g gguards guards) (all bool #t)) int
                  (if (null? g) (if all 1 -1)
                      (let* ((r (extract (car g) #:rel)) (bs (extract (car g) #:bound)))
                        (if (not (sym-num? bs))
                            ;; against what is not a number, every number compares alike
                            (if (holds? r (sym-num 0) bs) (each (cdr g) all) 0)
                            (let* ((b (sym-num-value bs))
                                   (always (cond ((string=? r ">=") (>= lo b)) ((string=? r ">") (> lo b)) ((string=? r "<=") (<= hi b)) ((string=? r "<") (< hi b))
                                                 ((string=? r "=") #f) (else (or (< b lo) (> b hi)))))
                                   (never (cond ((string=? r ">=") (< hi b)) ((string=? r ">") (<= hi b)) ((string=? r "<=") (> lo b)) ((string=? r "<") (>= lo b))
                                                ((string=? r "=") (or (< b lo) (> b hi))) (else #f))))
                              (cond (never 0) (always (each (cdr g) all)) (else (each (cdr g) #f))))))))))))))))

"How soon literal `x` can be done, given what `e` gives values: 3 a test whose variables have values; 2 a
positive atom; 1 an aggregate or a conditional literal (which range over what the atoms before them gave
values); 0 not yet."
(hide (define* rank-of (subr spin (node env) int)
  (lambda (x e)
                        (let ((kc (extract x #:c)))
                          (cond ((or (= kc 16) (= kc 17)) 3)
                                ((= kc 14) (if (= (extract x #:n) 0) 2 (if (bound? (atom-term (part x 0)) e) 3 0)))
                                ((or (= kc 18) (= kc 19)) 1)
                                ;; (`not a < b < c`, kept whole: when every term has its value)
                                ((pair? (cdr (cdr (extract x #:kids)))) (if (bound? x e) 3 0))
                                ;; a comparison: when both sides have values; or `=` with one side to be matched
                                (else (let ((l (part x 0)) (r (part (part x 1) 0)))
                                        (cond ((and (bound? l e) (bound? r e)) 3)
                                              ((and (= (link-code (part x 1)) 1) (= (extract x #:n) 0)
                                                    (or (and (bound? l e) (matchable? r e)) (and (bound? r e) (matchable? l e))))
                                               3)
                                              (else 0)))))))))

"`lits` in the order to do them from `e` (it is the same for every way they hold: what has a value after a
literal does not depend on which value): at each step the one that can be done soonest."
(hide (define* ordered (subr g-eff (nodes env) nodes)
  (lambda (lits e)
    (if (or (null? lits) (null? (cdr lits))) (if (and (pair? lits) (= (rank-of (car lits) e) 0)) (begin (fail! "a rule has a variable that no positive literal gives a value (it is unsafe)") nil) lits)
        (let ((pick (loop find spin ((l nodes lits) (best int -1) (rank int 0) (i int 0)) int
                      (if (null? l) best
                          (let ((r (rank-of (car l) e)))
                            (if (> r rank) (find (cdr l) i r (+ i 1)) (find (cdr l) best rank (+ i 1))))))))
          (if (< pick 0) (begin (fail! "a rule has a variable that no positive literal gives a value (it is unsafe)") nil)
              (let* ((x (loop nth spin ((l nodes lits) (i int pick)) node (if (= i 0) (car l) (nth (cdr l) (- i 1)))))
                     (rest (loop drop spin ((l nodes lits) (i int pick)) nodes (if (= i 0) (cdr l) (cons (car l) (drop (cdr l) (- i 1))))))
                     (c (extract x #:c))
                     ;; what has a value after it: an atom's variables, the variables `=` gives values, an aggregate's bound
                     (given (cond ((and (= c 14) (= (extract x #:n) 0)) (vars-of x nil))
                                  ((and (= c 15) (null? (cdr (cdr (extract x #:kids))))) (vars-of x nil))
                                  ((= c 18) (loop gs spin ((k nodes (extract x #:kids)) (acc nodes nil)) nodes
                                              (cond ((null? k) acc) ((or (kind? (car k) "lo") (kind? (car k) "hi")) (gs (cdr k) (vars-of (car k) acc))) (else (gs (cdr k) acc)))))
                                  (else nil)))
                     (e2 (loop bind spin ((v nodes given) (e env e)) env
                           (if (null? v) e (bind (cdr v) (if (>= (lookup e (extract (car v) #:n)) 0) e (cons (product (#:v (extract (car v) #:n)) (#:s 0)) e)))))))
                (cons x (ordered rest e2)))))))))

;; A join by a number worked out from an atom's arguments: for an atom of arguments `args`, none of which
;; has a value (each a variable without one, or `_`), the first of the literals `rest` after it that says
;; `known = expr`, `known` having its value under `e` and `expr` sums, differences and products of numbers
;; and of the atom's variables alone. `(known expr)`; or none. (Then the atom's predicate is indexed by
;; `expr`: an index's `expr`.)
(hide (define* value-join (subr spin (nodes nodes env) nodes)
  (lambda (args rest e)
    (letrec ((plain? (subr spin (nodes) bool)
               (lambda (a) (cond ((null? a) #t)
                                 ((= (extract (car a) #:c) 6) (plain? (cdr a)))
                                 ((and (= (extract (car a) #:c) 5) (< (lookup e (extract (car a) #:n)) 0)) (plain? (cdr a)))
                                 (else #f))))
             (arg? (subr spin (int nodes) bool)
               (lambda (v a) (cond ((null? a) #f) ((and (= (extract (car a) #:c) 5) (= (extract (car a) #:n) v)) #t) (else (arg? v (cdr a))))))
             (of-args? (subr spin (node) bool)
               (lambda (t)
                 (let ((c (extract t #:c)))
                   (cond ((= c 1) #t)
                         ((= c 5) (and (< (lookup e (extract t #:n)) 0) (arg? (extract t #:n) args)))
                         ((= c 9) (and (or (= (extract t #:n) 1) (= (extract t #:n) 2) (= (extract t #:n) 3)) (of-args? (part t 0)) (of-args? (part t 1))))
                         (else #f)))))
             (find (subr spin (nodes) nodes)
               (lambda (r)
                 (if (null? r) nil
                     (let ((x (car r)))
                       (if (and (= (extract x #:c) 15) (= (extract x #:n) 0) (null? (cdr (cdr (extract x #:kids)))) (= (link-code (part x 1)) 1))
                           (let ((left (part x 0)) (right (part (part x 1) 0)))
                             (cond ((and (bound? left e) (= (extract right #:c) 9) (of-args? right)) (list left right))
                                   ((and (bound? right e) (= (extract left #:c) 9) (of-args? left)) (list right left))
                                   (else (find (cdr r)))))
                           (find (cdr r))))))))
      (if (plain? args) (find rest) nil)))))

"The atoms of the predicate of atom `a` to try with a literal of arguments `args`, given what `e` gives
values: all of them, or (by an index) those that could match in the arguments that are a variable with a
value, or have one value and no variable; or (no argument having a value) those whose arguments give the
number that a literal of `rest`, the literals after it, says they give (`value-join`)."
(hide (define* atoms-for (subr g-eff (node nodes env nodes) ints)
  (lambda (a args e rest)
    (loop go g-eff ((l nodes args) (bit int 1) (i int 0) (mask int 0) (h int 0)) ints
      (if (or (null? l) (>= i 30))
          (if (= mask 0)
              (let* ((by (value-join args rest e))
                     (known (if (null? by) (the ints nil) (values (car by) e))))
                ;; (what is known not one number: every atom, and the literal itself says no of each)
                (if (and (pair? known) (null? (cdr known)) (sym-num? (car known)))
                    (index-at (index-by-expr! (atom-dom a) args (car (cdr by))) (number-hash (sym-num-value (car known))))
                    (get (extract (atom-dom a) #:atoms))))
              (index-at (index-for (atom-dom a) mask) h))
          (let* ((t (car l))
                 (s (cond ((= (extract t #:c) 5) (lookup e (extract t #:n)))
                          ((and (null? (vars-of t nil)) (not (has-anon? t)))
                           (let ((vs (values t nil))) (if (and (pair? vs) (null? (cdr vs))) (car vs) -1)))
                          (else -1))))
            (if (< s 0) (go (cdr l) (* bit 2) (+ i 1) mask h)
                (go (cdr l) (* bit 2) (+ i 1) (+ mask bit) (mix h s)))))))))

;; An aggregate literal `x` in a body, under `e`. Its elements are gathered in a definition, for its site
;; and the values `e` gives its variables: `agg-base!` says which. With them gathered (also what later
;; rounds add), `agg-finish` does `f` for each way the literal can be so: of what has values then, of the
;; value the aggregate took if a bound of it was a variable to be given one (`X = #count{...}`; else -1),
;; and of the literal to put in the body: a made-up atom's, so when the aggregate meets its guards (-1:
;; none, the literal is known to be so).
(hide (define* agg-base! (subr g-eff (node env) int)
  (lambda (x e)
    (def! (atom! (sym-fun (string-append "#aggb" (int->string (extract (part x 0) #:n))) (bound-values (vars-of x nil) e) #f)) "base" nil))))
(hide (define* agg-finish (subr g-eff (node env int (subr g-eff (env int int) unit)) unit)
  (lambda (x e base f)
    (let* ((site (int->string (extract (part x 0) #:n))) (sign (extract x #:n))
           (fun (if (string=? (extract x #:s) "") "count" (extract x #:s)))
           (kids (cdr (extract x #:kids)))
           (envvals (bound-values (vars-of x nil) e))
           (gs (guards-of kids e))
           (open (loop find spin ((l nodes kids)) nodes
                   (cond ((null? l) nil)
                         ((and (or (kind? (car l) "lo") (kind? (car l) "hi")) (not (bound? (part (car l) 0) e))) (list (car l)))
                         (else (find (cdr l))))))
           (elems (get (extract (array-ref (get defs) base) #:elems)))
           (instance (lambda ((gs gguards) (e env) (v int))
                       ;; (Its elements are those gathered for the site: also what later rounds add.)
                       (let ((aux (atom! (sym-fun (string-append "#agg" site) (append envvals (guard-syms gs)) #f))))
                         (begin
                           (def-like! aux fun gs base)
                           (f e v (+ (* 3 aux) sign)))))))
      (cond ((null? open)
             ;; If what it ranges over is finished, it may be decided now.
             (let ((verdict (decided fun gs elems (node-done? x))))
               (cond ((or (< verdict 0) (and (= verdict 2) (= sign 1))) (instance gs e -1))
                     ((if (= sign 1) (= verdict 0) (= verdict 1)) (f e -1 -1))
                     (else #u))))
            ((not (string=? (extract (car open) #:s) "=")) (fail! "an aggregate's bound has a variable with no value (it is unsafe)"))
            (else
             ;; `X = #agg{...}`: X is each value the aggregate can have.
             (loop each g-eff ((vs ints (candidates fun elems))) unit
               (if (null? vs) #u
                   (let ((m (matched (part (car open) 0) (car vs) e))
                         (gs2 (append gs (list (product (#:rel "=") (#:bound (car vs)))))))
                     (begin
                       (if (null? m) #u
                           (let ((verdict (decided fun gs2 elems (node-done? x))))
                             (cond ((or (< verdict 0) (and (= verdict 2) (= sign 1))) (instance gs2 (car m) (car vs)))
                                   ((if (= sign 1) (= verdict 0) (= verdict 1)) (f (car m) (car vs) -1))
                                   (else #u))))
                       (each (cdr vs))))))))))))

;; A conditional literal `l : c` in a body (`x`), under `e`: l for every way c holds. If what it ranges
;; over is finished (`whole`), its instances go in the body itself (`here`; `failed`: one is known not to
;; be so). Else a made-up atom (`all`), so when all of them are: the rule of it (definition `d`) is written
;; at the end, when all are known. `cond-item` is for one way c holds (`e2`, with `c` what is left of c);
;; `cond-end` gives the literals to put in the body, or a list of -2 alone: the rule does not hold.
(hide (define-type cstate (productof (#:whole bool) (#:all int) (#:d int) (#:here (ref ints @al)) (#:failed (ref bool @al)))))
(hide (define* cond-begin (subr g-eff (node env) cstate)
  (lambda (x e)
    (let* ((site (int->string (extract x #:n))) (vars (vars-of x nil))
           (whole (node-done? x))
           (all (if whole -1 (atom! (sym-fun (string-append "#all" site) (bound-values vars e) #f))))
           (d (if whole -1 (def! all "and" nil))))
      (product (#:whole whole) (#:all all) (#:d d) (#:here (the (ref ints @al) (new (the ints nil)))) (#:failed (the (ref bool @al) (new #f))))))))
(hide (define* cond-item (subr g-eff (node cstate env ints) unit)
  (lambda (x st e2 c)
    (let* ((site (int->string (extract x #:n))) (lit (part x 0)) (vars (vars-of x nil))
           (whole (extract st #:whole)) (d (extract st #:d)) (here (extract st #:here)) (failed (extract st #:failed)))
      (loop ls g-eff ((gl ints (ground-literal lit e2))) unit
        (if (null? gl) #u
            (let ((g (car gl)))
              (begin
                (cond ((= g -1) #u)
                      ((null? c)
                       (cond ((not whole) (def-add! d 0 (list (if (= g -2) (* 3 (false-atom!)) g))))
                             ((= g -2) (set failed #t))
                             (else (set here (cons g (get here))))))
                      (else
                       ;; c is not certain: an atom that is so if l is, or if c is not.
                       (let ((ca (atom! (sym-fun (string-append "#cond" site) (bound-values vars e2) #f))))
                         (begin
                           (if (= g -2) #u (emit! (list ca) #f (list g)))
                           (do-each g-eff (c ints c) (emit! (list ca) #f (list (negate (car c)))))
                           (if whole (set here (cons (* 3 ca) (get here))) (def-add! d 0 (list (* 3 ca))))))))
                (ls (cdr gl))))))))))
(hide (define* cond-end (subr g-eff (cstate) ints)
  (lambda (st)
    (cond ((not (extract st #:whole)) (list (* 3 (extract st #:all))))
          ((get (extract st #:failed)) (list -2))
          (else (get (extract st #:here)))))))

"Every way the literals `lits` hold with the atoms derived so far, from
`e`: for each, `k` is given the variables' values and the body literals
that are left (those not known to be so). The literals are to be in the
order to do them: `(join (ordered lits e) e ...)`."
(hide (define* join (subr g-eff (nodes env ints (subr g-eff (env ints) unit)) unit)
  (lambda (lits e acc k)
    (if (null? lits) (k e (reverse acc))
        ;; The literals are in the order to do them (`ordered`): the first, now.
        (let* ((x (car lits))
               (rest (cdr lits))
               (kc (extract x #:c)))
                (cond ((= kc 16) (join rest e acc k))
                      ((= kc 17) #u)
                      ((and (= kc 14) (= (extract x #:n) 0))
                       (let* ((a (part x 0)) (pat (atom-term a)) (neg (= (extract a #:n) 1)))
                         (if (bound? pat e)
                             ;; Nothing to find: it is among the atoms derived, or the rule does not fire.
                             (loop each g-eff ((l ints (atom-values a e))) unit
                               (if (null? l) #u
                                   (let ((id (atom-known (car l))))
                                     (begin
                                       (if (and (>= id 0) (= (array-ref (get atom-in) id) 1))
                                           (join rest e (if (atom-fact? id) acc (cons (* 3 id) acc)) k)
                                           #u)
                                       (each (cdr l))))))
                             (loop each g-eff ((d ints (atoms-for a (extract pat #:kids) e rest))) unit
                               (if (null? d) #u
                                   (let* ((id (car d)) (s (atom-symbol id))
                                          (m (matched pat (if neg (sym-flip s) s) e)))
                                     (begin
                                       (if (null? m) #u (join rest (car m) (if (atom-fact? id) acc (cons (* 3 id) acc)) k))
                                       (each (cdr d)))))))))
                      ((= kc 14)
                       ;; `not a`, `not not a`: kept, unless `a` is a fact, or is known not to be so (of a
                       ;; finished predicate, and not derived).
                       (do-each g-eff (l ints (ground-literal x e))
                         (cond ((= (car l) -1) (join rest e acc k))
                                     ((= (car l) -2) #u)
                                     (else (join rest e (cons (car l) acc) k)))))
                      ((= kc 18)
                       ;; Its elements, under what `e` gives, added to those gathered for this site and these
                       ;; values; then a made-up atom that is so when the aggregate meets its guards.
                       (let* ((kids (cdr (extract x #:kids)))
                              (base (agg-base! x e)))
                         (begin
                           (loop each g-eff ((l nodes kids)) unit
                             (if (null? l) #u
                                 (let ((el (car l)))
                                   (begin
                                     (cond ((kind? el "elem")
                                            (join (ordered (extract (part el 1) #:kids) e) e nil
                                              (lambda ((e2 env) (c ints))
                                                (do-each g-eff (tl (listof ints acyclic) (cross (map-each g-eff (t nodes (extract (part el 0) #:kids)) (listof ints acyclic)
                                                                           (values (car t) e2))))
                                                  (def-add! base (sym-tuple (car tl)) c)))))
                                           ((kind? el "cond")
                                            ;; `{ l : c }`: the tuple is l's atom.
                                            (let ((lit (part el 0)))
                                              (if (kind? lit "pred")
                                                  (join (ordered (extract el #:kids) e) e nil
                                                    (lambda ((e2 env) (c ints))
                                                      (do-each g-eff (syms ints (atom-values (part lit 0) e2))
                                                        (def-add! base (sym-tuple (list (car syms))) c))))
                                                  (fail! "in a body's { }, only atoms are taken"))))
                                           (else #u))
                                     (each (cdr l))))))
                           (agg-finish x e base
                             (lambda ((e2 env) (v int) (lit int)) (join rest e2 (if (< lit 0) acc (cons lit acc)) k))))))
                      ((= kc 19)
                       ;; `l : c`: l for every way c holds (`cond-begin`).
                       (let ((st (cond-begin x e)))
                         (begin
                           (join (ordered (cdr (extract x #:kids)) e) e nil (lambda ((e2 env) (c ints)) (cond-item x st e2 c)))
                           (let ((r (cond-end st)))
                             (if (and (pair? r) (= (car r) -2)) #u (join rest e (append r acc) k))))))
                      ((pair? (cdr (cdr (extract x #:kids))))
                       (if (rel-true? x e) (join rest e acc k) #u))
                      (else
                       (let* ((l (part x 0)) (r (part (part x 1) 0)))
                         (if (and (bound? l e) (bound? r e))
                             (if (rel-true? x e) (join rest e acc k) #u)
                             ;; `pattern = term`: the pattern's variables given each value of the term.
                             (let ((pat (if (bound? l e) r l)) (known (if (bound? l e) l r)))
                               (loop each g-eff ((vs ints (values known e))) unit
                                 (if (null? vs) #u
                                     (let ((m (matched pat (car vs) e)))
                                       (begin (if (null? m) #u (join rest (car m) acc k)) (each (cdr vs))))))))))))))))

;; Every value `e` has, in the order they were given.
(hide (define* env-values (subr spin (env) ints)
  (lambda (e) (loop go spin ((l env e) (acc ints nil)) ints (if (null? l) acc (go (cdr l) (cons (extract (car l) #:s) acc)))))))

;; The definition of a choice's bounds under `e` (-1: it has none): an aggregate of its elements.
(hide (define* choice-def (subr g-eff (node env) int)
  (lambda (head e)
    (let ((gs (guards-of (extract head #:kids) e)))
      (if (null? gs) -1
          (def! (atom! (sym-fun (string-append "#card" (int->string (extract head #:n))) (append (env-values e) (guard-syms gs)) #f))
                (if (kind? head "hagg") (extract head #:s) "count") gs))))))

;; What the code of a rule's body is given to say the variables' values (in the order of their numbers; -1
;; for one with no value), as what `join` and the heads know them by.
(hide (define* vals-env (subr spin (ints) env)
  (lambda (vals)
    (loop bind spin ((v ints vals) (i int 1) (e env nil)) env
      (if (null? v) e (bind (cdr v) (+ i 1) (if (< (car v) 0) e (cons (product (#:v i) (#:s (car v))) e))))))))
;; The literals code leaves to the procedures above (an aggregate, a conditional literal), each by a number
;; the code has; and the conditional literals being done (the last begun first: one may be within another).
(hide (define special-count (ref int @al) (new 0)))
(hide (define specials (ref (arrayof nodes @al) @al) (new (the (arrayof nodes @al) (make-array 64 (the nodes nil))))))
(hide (define* special! (subr g-eff (node) int)
  (lambda (x)
    (let ((n (get special-count)))
      (begin
        (if (>= n (array-length (get specials)))
            (let ((b (the (arrayof nodes @al) (make-array (* 2 n) (the nodes nil)))))
              (begin (loop go g-eff ((j int 0)) unit (if (>= j n) #u (begin (array-set! b j (array-ref (get specials) j)) (go (+ j 1)))))
                     (set specials b)))
            #u)
        (array-set! (get specials) n (list x)) (set special-count (+ n 1))
        n)))))
(hide (define* special-at (subr (read @al) (int) node) (lambda (n) (car (array-ref (get specials) n)))))
(hide (define cond-stack (ref (listof cstate acyclic) @al) (new nil)))

;;; ------------------------------------------------------------ bodies as code
;;;
;;; `join` walks a rule's tree for every way its body holds: what kind each node is, each variable's value
;;; from a list, each `+` by recursion. A rule's body can be FX-26 code instead, made once and compiled by
;;; Fixpt's `stage`: a loop for each atom, the variables its locals, the tests plain comparisons. It is made
;;; for bodies of atoms, `not` atoms, comparisons and arithmetic with one value each, and for aggregates and
;;; conditional literals (whose conditions are code too; what they gather and decide is the same procedures
;;; `join` uses: `agg-finish`, `cond-begin`); a body with anything else (an interval, `X+1 = t` to be solved
;;; for X) is `join`'s.
;;; The code does what `join` does and says what `join` says: for each way the body holds, it calls `k`
;;; with the variables' values (in the order of their numbers; -1 for one the body does not give a value)
;;; and the body literals left (the last first).

(hide (define-type rulefn (subr g-eff ((subr g-eff (ints ints) unit)) unit)))
;; A rule's code, or none (it has not been compiled, or cannot be): a procedure or `#f`, which a test
;; tells apart (`procedure?`). No list of one, no sum: the union is of the two as they are.
(hide (define-type code-or-none (oneof false rulefn)))
;; How a rule is instantiated in a round after its component's first, from one of its body's positive
;; literals of that component (`lit`): with the atoms of `lit` that the round before derived (its
;; predicate's: `dom`), and then the body's other literals (`rest`, in the order to do them after `lit`).
;; `whole`: `lit` has no variable (then the whole rule is done again, if there is news of its predicate).
;; `fn`: the code of that, if it has been compiled.
(hide (define-type plan (productof (#:lit node) (#:rest nodes) (#:dom domain) (#:whole bool) (#:fn (ref code-or-none @al)))))

;; What the code runs on. Predicates and names are given to it as symbols' numbers (a name: the symbol of it).
(hide (define rt
  (module
    (define-effect rt-eff g-eff)
    (define rt-nil ints nil)
    ;; (A predicate is a number in the code, and so is an index: `body-code` puts them there.)
    ;; f, of each atom derived of predicate `dom`, and of its symbol
    (define rt-each (subr g-eff (int (subr g-eff (int int) unit)) unit)
      (lambda (dom f)
        (letrec ((go (subr g-eff (ints) unit) (lambda (d) (if (null? d) #u (begin (f (car d) (atom-symbol (car d))) (go (cdr d)))))))
          (go (get (extract (pred-at dom) #:atoms))))))
    ;; two hashes made one; and f of each atom of index `ix` whose arguments hash to h (and maybe of others)
    (define rt-mix (subr g-eff (int int) int) (lambda (h s) (mix h s)))
    ;; the hash of a number, for an index by a number worked out from the arguments
    (define rt-number-hash (subr g-eff (int) int) (lambda (v) (number-hash v)))
    (define rt-each-at (subr g-eff (int int (subr g-eff (int int) unit)) unit)
      (lambda (ix h f)
        (letrec ((go (subr g-eff (ints) unit) (lambda (d) (if (null? d) #u (begin (f (car d) (atom-symbol (car d))) (go (cdr d)))))))
          (go (index-at ix h)))))
    ;; f, of each atom of that predicate that the round before derived (or found to be a fact)
    (define rt-each-new (subr g-eff (int (subr g-eff (int int) unit)) unit)
      (lambda (dom f)
        (letrec ((go (subr g-eff (ints) unit) (lambda (d) (if (null? d) #u (begin (f (car d) (atom-symbol (car d))) (go (cdr d)))))))
          (go (get (extract (pred-at dom) #:delta))))))
    ;; A head: the rule of head symbol s (of predicate `dom`) and body `body` written, its atom derived;
    ;; and the rule of no head.
    (define rt-head (subr g-eff (int int ints) unit)
      (lambda (dom s body) (emit! (list (derive-in! s (array-ref (get preds) dom))) #f body)))
    (define rt-never (subr g-eff (ints) unit) (lambda (body) (emit! nil #f body)))
    ;; An aggregate in a body (the literal by its number `n`; `vals`: the variables' values): where its
    ;; elements are gathered; an element (its tuple, and what is left of its condition, the last first);
    ;; and, with them gathered, f for each way the aggregate can be so, of the value it took (if a bound is
    ;; a variable to be given one; else -1) and the literal for the body (-1: none). (`agg-base!`.)
    (define rt-agg-base (subr g-eff (int ints) int) (lambda (n vals) (agg-base! (special-at n) (vals-env vals))))
    (define rt-agg-add (subr g-eff (int int ints) unit) (lambda (base tuple acc) (def-add! base tuple (reverse acc))))
    (define rt-agg-finish (subr g-eff (int int ints (subr g-eff (int int) unit)) unit)
      (lambda (n base vals f) (agg-finish (special-at n) (vals-env vals) base (lambda ((e2 env) (v int) (lit int)) (f v lit)))))
    ;; A conditional literal in a body: begun; one way its condition holds; and ended, which gives the
    ;; literals for the body (or -2 alone: the rule does not hold). (`cond-begin`.)
    (define rt-cond-begin (subr g-eff (int ints) unit)
      (lambda (n vals) (set cond-stack (cons (cond-begin (special-at n) (vals-env vals)) (get cond-stack)))))
    (define rt-cond-item (subr g-eff (int ints ints) unit)
      (lambda (n vals acc) (cond-item (special-at n) (car (get cond-stack)) (vals-env vals) (reverse acc))))
    (define rt-cond-end (subr g-eff () ints)
      (lambda () (let ((st (car (get cond-stack)))) (begin (set cond-stack (cdr (get cond-stack))) (cond-end st)))))
    (define rt-append (subr g-eff (ints ints) ints) (lambda (a b) (append a b)))
    ;; A choice's head (`choice-head` is what these do, piece by piece): its bounds' definition (-1: none);
    ;; an element's atom (of symbol s, of predicate `dom`) derived and its choice rule written (`b`: the
    ;; rule's body; `c`: what is left of the element's condition; each the last first), which gives the
    ;; atom; the element added to the definition; and at the end the constraint that the bounds are met.
    (define rt-choice-begin (subr g-eff (int ints) int) (lambda (n vals) (choice-def (special-at n) (vals-env vals))))
    (define rt-choice-atom (subr g-eff (int int ints ints) int)
      (lambda (dom s b c)
        (let ((a (derive-in! s (array-ref (get preds) dom)))) (begin (emit! (list a) #t (append (reverse b) (reverse c))) a))))
    (define rt-choice-add (subr g-eff (int int int ints) unit)
      (lambda (d tuple a c) (if (< d 0) #u (def-add! d tuple (cons (* 3 a) (reverse c))))))
    (define rt-choice-end (subr g-eff (int ints) unit)
      (lambda (d b) (if (< d 0) #u (emit! nil #f (append (reverse b) (list (+ (* 3 (extract (array-ref (get defs) d) #:head)) 1)))))))
    (define rt-args (subr g-eff (int) ints) (lambda (s) (sym-args s)))
    (define rt-num? (subr g-eff (int) bool) (lambda (s) (sym-num? s)))
    (define rt-val (subr g-eff (int) int) (lambda (s) (sym-num-value s)))
    (define rt-mknum (subr g-eff (int) int) (lambda (n) (sym-num n)))
    (define rt-fact? (subr g-eff (int) bool) (lambda (a) (atom-fact? a)))
    (define rt-cmp (subr g-eff (int int int) bool) (lambda (r a b) (holds-code? r a b)))
    (define rt-fun (subr g-eff (int ints) int) (lambda (name args) (sym-fun (sym-name name) args #f)))
    (define rt-flip (subr g-eff (int) int) (lambda (s) (sym-flip s)))
    (define rt-power (subr g-eff (int int) int) (lambda (a b) (power a b)))
    ;; whether s is the function `name` of n arguments (not negated)
    (define rt-is (subr g-eff (int int int) bool)
      (lambda (s name n)
        (and (= (sym-tag s) tag-fun) (not (sym-neg? s)) (string=? (sym-name s) (sym-name name)) (= (length (sym-args s)) n))))
    ;; The literal of sign `sign` (0, 1 `not`, 2 `not not`) of the atom of symbol s, of predicate
    ;; `dom`: -1 if it is known to be so, -2 if known not to be (a positive one: if it is not derived).
    (define rt-lit (subr g-eff (int int int) int)
      (lambda (dom s sign)
        (let ((known (atom-known s)))
          (if (= sign 0)
              (cond ((or (< known 0) (= (array-ref (get atom-in) known) 0)) -2)
                    ((atom-fact? known) -1)
                    (else (* 3 known)))
              (if (and (or (< known 0) (= (array-ref (get atom-in) known) 0)) (get (extract (pred-at dom) #:done)))
                  (if (= sign 1) -1 -2)
                  (let* ((id (atom! s)) (fact (atom-fact? id)))
                    (cond ((= sign 1) (if fact -2 (+ (* 3 id) 1)))
                          (fact -1)
                          (else (+ (* 3 id) 2))))))))))))

"The code of a rule's body: `lits` (in the order to do them), of a rule of `nvars` variables. In a list of
one; or no list, if the body has something the code is not made for. `delta`: the first literal (an atom
with a variable) is tried only with the atoms of its predicate that the last round derived. `head`: the
rule's head. If it is one plain atom (or none: a constraint), the code writes the rule itself, the head's
symbol made from the variables: `k` is not called. So for a choice: its elements' conditions are code too.
Else `k` is called, and the head is the caller's."
(hide (define* body-code (subr g-eff (nodes int bool node) (listof datum acyclic))
  (lambda (lits nvars delta head)
    (let* ((cant (the (ref bool @al) (new #f)))
           ;; What the code does when the literals it is of have all been done, if not the rule's head: an
           ;; aggregate's element, a conditional literal's instance (in a list of one; none: the head).
           (ending (the (ref (listof (subr g-eff (env) datum) acyclic) @al) (new (the (listof (subr g-eff (env) datum) acyclic) nil))))
           ;; whether the next atom to loop over (the first) is to be only of what the last round derived
           (pending (the (ref bool @al) (new delta)))
           (temps (the (ref int @al) (new 0)))
           (temp! (lambda () (begin (set temps (+ (get temps) 1)) (the datum (string->symbol (string-append "t" (int->string (get temps))))))))
           (var (lambda ((i int)) (the datum (string->symbol (string-append "v" (int->string i))))))
           (int-datum (lambda ((i int)) (the datum i)))
           ;; The variables used as numbers (those in arithmetic or in a comparison, of the body or the head). Each has, beside its
           ;; symbol `vN`, whether that is a number (`bN`) and the number (`nN`), worked out once where the
           ;; variable gets its value: not at every use, which is in the innermost loop.
           (numvars (letrec ((walk (subr spin (node bool ints) ints)
                               (lambda (x in acc)
                                 (let* ((c (extract x #:c)) (in (or in (= c 9) (= c 15))))
                                   (loop kids spin ((k nodes (extract x #:kids)) (acc ints (if (and in (= c 5)) (cons (extract x #:n) acc) acc))) ints
                                     (if (null? k) acc (kids (cdr k) (walk (car k) in acc))))))))
                      (loop each spin ((l nodes lits) (acc ints (walk head #f nil))) ints (if (null? l) acc (each (cdr l) (walk (car l) #f acc))))))
           (num? (lambda ((i int)) (loop in spin ((l ints numvars)) bool (cond ((null? l) #f) ((= (car l) i) #t) (else (in (cdr l)))))))
           (bvar (lambda ((i int)) (the datum (string->symbol (string-append "b" (int->string i))))))
           (nvar (lambda ((i int)) (the datum (string->symbol (string-append "n" (int->string i))))))
           (no (the datum '#u))
           ;; the variables' values, as the code says them to what is not code: `(list v1 -1 v3 ...)`
           (vals-of (lambda ((e env))
                      (if (= nvars 0) (the datum 'rt-nil)
                          (the datum `(list ,@(loop vs g-eff ((i int 1)) (listof datum acyclic)
                                                   (if (> i nvars) nil (cons (if (>= (lookup e i) 0) (var i) (int-datum -1)) (vs (+ i 1))))))))))
           (let1 (lambda ((name datum) (value datum) (body datum)) (the datum `(let ((,name ,value)) ,body))))
           ;; a name's symbol, by which the code names a predicate or a function
           (name-of (lambda ((s string)) (the datum (sym-id s #f))))
           ;; A predicate and an index are numbers in the code: found now, as the code is made (it is used
           ;; while they are what they are: in the `ground-part!` that made it), so that the code looks
           ;; nothing up when it starts. (A version that had the code find and keep them looked a third
           ;; slower; that was where the code happened to be placed: docs/requests/fixpt-staged-code-speed.md.)
           ;; The code that does `f` of each atom of predicate `dom` that could match the arguments
           ;; `args`: of all (of those the last round derived, if `was`), or (by an index) of those alike
           ;; in the arguments that have values.
           (each-form
            (lambda ((was bool) (dom int) (args nodes) (e env) (f datum))
              (letrec ((go (subr g-eff (nodes int int int datum) datum) (lambda (l bit i mask h)
                (if (or (null? l) (>= i 30))
                    (cond (was (the datum `(rt-each-new ,(int-datum dom) ,f)))
                          ((= mask 0) (the datum `(rt-each ,(int-datum dom) ,f)))
                          (else (the datum `(rt-each-at ,(int-datum (index-for (pred-at dom) mask)) ,h ,f))))
                    (let* ((t (car l))
                           (x (cond ((= (extract t #:c) 5) (if (>= (lookup e (extract t #:n)) 0) (list (var (extract t #:n))) (the (listof datum acyclic) nil)))
                                    ((and (null? (vars-of t nil)) (not (has-anon? t)))
                                     (let ((vs (values t nil))) (if (and (pair? vs) (null? (cdr vs))) (list (int-datum (car vs))) (the (listof datum acyclic) nil))))
                                    (else (the (listof datum acyclic) nil)))))
                      (if (null? x) (go (cdr l) (* bit 2) (+ i 1) mask h)
                          (go (cdr l) (* bit 2) (+ i 1) (+ mask bit) (the datum `(rt-mix ,h ,(car x)))))))))) (go args 1 0 0 (int-datum 0))))))
      (letrec
          ;; The code that works out term `t` (a symbol's number), then `k` of what names it.
          ((term (subr g-eff (node env (subr g-eff (datum) datum)) datum)
             (lambda (t e k)
               (let ((c (extract t #:c)))
                 (cond ((= c 5) (if (>= (lookup e (extract t #:n)) 0) (k (var (extract t #:n))) (begin (set cant #t) no)))
                       ;; with no variable: its value, now (if it has one, and only one)
                       ((and (null? (vars-of t nil)) (not (has-anon? t)))
                        (let ((vs (values t nil)))
                          (if (and (pair? vs) (null? (cdr vs))) (k (int-datum (car vs))) (begin (set cant #t) no))))
                       ((or (= c 7) (= c 8))
                        (loop each g-eff ((l nodes (extract t #:kids)) (acc (listof datum acyclic) nil)) datum
                          (if (null? l) (k (the datum `(rt-fun ,(name-of (if (= c 8) "" (extract t #:s))) (list ,@(reverse acc)))))
                              (term (car l) e (lambda ((x datum)) (each (cdr l) (cons x acc)))))))
                       ((= c 9) (raw t e (lambda ((r datum)) (k (the datum `(rt-mknum ,r))))))
                       ((and (= c 10) (string=? (extract t #:s) "-"))
                        (term (part t 0) e
                              (lambda ((x datum))
                                (let ((f (temp!))) (let1 f (the datum `(rt-flip ,x)) (the datum `(if (< ,f 0) ,no ,(k f))))))))
                       (else (begin (set cant #t) no))))))
           ;; ... that works out `t` as a number (the rule does not hold if it is not one), then `k` of it.
           (raw (subr g-eff (node env (subr g-eff (datum) datum)) datum)
             (lambda (t e k)
               (let ((c (extract t #:c)))
                 (cond ((= c 1) (k (int-datum (extract t #:n))))
                       ((and (= c 5) (num? (extract t #:n)) (>= (lookup e (extract t #:n)) 0))
                        (the datum `(if ,(bvar (extract t #:n)) ,(k (nvar (extract t #:n))) ,no)))
                       ((= c 9)
                        (let ((op (if (= (extract t #:n) 0) (op-code (extract t #:s)) (extract t #:n))))
                          (raw (part t 0) e
                               (lambda ((a datum))
                                 (raw (part t 1) e
                                      (lambda ((b datum))
                                        (cond ((= op 1) (k (the datum `(+ ,a ,b))))
                                              ((= op 2) (k (the datum `(- ,a ,b))))
                                              ((= op 3) (k (the datum `(* ,a ,b))))
                                              ((= op 7) (k (the datum `(bitwise-and ,a ,b))))
                                              ((= op 8) (k (the datum `(bitwise-ior ,a ,b))))
                                              ((= op 9) (k (the datum `(bitwise-xor ,a ,b))))
                                              ((or (= op 4) (= op 5) (= op 6))
                                               (let ((d (temp!)))
                                                 (let1 d b
                                                       (the datum `(if ,(if (= op 6) (list '< d 0) (list '= d 0)) ,no
                                                                        ,(k (the datum (cond ((= op 4) (list 'quotient a d)) ((= op 5) (list 'remainder a d)) (else (list 'rt-power a d))))))))))
                                              (else (begin (set cant #t) no)))))))))
                       (else
                        (term t e
                              (lambda ((x datum))
                                (let ((s (temp!)))
                                  (let1 s x (the datum `(if (rt-num? ,s) ,(k (the datum `(rt-val ,s))) ,no)))))))))))
           ;; ... that matches pattern `p` with the symbol `x` names, then `k` of what has values after.
           (match (subr g-eff (node datum env (subr g-eff (env) datum)) datum)
             (lambda (p x e k)
               (let ((c (extract p #:c)))
                 (cond ((= c 6) (k e))
                       ((= c 5)
                        (if (>= (lookup e (extract p #:n)) 0)
                            (the datum `(if (= ,(var (extract p #:n)) ,x) ,(k e) ,no))
                            (let ((after (k (cons (product (#:v (extract p #:n)) (#:s 0)) e))) (n (extract p #:n)))
                              (let1 (var n) x
                                    (if (num? n)
                                        (let1 (bvar n) (the datum `(rt-num? ,(var n)))
                                              (let1 (nvar n) (the datum `(if ,(bvar n) (rt-val ,(var n)) 0)) after))
                                        after)))))
                       ((bound? p e) (term p e (lambda ((t datum)) (the datum `(if (= ,t ,x) ,(k e) ,no)))))
                       ((and (or (= c 7) (= c 8)) (pair? (extract p #:kids)))
                        (let ((as (temp!)))
                          (the datum `(if (rt-is ,x ,(name-of (if (= c 8) "" (extract p #:s))) ,(int-datum (length (extract p #:kids))))
                                           ,(let1 as (the datum `(rt-args ,x)) (match-args (extract p #:kids) as e k))
                                           ,no))))
                       (else (begin (set cant #t) no))))))
           ;; ... that matches the patterns `ps` with the list `cur` names.
           (match-args (subr g-eff (nodes datum env (subr g-eff (env) datum)) datum)
             (lambda (ps cur e k)
               (if (null? ps) (k e)
                   (let ((a (temp!)) (rest (temp!)))
                     (let1 a (the datum `(car ,cur))
                           (let1 rest (the datum `(cdr ,cur))
                                 (match (car ps) a e (lambda ((e2 env)) (match-args (cdr ps) rest e2 k)))))))))
           ;; The code of the literals `l`, given what has values.
           (code (subr g-eff (nodes env) datum)
             (lambda (l e)
               (if (null? l)
                   (if (pair? (get ending)) ((car (get ending)) e)
                   (let* ((call-k (lambda ()
                                    (the datum `(k ,(if (= nvars 0) (the datum 'rt-nil)
                                                            (the datum `(list ,@(loop vs g-eff ((i int 1)) (listof datum acyclic)
                                                                                     (if (> i nvars) nil (cons (if (>= (lookup e i) 0) (var i) (int-datum -1)) (vs (+ i 1))))))))
                                                     acc))))
                          (kids (extract head #:kids))
                          (could (get cant))
                          (own (cond ((or (string=? (extract head #:k) "choice") (string=? (extract head #:k) "hagg"))
                                      ;; A choice: each element's condition is code within the code, which ends
                                      ;; by deriving the element's atom.
                                      (let* ((n (int-datum (special! head))) (d (temp!)) (b (temp!))
                                             (elems (loop each g-eff ((k nodes kids)) (listof datum acyclic)
                                                      (if (null? k) nil
                                                          (let* ((el (car k)) (ek (extract el #:k)))
                                                            (if (or (string=? ek "cond") (string=? ek "helem"))
                                                                (let* ((lit (if (string=? ek "cond") (part el 0) (part el 1)))
                                                                       (cs (if (string=? ek "cond") (cdr (extract el #:kids)) (extract (part el 2) #:kids))))
                                                                  (if (and (kind? lit "pred") (= (extract lit #:n) 0) (null? (cdr (extract (part lit 0) #:kids))))
                                                                      (let* ((a (part lit 0))
                                                                             (one (nested (ordered cs e) e
                                                                                          (lambda ((e2 env))
                                                                                            (if (not (bound? (atom-term a) e2)) (begin (set cant #t) no)
                                                                                                (term (atom-term a) e2
                                                                                                      (lambda ((sx0 datum))
                                                                                                        (let* ((sx (temp!)) (at (temp!))
                                                                                                               (add (if (string=? ek "cond")
                                                                                                                        (the datum `(rt-choice-add ,d (rt-fun ,(name-of "") (list ,sx)) ,at acc))
                                                                                                                        (term (mk-of "tuple" 8 "" 0 (extract (part el 0) #:kids)) e2
                                                                                                                              (lambda ((tx datum)) (the datum `(rt-choice-add ,d ,tx ,at acc)))))))
                                                                                                          (let1 sx (if (= (extract a #:n) 1) (the datum `(rt-flip ,sx0)) sx0)
                                                                                                                (let1 at (the datum `(rt-choice-atom ,(int-datum (pred! (atom-key a))) ,sx ,b acc))
                                                                                                                      add))))))))))
                                                                        (cons one (each (cdr k))))
                                                                      (begin (set cant #t) (each (cdr k)))))
                                                                (each (cdr k))))))))
                                        (let1 b (the datum 'acc)
                                              (let1 d (the datum `(rt-choice-begin ,n ,(vals-of e)))
                                                    (the datum `(begin ,@(append elems (list (the datum `(rt-choice-end ,d ,b))))))))))
                                     ((not (string=? (extract head #:k) "disj")) (call-k))
                                     ((null? kids) (the datum `(rt-never acc)))
                                     ((and (null? (cdr kids)) (null? (cdr (extract (car kids) #:kids)))
                                           (kind? (part (car kids) 0) "pred") (= (extract (part (car kids) 0) #:n) 0)
                                           (null? (cdr (extract (part (part (car kids) 0) 0) #:kids)))
                                           (bound? (atom-term (part (part (car kids) 0) 0)) e))
                                      (let* ((a (part (part (car kids) 0) 0)) (dom (int-datum (pred! (atom-key a)))))
                                        (term (atom-term a) e
                                              (lambda ((sx datum))
                                                (the datum `(rt-head ,dom ,(if (= (extract a #:n) 1) (the datum `(rt-flip ,sx)) sx) acc))))))
                                     (else (call-k)))))
                     ;; (a head the code is not made for, an interval in it say: the caller's, the body's code kept)
                     (if (and (not could) (get cant)) (begin (set cant #f) (call-k)) own)))
                   (let* ((x (car l)) (c (extract x #:c)))
                     (cond ((= c 16) (code (cdr l) e))
                           ((= c 17) no)
                           ((= c 14)
                            (let* ((a (part x 0)) (sign (extract x #:n)) (pat (atom-term a)) (neg (= (extract a #:n) 1))
                                   (dom (pred! (atom-key a))) (key (int-datum dom)))
                              (cond ((pair? (cdr (extract a #:kids))) (begin (set cant #t) no))
                                    ((and (= sign 0) (not (bound? pat e)))
                                     ;; every atom of the predicate that matches
                                     (let* ((was (get pending)) (now (set pending #f)) (id (temp!)) (s (temp!)) (as (temp!)))
                                       (the datum
                                            (each-or-by-value was dom (extract pat #:kids) e (cdr l)
                                                  (list 'lambda (list (list id 'int) (list s 'int))
                                                        (let1 as (the datum `(rt-args ,s))
                                                              (match-args (extract pat #:kids) as e
                                                                          (lambda ((e2 env))
                                                                            (let1 (the datum 'acc) (the datum `(if (rt-fact? ,id) acc (cons (* 3 ,id) acc)))
                                                                                  (code (cdr l) e2))))))))))
                                    ((not (bound? pat e)) (begin (set cant #t) no))
                                    (else
                                     ;; the one atom it is: is it so?
                                     (term pat e
                                           (lambda ((sx datum))
                                             (let ((lit (temp!)))
                                               (let1 lit (the datum `(rt-lit ,key ,(if neg (the datum `(rt-flip ,sx)) sx) ,(int-datum sign)))
                                                     (the datum `(if (= ,lit -2) ,no
                                                                      ,(let1 (the datum 'acc) (the datum `(if (= ,lit -1) acc (cons ,lit acc)))
                                                                            (code (cdr l) e))))))))))))
                           ((and (= c 15) (null? (cdr (cdr (extract x #:kids)))))
                            (let* ((left (part x 0)) (link (part x 1)) (right (part link 0)) (op (link-code link)) (sign (extract x #:n)))
                              (cond ((and (bound? left e) (bound? right e))
                                     (let ((test (lambda ((cond-code datum)) (the datum `(if ,(if (= sign 1) (the datum `(not ,cond-code)) cond-code) ,(code (cdr l) e) ,no)))))
                                       (cond
                                         ;; a variable with a variable or a number: as numbers if they are (their
                                         ;; numbers are at hand), else as any two symbols
                                         ((and (or (= (extract left #:c) 5) (= (extract left #:c) 1)) (or (= (extract right #:c) 5) (= (extract right #:c) 1))
                                               (or (= (extract left #:c) 5) (= (extract right #:c) 5)))
                                          (let* ((side (lambda ((t node) (what int))
                                                         ;; 0 its symbol, 1 whether it is a number, 2 the number
                                                         (if (= (extract t #:c) 1)
                                                             (cond ((= what 0) (int-datum (sym-num (extract t #:n)))) ((= what 1) (the datum '#t)) (else (int-datum (extract t #:n))))
                                                             (cond ((= what 0) (var (extract t #:n))) ((= what 1) (bvar (extract t #:n))) (else (nvar (extract t #:n)))))))
                                                 (a (side left 2)) (b (side right 2)))
                                            (test (the datum
                                                       (cond ((= op 1) (list '= (side left 0) (side right 0)))
                                                             ((= op 2) (list 'not (list '= (side left 0) (side right 0))))
                                                             (else (list 'if (list 'and (side left 1) (side right 1))
                                                                         (cond ((= op 3) (list '< a b)) ((= op 4) (list '<= a b)) ((= op 5) (list '> a b)) (else (list '>= a b)))
                                                                         (list 'rt-cmp (int-datum op) (side left 0) (side right 0)))))))))
                                         ((and (or (= (extract left #:c) 1) (= (extract left #:c) 9)) (or (= (extract right #:c) 1) (= (extract right #:c) 9)))
                                           ;; numbers on both sides: compared as numbers
                                           (raw left e
                                                (lambda ((a datum))
                                                  (raw right e
                                                       (lambda ((b datum))
                                                         (test (the datum (cond ((= op 1) (list '= a b)) ((= op 2) (list 'not (list '= a b))) ((= op 3) (list '< a b))
                                                                                ((= op 4) (list '<= a b)) ((= op 5) (list '> a b)) (else (list '>= a b))))))))))
                                         (else
                                           (term left e
                                                 (lambda ((a datum))
                                                   (term right e
                                                         ;; (the same symbol is the same number: `=` needs no more)
                                                         (lambda ((b datum)) (test (the datum (cond ((= op 1) (list '= a b)) ((= op 2) (list 'not (list '= a b)))
                                                                                                    (else (list 'rt-cmp (int-datum op) a b)))))))))))))
                                    ((and (= op 1) (= sign 0) (or (and (bound? left e) (matchable? right e)) (and (bound? right e) (matchable? left e))))
                                     (let ((pat (if (bound? left e) right left)) (known (if (bound? left e) left right)) (v (temp!)))
                                       (term known e (lambda ((t datum)) (let1 v t (match pat v e (lambda ((e2 env)) (code (cdr l) e2))))))))
                                    (else (begin (set cant #t) no)))))
                           ;; An aggregate: its elements' conditions are code within the code (each ends by
                           ;; adding the element), and the rest is `agg-finish`'s, which calls the code back.
                           ((= c 18)
                            (let* ((n (int-datum (special! x))) (base (temp!)) (kids (cdr (extract x #:kids)))
                                   (vals (vals-of e))
                                   (elems (loop each g-eff ((k nodes kids)) (listof datum acyclic)
                                            (if (null? k) nil
                                                (let ((el (car k)))
                                                  (cond ((kind? el "elem")
                                                         (let ((one (nested (ordered (extract (part el 1) #:kids) e) e
                                                                            (lambda ((e2 env))
                                                                              (term (mk-of "tuple" 8 "" 0 (extract (part el 0) #:kids)) e2
                                                                                    (lambda ((tx datum)) (the datum `(rt-agg-add ,base ,tx acc))))))))
                                                           (cons one (each (cdr k)))))
                                                        ((kind? el "cond")
                                                         ;; `{ l : c }`: the tuple is l's atom
                                                         (let ((lit (part el 0)))
                                                           (if (and (kind? lit "pred") (null? (cdr (extract (part lit 0) #:kids))))
                                                               (let ((one (nested (ordered (extract el #:kids) e) e
                                                                                  (lambda ((e2 env))
                                                                                    (term (atom-term (part lit 0)) e2
                                                                                          (lambda ((sx datum))
                                                                                            (the datum `(rt-agg-add ,base
                                                                                                             (rt-fun ,(name-of "")
                                                                                                                   (list ,(if (= (extract (part lit 0) #:n) 1) (the datum `(rt-flip ,sx)) sx)))
                                                                                                             acc))))))))
                                                                 (cons one (each (cdr k))))
                                                               (begin (set cant #t) (each (cdr k))))))
                                                        (else (each (cdr k))))))))
                                   ;; a bound that is a variable to be given the aggregate's value
                                   (open (loop find spin ((k nodes kids)) nodes
                                           (cond ((null? k) nil)
                                                 ((and (or (kind? (car k) "lo") (kind? (car k) "hi")) (not (bound? (part (car k) 0) e))) (list (car k)))
                                                 (else (find (cdr k))))))
                                   (v (temp!)) (lit (temp!))
                                   (with-lit (lambda ((e2 env))
                                               (let1 (the datum 'acc) (the datum `(if (< ,lit 0) acc (cons ,lit acc))) (code (cdr l) e2))))
                                   (after (cond ((null? open) (with-lit e))
                                                ((string=? (extract (car open) #:s) "=") (match (part (car open) 0) v e with-lit))
                                                (else (begin (set cant #t) no)))))
                              (let1 base (the datum `(rt-agg-base ,n ,vals))
                                    (the datum `(begin ,@(append elems (list (the datum `(rt-agg-finish ,n ,base ,vals (lambda ((,v int) (,lit int)) ,after))))))))))
                           ;; A conditional literal: its condition is code within the code (which ends by
                           ;; saying the instance), between `cond-begin` and `cond-end`.
                           ((= c 19)
                            (let* ((n (int-datum (special! x))) (r (temp!))
                                   (inner (nested (ordered (cdr (extract x #:kids)) e) e
                                                  (lambda ((e2 env)) (the datum `(rt-cond-item ,n ,(vals-of e2) acc)))))
                                   (rest (let1 (the datum 'acc) (the datum `(rt-append ,r acc)) (code (cdr l) e))))
                              (the datum `(begin (rt-cond-begin ,n ,(vals-of e)) ,inner
                                               ,(let1 r (the datum '(rt-cond-end))
                                                     (the datum `(if (if (null? ,r) ,(the datum '#f) (= (car ,r) -2)) ,no ,rest)))))))
                           (else (begin (set cant #t) no)))))))
           ;; `each-form`; or, if a literal after this one says `known = expr` with `expr` a number worked
           ;; out from this atom's arguments alone (`value-join`), the code that does `f` of the atoms
           ;; whose `expr` hashes as `known` does: by an index of the predicate by `expr`. (The literal
           ;; is still tested after, as it would be.)
           (each-or-by-value (subr g-eff (bool int nodes env nodes datum) datum)
             (lambda (was dom args e rest f)
                 (let ((by (if was (the nodes nil) (value-join args rest e))))
                   (if (null? by) (each-form was dom args e f)
                       (raw (car by) e
                            (lambda ((known datum))
                              (the datum `(rt-each-at ,(int-datum (index-by-expr! (pred-at dom) args (car (cdr by)))) (rt-number-hash ,known) ,f))))))))
           ;; The code of the literals `lits` that ends by doing `end` (of what has values then), not by
           ;; the head: what is left of them (the body literals not known to be so) is its own `acc`.
           (nested (subr g-eff (nodes env (subr g-eff (env) datum)) datum)
             (lambda (lits e end)
               (let ((old (get ending)))
                 (begin
                   (set ending (list end))
                   (let ((c (code lits e)))
                     (begin (set ending old) (let1 (the datum 'acc) (the datum 'rt-nil) c))))))))
        (let ((body (code lits nil)))
          (if (get cant) nil
              (list (the datum `(lambda ((k (subr rt-eff ((listof int acyclic) (listof int acyclic)) unit)))
                                     ,(let1 (the datum 'acc) (the datum 'rt-nil) body)))))))))))

;; `join`, for a round after the first: `x` (a positive atom, with a variable) with the atoms `news` only,
;; then `rest`.
(hide (define* join-new (subr g-eff (node nodes ints (subr g-eff (env ints) unit)) unit)
  (lambda (x rest news k)
    (let* ((a (part x 0)) (pat (atom-term a)) (neg (= (extract a #:n) 1)))
      (loop each g-eff ((d ints news)) unit
        (if (null? d) #u
            (let* ((id (car d)) (s (atom-symbol id)) (m (matched pat (if neg (sym-flip s) s) nil)))
              (begin
                (if (null? m) #u (join rest (car m) (if (atom-fact? id) (the ints nil) (list (* 3 id))) k))
                (each (cdr d))))))))))

;;; ------------------------------------------------------------ rules

;; A disjunction's head, for one way its rule's body holds: atoms are heads; `not a` in a head is
;; `not not a` in the body (and `not not a`, `not a`); a comparison that is so makes the rule nothing,
;; one that is not is left out.
(hide (define* disj-head (subr g-eff (node env ints) unit)
  (lambda (head e b)
    (let ((slots (the (ref (listof ints acyclic) @al) (new (the (listof ints acyclic) nil))))
          (extra (the (ref ints @al) (new (the ints nil))))
          (sat (the (ref bool @al) (new #f))))
      (begin
        (loop each g-eff ((l nodes (extract head #:kids))) unit
          (if (null? l) #u
              (let* ((el (car l)) (lit (part el 0)))
                (begin
                  (cond ((pair? (cdr (extract el #:kids))) (fail! "a condition in a disjunction is not taken"))
                        ((not (bound? lit e)) (fail! "a head has a variable that its rule's body gives no value (it is unsafe)"))
                        ((kind? lit "pred")
                         (let ((syms (atom-values (part lit 0) e)) (sign (extract lit #:n)))
                           (if (= sign 0)
                               (set slots (cons (map-each g-eff (s ints syms) ints (derive-in! (car s) (atom-doms (part lit 0)))) (get slots)))
                               (do-each g-eff (s ints syms)
                                 (set extra (cons (+ (* 3 (atom! (car s))) (if (= sign 1) 2 1)) (get extra)))))))
                        ((kind? lit "rel") (if (rel-true? lit e) (set sat #t) #u))
                        ((kind? lit "true") (set sat #t))
                        ((kind? lit "false") #u)
                        (else (fail! "a head of this kind is not taken")))
                  (each (cdr l))))))
        (if (get sat) #u
            (let ((body (append b (reverse (get extra)))))
              (do-each g-eff (hs (listof ints acyclic) (cross (reverse (get slots))))
                (emit! (car hs) #f body)))))))))

;; A choice's head, or a head aggregate's: each element's atom may be so (a choice rule), when its
;; condition holds; and if there are bounds, a constraint that the aggregate of them meets the bounds.
(hide (define* choice-head (subr g-eff (node env ints) unit)
  (lambda (head e b)
    (let* ((kids (extract head #:kids)) (hagg (kind? head "hagg"))
           (d (choice-def head e)))
      (begin
        (loop each g-eff ((l nodes kids)) unit
          (if (null? l) #u
              (let* ((el (car l)) (k (extract el #:k)))
                (begin
                  (if (or (string=? k "cond") (string=? k "helem"))
                      (let ((lit (if (string=? k "cond") (part el 0) (part el 1)))
                            (cs (if (string=? k "cond") (cdr (extract el #:kids)) (extract (part el 2) #:kids))))
                        (if (and (kind? lit "pred") (= (extract lit #:n) 0))
                            (join (ordered cs e) e nil
                              (lambda ((e2 env) (c ints))
                                (loop hs g-eff ((syms ints (if (bound? lit e2) (atom-values (part lit 0) e2)
                                                                (begin (fail! "a choice has a variable that nothing gives a value (it is unsafe)") nil)))) unit
                                  (if (null? syms) #u
                                      (let ((a (derive! (car syms))))
                                        (begin
                                          (emit! (list a) #t (append b c))
                                          (if (< d 0) #u
                                              (if (string=? k "cond")
                                                  (def-add! d (sym-tuple (list (car syms))) (cons (* 3 a) c))
                                                  (do-each g-eff (tl (listof ints acyclic) (cross (map-each g-eff (t nodes (extract (part el 0) #:kids)) (listof ints acyclic)
                                                                             (values (car t) e2))))
                                                    (def-add! d (sym-tuple (car tl)) (cons (* 3 a) c)))))
                                          (hs (cdr syms))))))))
                            (fail! "in a choice, only atoms are taken")))
                      #u)
                  (each (cdr l))))))
        (if (< d 0) #u (emit! nil #f (append b (list (+ (* 3 (extract (array-ref (get defs) d) #:head)) 1))))))))))

;; A term that should be a number, as one (0, and trouble, if it is not).
(hide (define* number-of (subr g-eff (node env) int)
  (lambda (t e)
    (let ((vs (values t e)))
      (if (and (pair? vs) (sym-num? (car vs))) (sym-num-value (car vs))
          (begin (fail! "a weight or a priority is not a number") 0))))))

;; One rule (its head with no pool, its body plain) instantiated every way. The head may be a rule's, or what
;; stands for another statement's: `weak` (a cost), `showterm`, `external`.
;; `via`: none, or (in a list of one) the plan by which it is instantiated in this round, not whole.
(hide (define* ground-rule (subr g-eff (node nodes code-or-none (listof plan acyclic)) unit)
  (lambda (head body compiled via)
    (let* ((hk (extract head #:k))
           (on (lambda ((e env) (b ints))
          (cond ((string=? hk "disj") (disj-head head e b))
                ((or (string=? hk "choice") (string=? hk "hagg")) (choice-head head e b))
                ((string=? hk "weak")
                 (let* ((w (part head 0))
                        (weight (number-of (part w 0) e))
                        (prio (if (kind? (part w 1) "none") 0 (number-of (part w 1) e)))
                        (tuples (cross (map-each g-eff (t nodes (extract (part w 2) #:kids)) (listof ints acyclic)
                                         (values (car t) e)))))
                   (loop each g-eff ((tl (listof ints acyclic) tuples)) unit
                     (if (null? tl) #u
                         (let ((t (sym-tuple (car tl))) (wt (if (= (extract head #:n) 1) (- 0 weight) weight)))
                           (begin
                             (if (fresh? (string-append "M" (int->string prio) ":" (int->string wt) ":" (int->string t) ":" (ints-text b)))
                                 (set minimize (cons (product (#:prio prio) (#:weight wt) (#:tuple t) (#:cond b)) (get minimize)))
                                 #u)
                             (each (cdr tl))))))))
                ((string=? hk "showterm")
                 (do-each g-eff (vs ints (values (part head 0) e))
                   (if (fresh? (string-append "S" (int->string (car vs)) ":" (ints-text b)))
                             (set shows (cons (product (#:sym (car vs)) (#:cond b)) (get shows)))
                             #u)))
                ((string=? hk "external")
                 (do-each g-eff (vs ints (atom-values (part head 0) e))
                   (array-set! (get atom-ext) (derive! (car vs)) 1)))
                (else (fail! (string-append "a head of kind `" hk "` is not taken")))))))
      ;; Every way the body holds: by the body's code if it has some, else by `join`.
      (let ((from-code (lambda ((vals ints) (acc ints))
                         (on (loop bind spin ((v ints vals) (i int 1) (e env nil)) env
                               (if (null? v) e (bind (cdr v) (+ i 1) (if (< (car v) 0) e (cons (product (#:v i) (#:s (car v))) e)))))
                             (reverse acc)))))
        (cond ((pair? via)
               (let* ((p (car via)) (f (get (extract p #:fn))))
                 (if (procedure? f) (f from-code)
                     (join-new (extract p #:lit) (extract p #:rest) (get (extract (extract p #:dom) #:delta)) on))))
              ((procedure? compiled) (compiled from-code))
              (else (join (ordered body nil) nil nil on))))))))

"One part of `program` (the statements as read.fx gives them) made
ground, and added to what is: the part `which` (`base`: what is before any
`#program`, and after `#program base.`), with its parameters (`t` of
`#program step(t).`) the symbols `params`. The first time, the constants
`given` (name=value texts, as `-c` gives them) are taken, over the
program's own, and what the program shows. Atoms derived by parts made
ground before are there for this one (as clingo's `ground` has it). What
went wrong, if anything, is `ground-trouble`."
(define* ground-part! (subr g-eff (nodes string ints strings) unit)
  (lambda (program which params given)
    (let* ((first (not (get globals-done)))
           (bound-params (the (ref int @al) (new 0)))
           (rules-read (the (ref (listof nodes acyclic) @al) (new (the (listof nodes acyclic) nil))))
           ;; A rule to instantiate: this head (made plain: its elements' conditions, and a number for it) and body.
           (rule! (lambda ((h0 node) (body0 nodes))
                    (let* ((names (the (ref strings @al) (new (the strings nil))))
                           (h (prepared (with-constants h0) names))
                           (body (loop each g-eff ((l nodes body0)) nodes (if (null? l) nil (let ((y (prepared (with-constants (car l)) names))) (cons y (each (cdr l)))))))
                           (p (plain-body (list (mk "wrap" "" 0 (extract h #:kids))))))
                      (set rules-read (cons (cons (mk (extract h #:k) (extract h #:s) (if (or (kind? h "choice") (kind? h "hagg")) (next-site!) (extract h #:n))
                                                      (if (null? p) nil (extract (car p) #:kids)))
                                                  (plain-body body))
                                            (get rules-read)))))))
      (begin
        (set extra-rules nil) (set globals-done #t)
        ;; Constants given on the command line are over the program's: `name=term`.
        (loop each g-eff ((l strings (if first given nil))) unit
          (if (null? l) #u
              (let* ((at (string-search (car l) "=" 0))
                     (ss (if (< at 0) nil (read-program (string-append "(const " (substring (car l) 0 at) " " (substring (car l) (+ at 1) (string-length (car l))) ")")))))
                (begin
                  (if (and (pair? ss) (kind? (car ss) "const"))
                      ;; (a bare name as the value is that name: `-c mode=fast`)
                      (let ((v (if (kind? (part (car ss) 0) "var") (list (sym-id (extract (part (car ss) 0) #:s) #f)) (values (part (car ss) 0) nil))))
                        (if (pair? v) (set consts (cons (product (#:name (extract (car ss) #:s)) (#:value (car v))) (get consts))) #u))
                      (fail! (string-append "a constant should be given as name=value: " (car l))))
                  (each (cdr l))))))
        ;; The program's constants first (a rule may use one given after it). One given on the command line
        ;; is kept; one given twice in the program is an error (as ratso has it).
        (let ((n-given (length (get consts))))
        (loop each g-eff ((l nodes (if first program nil))) unit
          (if (null? l) #u
              (let ((s (car l)))
                (begin
                  (if (kind? s "const")
                      (let ((v (values (with-constants (part s 0)) nil))
                            ;; where it is among the constants so far (-1: nowhere): before `n-given`, the command line's
                            (at (loop in spin ((c (listof const acyclic) (get consts)) (i int 0)) int
                                  (cond ((null? c) -1) ((string=? (extract (car c) #:name) (extract s #:s)) i) (else (in (cdr c) (+ i 1)))))))
                        (cond ((null? v) (fail! (string-append "the constant " (extract s #:s) " has no value")))
                              ((< at 0) (set consts (append (get consts) (list (product (#:name (extract s #:s)) (#:value (car v)))))))
                              ((>= at n-given) (fail! (string-append "redefinition of constant: " (extract s #:s))))
                              (else #u)))
                      #u)
                  (each (cdr l)))))))
        ;; The statements: those of the whole program the first time; the rules (and what is like them) of
        ;; this part, which begins at `#program part(...)` and ends at the next `#program`. The part's
        ;; parameters are constants while it is made ground.
        (loop each g-eff ((l nodes program) (in bool (string=? which "base"))) unit
          (if (null? l) #u
              (let* ((s (car l)) (k (extract s #:k)))
                (if (string=? k "program")
                    (let ((here (string=? (extract s #:s) which)))
                      (begin
                        (if here
                            (loop bind g-eff ((names nodes (loop keep spin ((ks nodes (extract s #:kids))) nodes
                                                              (cond ((null? ks) nil) ((kind? (car ks) "at") (keep (cdr ks))) (else (cons (car ks) (keep (cdr ks)))))))
                                              (vs ints params)) unit
                              (if (or (null? names) (null? vs)) #u
                                  (begin
                                    (if (loop in spin ((c (listof const acyclic) (get consts))) bool
                                          (cond ((null? c) #f) ((string=? (extract (car c) #:name) (extract (car names) #:s)) #t) (else (in (cdr c)))))
                                        #u
                                        (begin (set consts (cons (product (#:name (extract (car names) #:s)) (#:value (car vs))) (get consts)))
                                               (set bound-params (+ (get bound-params) 1))))
                                    (bind (cdr names) (cdr vs)))))
                            #u)
                        (each (cdr l) here)))
                (begin
                  (cond ((string=? k "const") #u)
                        ((string=? k "showsig")
                         (if first
                             (begin (set show-given #t)
                                    (set shown (cons (product (#:name (extract s #:s)) (#:arity (extract s #:n)) (#:neg (kind? (part s 0) "neg"))) (get shown))))
                             #u))
                        ((string=? k "shownothing") (set show-given #t))
                        ((string=? k "project")
                         (if first (set projected (cons (product (#:name (extract s #:s)) (#:arity (extract s #:n)) (#:neg #f)) (get projected))) #u))
                        ((string=? k "sysinclude")
                         (if (string=? (extract s #:s) "incmode") #u (fail! (string-append "(include " (extract s #:s) ") is not known (incmode is)"))))
                        ((not in) #u)
                        ((string=? k "rule")
                         ;; A pool in a head makes several rules. Not in a choice's element (or a head
                         ;; aggregate's): there it makes several elements of the one choice, whose bounds
                         ;; are of all of them (`1 { a(1;2) } 1` chooses one of a(1), a(2)).
                         (let* ((h (part s 0))
                                (h2 (if (or (kind? h "choice") (kind? h "hagg"))
                                        (mk (extract h #:k) (extract h #:s) (extract h #:n)
                                            (loop each spin ((l nodes (extract h #:kids))) nodes
                                              (cond ((null? l) nil)
                                                    ((or (kind? (car l) "cond") (kind? (car l) "helem")) (append (alternatives (car l)) (each (cdr l))))
                                                    (else (cons (car l) (each (cdr l)))))))
                                        h)))
                           (do-each g-eff (hs nodes (alternatives h2))
                             (rule! (car hs) (extract (part s 1) #:kids)))))
                        ((string=? k "weak") (rule! (mk "weak" "" 0 (list (part s 1))) (extract (part s 0) #:kids)))
                        ((string=? k "minimize")
                         (loop each g-eff ((ms nodes (extract s #:kids))) unit
                           (if (or (null? ms) (not (kind? (car ms) "melem"))) #u
                               (begin (rule! (mk "weak" "" (extract s #:n) (list (part (car ms) 0))) (extract (part (car ms) 1) #:kids))
                                      (each (cdr ms))))))
                        ((string=? k "showterm")
                         (begin (set show-given #t) (rule! (mk "showterm" "" 0 (list (part s 0))) (extract (part s 1) #:kids))))
                        ((string=? k "external") (rule! (mk "external" "" 0 (list (part s 0))) (extract (part s 1) #:kids)))
                        ((string=? k "error") (fail! (string-append "parse error: " (extract s #:s))))
                        (else (fail! (string-append "`" k "` is not taken"))))
                  (each (cdr l) in))))))
        (set rules-read (reverse (append (get extra-rules) (get rules-read))))
        ;; The predicates in the order of what they need (Tarjan's components of "a rule's head predicate
        ;; needs every predicate the rule names": a component is met after those it needs). Each
        ;; component's rules are instantiated again and again until a round derives nothing new; then its
        ;; predicates are finished. Rules with no head predicate (constraints, costs, what is shown) are last.
        (let* ((all-rules (get rules-read))
               ;; each rule's body's code, compiled, or none
               (fns (the (ref (listof code-or-none acyclic) @al) (new (the (listof code-or-none acyclic) nil))))
               (tried (the (ref bool @al) (new #f)))
               ;; Each rule's plans for the rounds after the first ("rounds", below), and whether it has
               ;; any (1): if not (0), it is instantiated whole in every round.
               (plans (the (arrayof (listof plan acyclic) @al) (make-array (max 1 (length all-rules)) (the (listof plan acyclic) nil))))
               (semi (the ivec (make-array (max 1 (length all-rules)) 0)))
               (nvars-of (lambda ((r nodes))
                           (letrec ((most (subr spin (node int) int)
                                      (lambda (x m)
                                        (loop kids spin ((k nodes (extract x #:kids)) (m int (if (= (extract x #:c) 5) (max m (extract x #:n)) m))) int
                                          (if (null? k) m (kids (cdr k) (most (car k) m)))))))
                             (loop each spin ((ns nodes r) (m int 0)) int (if (null? ns) m (each (cdr ns) (most (car ns) m)))))))
               ;; The bodies that can be are made code, all compiled at once (a compiling costs much the same
               ;; whatever it compiles: some 17 ms). Done when a rule is about to be much work, once.
               (body-code-of (lambda ((lits nodes) (nvars int) (head node)) (body-code lits nvars #f head)))
               (compile! (lambda ()
                           (begin
                             (set tried #t)
                             (let* (;; the plans that have code, and (in the same order) their code
                                    (vps (the (ref (listof plan acyclic) @al) (new (the (listof plan acyclic) nil))))
                                    (vcodes (the (ref (listof datum acyclic) @al) (new (the (listof datum acyclic) nil))))
                                    (planned
                                     (loop each g-eff ((l (listof nodes acyclic) all-rules) (i int 0)) unit
                                       (if (null? l) #u
                                           (begin
                                             (do-each g-eff (p (listof plan acyclic) (array-ref plans i))
                                               (if (extract (car p) #:whole) #u
                                                         (let ((c (body-code (cons (extract (car p) #:lit) (extract (car p) #:rest)) (nvars-of (car l)) #t (car (car l)))))
                                                           (if (null? c) #u (begin (set vps (cons (car p) (get vps))) (set vcodes (cons (car c) (get vcodes))))))))
                                             (each (cdr l) (+ i 1))))))
                                    (codes (loop each g-eff ((l (listof nodes acyclic) all-rules)) (listof (listof datum acyclic) acyclic)
                                (if (null? l) nil
                                    (let ((c (if (null? (cdr (car l))) (the (listof datum acyclic) nil)
                                                 (body-code-of (ordered (cdr (car l)) nil)
                                                            (letrec ((most (subr spin (node int) int)
                                                                       (lambda (x m)
                                                                         (loop kids spin ((k nodes (extract x #:kids)) (m int (if (= (extract x #:c) 5) (max m (extract x #:n)) m))) int
                                                                           (if (null? k) m (kids (cdr k) (most (car k) m)))))))
                                                              (loop each spin ((ns nodes (car l)) (m int 0)) int (if (null? ns) m (each (cdr ns) (most (car ns) m)))))
                                                            (car (car l))))))
                                      (cons c (each (cdr l)))))))
                       (flat (loop each spin ((c (listof (listof datum acyclic) acyclic) codes)) (listof datum acyclic)
                               (cond ((null? c) nil) ((null? (car c)) (each (cdr c))) (else (cons (car (car c)) (each (cdr c))))))))
                  (if (or (null? flat) (not (string=? (get trouble) ""))) #u
                      (stage rt pure (listof rulefn acyclic) (the datum (cons 'list (append (get vcodes) flat)))
                        (p (set fns (loop pair g-eff ((c (listof (listof datum acyclic) acyclic) codes)
                                                      (f (listof rulefn acyclic)
                                                         (loop give g-eff ((ps (listof plan acyclic) (get vps)) (f (listof rulefn acyclic) (p))) (listof rulefn acyclic)
                                                           (if (null? ps) f (begin (set (extract (car ps) #:fn) (car f)) (give (cdr ps) (cdr f)))))))
                                          (listof code-or-none acyclic)
                                      (cond ((null? c) nil)
                                            ((null? (car c)) (cons (the code-or-none #f) (pair (cdr c) f)))
                                            (else (cons (the code-or-none (car f)) (pair (cdr c) (cdr f))))))))
                        (why (fail! (string-append "the code made for a rule's body was refused (a fault of alibi's): " (extract why #:message))))))))))
               ;; How many ways `body` might be tried: the product of how many atoms its positive literals
               ;; have to choose from (more than `limit` is `limit`).
               ;; (An atom with an argument that has a value by then, a variable of an atom before it or a
               ;; number, is found by an index: counted as the square root of its predicate's atoms.)
               (work (lambda ((body nodes) (limit int))
                       (loop each g-eff ((l nodes body) (n int 1) (seen nodes nil)) int
                         (cond ((or (null? l) (>= n limit)) (min n limit))
                               ((and (= (extract (car l) #:c) 14) (= (extract (car l) #:n) 0))
                                (let* ((a (part (car l) 0))
                                       (all (max 1 (length (get (domain-of (atom-key a))))))
                                       (by-index (loop any spin ((k nodes (extract (atom-term a) #:kids))) bool
                                                   (cond ((null? k) #f)
                                                         ((= (extract (car k) #:c) 1) #t)
                                                         ((and (= (extract (car k) #:c) 5)
                                                               (loop in spin ((v nodes seen)) bool
                                                                 (cond ((null? v) #f) ((= (extract (car v) #:n) (extract (car k) #:n)) #t) (else (in (cdr v))))))
                                                          #t)
                                                         (else (any (cdr k)))))))
                                  (each (cdr l)
                                        (* n (if by-index (loop root spin ((r int 1)) int (if (>= (* r r) all) r (root (+ r 1)))) all))
                                        (vars-of a seen))))
                               (else (each (cdr l) n seen))))))
               ;; a rule's head predicates: of its head's atoms that are derived
               (head-keys (lambda ((h node))
                            (let ((k (extract h #:k)))
                              (cond ((string=? k "disj")
                                     (loop each spin ((l nodes (extract h #:kids))) strings
                                       (cond ((null? l) nil)
                                             ((and (kind? (part (car l) 0) "pred") (= (extract (part (car l) 0) #:n) 0)) (cons (atom-key (part (part (car l) 0) 0)) (each (cdr l))))
                                             (else (each (cdr l))))))
                                    ((string=? k "choice")
                                     (loop each spin ((l nodes (extract h #:kids))) strings
                                       (cond ((null? l) nil)
                                             ((and (kind? (car l) "cond") (kind? (part (car l) 0) "pred")) (cons (atom-key (part (part (car l) 0) 0)) (each (cdr l))))
                                             (else (each (cdr l))))))
                                    ((string=? k "hagg")
                                     (loop each spin ((l nodes (extract h #:kids))) strings
                                       (cond ((null? l) nil)
                                             ((and (kind? (car l) "helem") (kind? (part (car l) 1) "pred")) (cons (atom-key (part (part (car l) 1) 0)) (each (cdr l))))
                                             (else (each (cdr l))))))
                                    ((string=? k "external") (list (atom-key (part h 0))))
                                    (else nil)))))
               ;; the predicates, each a number: those any rule names
               (names (the (ref strings @al) (new (the strings nil))))
               (number-of-key (lambda ((key string))
                                (let ((found (loop find spin ((l strings (get names)) (i int (- (length (get names)) 1))) int
                                               (cond ((null? l) -1) ((string=? (car l) key) i) (else (find (cdr l) (- i 1)))))))
                                  (if (>= found 0) found (begin (set names (cons key (get names))) (- (length (get names)) 1))))))
               ;; each rule: its head predicates' numbers, and those of everything it names
               (heads-of (map-each g-eff (l (listof nodes acyclic) all-rules) (listof ints acyclic)
                           (map-each g-eff (k strings (head-keys (car (car l)))) ints (number-of-key (car k)))))
               (named-by (map-each g-eff (l (listof nodes acyclic) all-rules) (listof ints acyclic)
                           (map-each g-eff (k strings (loop lits spin ((b nodes (car l)) (acc strings nil)) strings (if (null? b) acc (lits (cdr b) (keys-in (car b) acc))))) ints
                                       (number-of-key (car k)))))
               (n (length (get names)))
               (deps (the (arrayof ints @al) (make-array (max n 1) (the ints nil))))
               (index (the ivec (make-array (max n 1) -1)))
               (low (the ivec (make-array (max n 1) 0)))
               (on-stack (the ivec (make-array (max n 1) 0)))
               (comp (the ivec (make-array (max n 1) -1)))
               (stack (the (ref ints @al) (new (the ints nil))))
               (counter (the (ref int @al) (new 0)))
               (comps (the (ref int @al) (new 0))))
          (begin
            (loop each g-eff ((hs (listof ints acyclic) heads-of) (ns (listof ints acyclic) named-by)) unit
              (if (null? hs) #u
                  (begin
                    (do-each g-eff (l ints (car hs))
                      (array-set! deps (car l) (append (car ns) (array-ref deps (car l)))))
                    (each (cdr hs) (cdr ns)))))
            (letrec ((strong (subr g-eff (int) unit)
                       (lambda (v)
                         (begin
                           (array-set! index v (get counter)) (array-set! low v (get counter)) (set counter (+ (get counter) 1))
                           (set stack (cons v (get stack))) (array-set! on-stack v 1)
                           (loop each g-eff ((ws ints (array-ref deps v))) unit
                             (if (null? ws) #u
                                 (let ((w (car ws)))
                                   (begin
                                     (cond ((< (array-ref index w) 0)
                                            (begin (strong w) (array-set! low v (min (array-ref low v) (array-ref low w)))))
                                           ((= (array-ref on-stack w) 1) (array-set! low v (min (array-ref low v) (array-ref index w))))
                                           (else #u))
                                     (each (cdr ws))))))
                           (if (= (array-ref low v) (array-ref index v))
                               (begin
                                 (loop pop g-eff () unit
                                   (let ((w (car (get stack))))
                                     (begin
                                       (set stack (cdr (get stack))) (array-set! on-stack w 0) (array-set! comp w (get comps))
                                       (if (= w v) #u (pop)))))
                                 (set comps (+ (get comps) 1)))
                               #u)))))
              (loop each g-eff ((v int 0)) unit
                (if (>= v n) #u (begin (if (< (array-ref index v) 0) (strong v) #u) (each (+ v 1))))))
            ;; Rounds. A component's first round instantiates each of its rules whole. A later round need
            ;; only find what the round before it made possible: a rule holds anew only with an atom of the
            ;; component that is new (or newly a fact) among its body's positive literals. So for each such
            ;; literal the rule has a plan: that literal with the new atoms, the others with all. (What two
            ;; plans both find is written once: `emit!`.) That is so of a rule whose head is plain atoms and
            ;; whose body is atoms and comparisons; a rule with an aggregate, a conditional literal or a
            ;; choice ranges over atoms, and is instantiated whole in every round, as before.
            (loop each g-eff ((l (listof nodes acyclic) all-rules) (hs (listof ints acyclic) heads-of) (i int 0)) unit
              (if (null? l) #u
                  (let* ((head (car (car l))) (body (cdr (car l)))
                         (c (if (null? (car hs)) (get comps) (array-ref comp (car (car hs)))))
                         (comp-of-key (lambda ((key string))
                                        (loop find g-eff ((ks strings (get names)) (j int (- n 1))) int
                                          (cond ((null? ks) -1) ((string=? (car ks) key) (array-ref comp j)) (else (find (cdr ks) (- j 1)))))))
                         (head-ok (and (string=? (extract head #:k) "disj")
                                       (loop all spin ((k nodes (extract head #:kids))) bool
                                         (cond ((null? k) #t)
                                               ((and (null? (cdr (extract (car k) #:kids))) (kind? (part (car k) 0) "pred") (= (extract (part (car k) 0) #:n) 0))
                                                (all (cdr k)))
                                               (else #f)))))
                         (body-ok (loop all spin ((b nodes body)) bool
                                    (cond ((null? b) #t)
                                          ((let ((bc (extract (car b) #:c)))
                                             (or (= bc 15) (= bc 16) (= bc 17) (and (= bc 14) (null? (cdr (extract (part (car b) 0) #:kids))))))
                                           (all (cdr b)))
                                          (else #f)))))
                    (begin
                      (if (and head-ok body-ok)
                          (begin
                            (array-set! semi i 1)
                            (array-set! plans i
                              (loop lits g-eff ((b nodes body) (j int 0)) (listof plan acyclic)
                                (cond ((null? b) nil)
                                      ((and (= (extract (car b) #:c) 14) (= (extract (car b) #:n) 0) (= (comp-of-key (atom-key (part (car b) 0))) c))
                                       (let* ((x (car b)) (a (part x 0))
                                              (rest (loop drop spin ((r nodes body) (k int j)) nodes (if (= k 0) (cdr r) (cons (car r) (drop (cdr r) (- k 1))))))
                                              (e0 (loop bind spin ((v nodes (vars-of x nil)) (e env nil)) env
                                                    (if (null? v) e (bind (cdr v) (cons (product (#:v (extract (car v) #:n)) (#:s 0)) e)))))
                                              (whole (bound? (atom-term a) nil)))
                                         (cons (product (#:lit x) (#:rest (if whole (the nodes nil) (ordered rest e0))) (#:dom (domain-rec (atom-key a))) (#:whole whole)
                                                        (#:fn (the (ref code-or-none @al) (new (the code-or-none #f)))))
                                               (lits (cdr b) (+ j 1)))))
                                      (else (lits (cdr b) (+ j 1)))))))
                          #u)
                      (each (cdr l) (cdr hs) (+ i 1))))))
            ;; What this part's rules derive is not finished (whatever earlier parts made of it).
            (do-each g-eff (hs (listof ints acyclic) heads-of)
              (do-each g-eff (l ints (car hs))
                      (set (extract (domain-rec (loop nth spin ((ks strings (get names)) (i int (- n 1))) string
                                                        (cond ((null? ks) "") ((= i (car l)) (car ks)) (else (nth (cdr ks) (- i 1))))))
                                          #:done)
                                 #f)))
            ;; Component by component: its rules to the end, then its predicates are finished.
            (loop phase g-eff ((c int 0)) unit
              (if (or (> c (get comps)) (not (string=? (get trouble) ""))) #u
                  (begin
                    (let ((doms (loop each g-eff ((ks strings (get names)) (i int (- n 1))) (listof domain acyclic)
                                  (cond ((null? ks) nil)
                                        ((= (array-ref comp i) c) (cons (domain-rec (car ks)) (each (cdr ks) (- i 1))))
                                        (else (each (cdr ks) (- i 1))))))
                          (fns-of (lambda ((i int))
                                    (loop nth spin ((fs (listof code-or-none acyclic) (get fns)) (i int i)) code-or-none
                                      (cond ((null? fs) #f) ((= i 0) (car fs)) (else (nth (cdr fs) (- i 1))))))))
                     (begin
                      (loop round g-eff ((first bool #t)) unit
                        (begin
                          (set changed #f)
                          ;; What the round before derived is what this one starts from; and it gathers its own.
                          (set serial (+ (get serial) 1))
                          (do-each g-eff (d (listof domain acyclic) doms)
                            (begin
                                  (set (extract (car d) #:delta) (if first (the ints nil) (get (extract (car d) #:new))))
                                  (set (extract (car d) #:new) nil)))
                          (loop each g-eff ((l (listof nodes acyclic) all-rules) (hs (listof ints acyclic) heads-of) (i int 0)) unit
                            (if (or (null? l) (not (string=? (get trouble) ""))) #u
                                (begin
                                  ;; (a rule with no head predicate is of the stage after the last component)
                                  (if (= (if (null? (car hs)) (get comps) (array-ref comp (car (car hs)))) c)
                                      (begin
                                        (if (and (not (get tried)) (or (= (get compiling) 2) (and (= (get compiling) 1) (>= (work (cdr (car l)) 20000) 20000)))) (compile!) #u)
                                        (if (or first (= (array-ref semi i) 0))
                                            (ground-rule (car (car l)) (cdr (car l)) (fns-of i) nil)
                                            (do-each g-eff (p (listof plan acyclic) (array-ref plans i))
                                              (cond ((null? (get (extract (extract (car p) #:dom) #:delta))) #u)
                                                          ((extract (car p) #:whole) (ground-rule (car (car l)) (cdr (car l)) (fns-of i) nil))
                                                          (else (ground-rule (car (car l)) (cdr (car l)) #f (list (car p))))))))
                                      #u)
                                  (each (cdr l) (cdr hs) (+ i 1)))))
                          (if (and (get changed) (string=? (get trouble) "")) (round #f) #u)))
                      ;; (nothing of them is news to whatever is made ground after)
                      (do-each g-eff (d (listof domain acyclic) doms)
                        (begin (set (extract (car d) #:delta) nil) (set (extract (car d) #:new) nil)))))
                    (loop each g-eff ((ks strings (get names)) (i int (- n 1))) unit
                      (if (null? ks) #u
                          (begin (if (= (array-ref comp i) c) (set (extract (domain-rec (car ks)) #:done) #t) #u) (each (cdr ks) (- i 1)))))
                    (phase (+ c 1)))))))
        ;; The rules that waited for every round: an `and` definition's atom, if all its literals.
        (loop each g-eff ((i int 0)) unit
          (if (>= i (get def-count)) #u
              (let ((d (array-ref (get defs) i)))
                (begin
                  (if (string=? (extract d #:fun) "and")
                      (emit! (list (extract d #:head)) #f
                             (loop lits spin ((l gelems (get (extract d #:elems)))) ints
                               (if (null? l) nil (append (extract (car l) #:cond) (lits (cdr l))))))
                      #u)
                  (each (+ i 1))))))
        ;; The part's parameters are constants no more.
        (set consts (loop drop spin ((c (listof const acyclic) (get consts)) (k int (get bound-params))) (listof const acyclic)
                      (if (or (null? c) (= k 0)) c (drop (cdr c) (- k 1)))))))))

"A whole program (with no parts but base) made ground: `ground-part!` of base."
(define* ground! (subr g-eff (nodes strings) unit) (lambda (program given) (ground-part! program "base" nil given)))
