;;; solve.fx: alibi's solver: the answer sets (stable models) of a ground
;;; program (ground.fx), by combo's SAT solver. ratso's solve.rs is the
;;; model (there on batsat):
;;;
;;;   - Clark's completion as clauses. Each atom is a variable; each
;;;     rule's body is one (the literal itself if the body is one literal).
;;;     A rule says body -> head (a disjunction: one of its heads); every
;;;     atom says atom -> one of its supports: the bodies of the rules it
;;;     heads (for a disjunction, the body with the other heads not so).
;;;   - An aggregate's atom is so exactly when its guards hold. A tuple
;;;     counts when one of its conditions holds. #count and #sum are
;;;     pseudo-Boolean sums, "the sum of the items from i on is at least
;;;     b" a variable for each (i, b) that is met; #min and #max are "the
;;;     value is w" for each weight w.
;;;   - Unfounded sets, checked in the SAT solver's theory hook when every
;;;     variable is assigned, among the atoms on a positive cycle (the
;;;     others need no check): the true ones that no rule derives from
;;;     true atoms derived before them are unfounded, and a clause (a loop
;;;     formula: one of them is false, or something outside them that
;;;     supports one is true) is given to the solver as a conflict.
;;;     An aggregate on a positive cycle is taken when it only grows with
;;;     its elements (#count, #sum of weights not negative, and no `!=`);
;;;     ratso refuses all of them, and alibi the others.
;;;   - Enumeration: after an answer set, a clause that some atom differs.
;;;   - Optimization: after an answer set, a clause that the cost is less
;;;     (by priority, the greatest first), until there is none.
;;;
;;; State: the solver and the program as it needs it, in combo's region
;;; @cb (the theory hook runs in the SAT solver, which knows only that).

(module-parameters ((m-sym (load-moduleof "symbol.fx") #:unqualified)
                    (m-read (load-moduleof "read.fx") #:unqualified)
                    (m-ground (load-moduleof "ground.fx" m-sym m-read) #:unqualified)))

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop do-each map-each)))
(hide (define sat (load-module "../combo/sat.fx")))
(hide (import sat make-solver sat-new-var! sat-add-clause! sat-solve sat-value sat-lit-value sat-lit-true? sat-set-theory! sat-sat
              t-ok t-conflict (type sat-solver theory theory-answer ivec)))

"What solving does: alibi's state read, combo's used."
(define-effect solve-eff (maxeff spin (read @al) (write @al) (alloc @al) (read @globals) (read @cb) (write @cb) (alloc @cb) (io clock)))
(hide (define-effect cb-eff (maxeff spin (read @globals) (read @cb) (write @cb) (alloc @cb) (io clock))))
(hide (define-type lists (arrayof ints @cb)))
(hide (define-type bools (arrayof bool @cb)))

;; A condition of an aggregate's tuple, for the unfounded check: its literal, and the atoms on cycles it needs.
(hide (define-type cnd (productof (#:lit int) (#:pos ints))))
;; A tuple of an aggregate: its weight and its conditions.
(hide (define-type grp (productof (#:w int) (#:conds (listof cnd acyclic)))))
(hide (define-type grps (listof grp acyclic)))
;; A pseudo-Boolean sum: literals and weights (all positive), the weights' sums from each place on, what
;; has been made for (place, bound), and what the real sum is more than this one by.
(hide (define-type memo (productof (#:b int) (#:l int))))
(hide (define-type pb (productof (#:n int) (#:lits ivec) (#:ws ivec) (#:rest ivec) (#:memo (arrayof (listof memo acyclic) @cb)) (#:offset int))))
;; A priority's costs: the sum, and its items (weight, literal) as given.
(hide (define-type item (productof (#:w int) (#:l int))))
(hide (define-type items (listof item acyclic)))
(hide (define-type level (productof (#:prio int) (#:pb pb) (#:items items))))

(hide (define solver (ref sat-solver @cb) (new (make-solver))))
(hide (define n-atoms (ref int @cb) (new 0)))
(hide (define n-rules (ref int @cb) (new 0)))
;; By rule (those with a head on a cycle; of the others, kind -1): its heads, its kind (0 a rule, 1 a
;; choice, 2 a disjunction), its body's atoms on cycles, its body's literal, each head's support.
(hide (define r-heads (ref lists @cb) (new (the lists (make-array 1 (the ints nil))))))
(hide (define r-kind (ref ivec @cb) (new (the ivec (make-array 1 -1)))))
(hide (define r-pos (ref lists @cb) (new (the lists (make-array 1 (the ints nil))))))
(hide (define r-body (ref ivec @cb) (new (the ivec (make-array 1 0)))))
(hide (define r-support (ref lists @cb) (new (the lists (make-array 1 (the ints nil))))))
;; By atom: whether it is on a positive cycle; the rules above it heads; those whose bodies need it;
;; the aggregate it is of (-1: none), below.
(hide (define relevant (ref bools @cb) (new (the bools (make-array 1 #f)))))
(hide (define a-rules (ref lists @cb) (new (the lists (make-array 1 (the ints nil))))))
(hide (define a-uses (ref lists @cb) (new (the lists (make-array 1 (the ints nil))))))
(hide (define a-agg (ref ivec @cb) (new (the ivec (make-array 1 -1)))))
;; The aggregates on cycles: each one's atom, the least its sum must be, its tuples.
(hide (define n-aggs (ref int @cb) (new 0)))
(hide (define g-head (ref ivec @cb) (new (the ivec (make-array 1 0)))))
(hide (define g-low (ref ivec @cb) (new (the ivec (make-array 1 0)))))
(hide (define g-grps (ref (arrayof grps @cb) @cb) (new (the (arrayof grps @cb) (make-array 1 (the grps nil))))))
(hide (define any-relevant (ref bool @cb) (new #f)))
(hide (define levels (ref (listof level acyclic) @cb) (new nil)))
(hide (define cost (ref ints @cb) (new nil)))
;; The atoms a clause "not this answer again" is over.
(hide (define block-atoms (ref ints @cb) (new nil)))
(hide (define ok (ref bool @cb) (new #t)))
(hide (define checks (ref int @cb) (new 0)))
(hide (define refused (ref string @cb) (new "")))
;; The external atoms to be so (the others are not, unless a rule supports them); and, when the solver is
;; kept, those that may be so or not (`externals-free!`).
(hide (define true-externals (ref ints @cb) (new nil)))
(hide (define open-externals (ref ints @cb) (new nil)))

;; Kept from one `prepare!` to the next (`solve-keep!`): the solver, and what was made of the ground program
;; so far, to which the next adds what the program has more.
(hide (define keeping (ref bool @cb) (new #f)))
;; A clause could not be added: nothing can be so, whatever is added.
(hide (define dead (ref bool @cb) (new #f)))
;; When keeping: the literal that the clauses "not this answer again" need (assumed while they are wanted;
;; 0: none yet); the external atoms no rule supports (each assumed so or not); how many elements each
;; aggregate had, and which atoms were external, at the last `prepare!`.
(hide (define sel (ref int @cb) (new 0)))
(hide (define free-externals (ref ints @cb) (new nil)))
(hide (define g-size (ref ivec @cb) (new (the ivec (make-array 1 0)))))
(hide (define a-ext (ref bools @cb) (new (the bools (make-array 1 #f)))))
;; Each atom's variable. (Variable 1 is true. With a solver made once, atom a's is a+2; one that is kept
;; has made other variables between a step's atoms and the next's.)
(hide (define avar (ref ivec @cb) (new (the ivec (make-array 1 0)))))
(hide (define* alit (subr (read @cb) (int) int) (lambda (a) (* 2 (array-ref (get avar) a)))))
(hide (define* neg (subr pure (int) int) (lambda (l) (bitwise-xor l 1))))
(hide (define true-lit int 2))
(hide (define false-lit int 3))
;; A ground body literal (3a, 3a+1 `not`, 3a+2 `not not`) as the SAT solver's.
(hide (define* blit (subr (read @cb) (int) int)
  (lambda (b) (let ((l (alit (quotient b 3)))) (if (= (remainder b 3) 1) (+ l 1) l)))))

(hide (define* clause! (subr cb-eff (ints) unit)
  (lambda (lits) (if (sat-add-clause! (get solver) lits) #u (begin (set ok #f) (set dead #t))))))
(hide (define* fresh! (subr cb-eff () int) (lambda () (* 2 (sat-new-var! (get solver))))))
(hide (define* member? (subr spin (int ints) bool)
  (lambda (x l) (loop in spin ((l ints l)) bool (cond ((null? l) #f) ((= (car l) x) #t) (else (in (cdr l))))))))

;; A literal that is so exactly when all of `lits` are.
(hide (define* all-of! (subr cb-eff (ints) int)
  (lambda (lits)
    (let ((lits (loop keep spin ((l ints lits)) ints (cond ((null? l) nil) ((= (car l) true-lit) (keep (cdr l))) (else (cons (car l) (keep (cdr l))))))))
      (cond ((null? lits) true-lit)
            ((member? false-lit lits) false-lit)
            ((null? (cdr lits)) (car lits))
            (else
             (let ((v (fresh!)))
               (begin
                 (do-each cb-eff (l ints lits) (clause! (list (neg v) (car l))))
                 (clause! (cons v (map-each spin (l ints lits) ints (neg (car l)))))
                 v))))))))
;; A literal that is so exactly when one of `lits` is.
(hide (define* any-of! (subr cb-eff (ints) int)
  (lambda (lits) (neg (all-of! (map-each spin (l ints lits) ints (neg (car l))))))))

(hide (define* ints->ivec (subr cb-eff (ints) ivec)
  (lambda (l)
    (let ((v (the ivec (make-array (max (length l) 1) 0))))
      (loop go cb-eff ((l ints l) (i int 0)) ivec (if (null? l) v (begin (array-set! v i (car l)) (go (cdr l) (+ i 1)))))))))

;; The sum of these items (weights of either sign) as a `pb`.
(hide (define* make-pb (subr cb-eff (items) pb)
  (lambda (its)
    (let* ((offset (loop go spin ((l items its) (v int 0)) int (if (null? l) v (go (cdr l) (if (< (extract (car l) #:w) 0) (+ v (extract (car l) #:w)) v)))))
           (kept (loop go spin ((l items its)) items (cond ((null? l) nil) ((= (extract (car l) #:w) 0) (go (cdr l))) (else (cons (car l) (go (cdr l)))))))
           (n (length kept))
           (lits (ints->ivec (map-each spin (l items kept) ints
                               (if (< (extract (car l) #:w) 0) (neg (extract (car l) #:l)) (extract (car l) #:l)))))
           (ws (ints->ivec (map-each spin (l items kept) ints
                             (let ((w (extract (car l) #:w))) (if (< w 0) (- 0 w) w)))))
           (rest (the ivec (make-array (+ n 1) 0))))
      (begin
        (loop go cb-eff ((i int (- n 1))) unit (if (< i 0) #u (begin (array-set! rest i (+ (array-ref rest (+ i 1)) (array-ref ws i))) (go (- i 1)))))
        (product (#:n n) (#:lits lits) (#:ws ws) (#:rest rest) (#:memo (the (arrayof (listof memo acyclic) @cb) (make-array (+ n 1) (the (listof memo acyclic) nil)))) (#:offset offset)))))))
;; A literal that is so exactly when the items of `p` from place `i` on sum to at least `b`.
(hide (define* pb-from (subr cb-eff (pb int int) int)
  (lambda (p i b)
    (cond ((<= b 0) true-lit)
          ((> b (array-ref (extract p #:rest) i)) false-lit)
          (else
           (let ((found (loop find cb-eff ((l (listof memo acyclic) (array-ref (extract p #:memo) i))) int
                          (cond ((null? l) -1) ((= (extract (car l) #:b) b) (extract (car l) #:l)) (else (find (cdr l)))))))
             (if (>= found 0) found
                 (let* ((x (array-ref (extract p #:lits) i))
                        (taken (pb-from p (+ i 1) (- b (array-ref (extract p #:ws) i))))
                        (left (pb-from p (+ i 1) b))
                        (v (fresh!)))
                   (begin
                     ;; v <-> left or (x and taken)
                     (clause! (list (neg left) v))
                     (clause! (list (neg x) (neg taken) v))
                     (clause! (list (neg v) left x))
                     (clause! (list (neg v) left taken))
                     (array-set! (extract p #:memo) i (cons (product (#:b b) (#:l v)) (array-ref (extract p #:memo) i)))
                     v)))))))))
;; A literal that is so exactly when the sum `p` stands for is at least `b`.
(hide (define* pb-geq (subr cb-eff (pb int) int) (lambda (p b) (pb-from p 0 (- b (extract p #:offset))))))
;; ... when the sum is `rel` `b`.
(hide (define* pb-rel (subr cb-eff (pb string int) int)
  (lambda (p rel b)
    (cond ((string=? rel ">=") (pb-geq p b))
          ((string=? rel ">") (pb-geq p (+ b 1)))
          ((string=? rel "<=") (neg (pb-geq p (+ b 1))))
          ((string=? rel "<") (neg (pb-geq p b)))
          ((string=? rel "=") (all-of! (list (pb-geq p b) (neg (pb-geq p (+ b 1))))))
          (else (any-of! (list (neg (pb-geq p b)) (pb-geq p (+ b 1)))))))))

;; The unfounded check, when every variable has a value: see the head of this file.
(hide (define* check (subr cb-eff (bool) theory-answer)
  (lambda (final)
    (if (or (not final) (not (get any-relevant))) (t-ok)
        (let* ((s (get solver)) (na (get n-atoms)) (nr (get n-rules)) (ng (get n-aggs))
               (heads (get r-heads)) (kind (get r-kind)) (pos (get r-pos)) (body (get r-body)) (support (get r-support))
               (uses (get a-uses)) (rules (get a-rules)) (rel (get relevant)) (agg-of (get a-agg))
               (g-heads (get g-head)) (g-lows (get g-low)) (groups (get g-grps))
               (val (lambda ((l int)) (sat-lit-true? s l)))
               (founded (the bools (make-array (max na 1) #f)))
               (missing (the ivec (make-array (max nr 1) -1)))
               (todo (the (ref ints @cb) (new (the ints nil))))
               (grew (the (ref bool @cb) (new #f)))
               ;; Atom `a` is founded (if it is so, and was not): the rules that waited for it wait for one less.
               (found! (lambda ((a int))
                         (if (and (array-ref rel a) (sat-lit-true? s (alit a)) (not (array-ref founded a)))
                             (begin
                               (array-set! founded a #t) (set grew #t)
                               (do-each cb-eff (u ints (array-ref uses a))
                                 (if (> (array-ref missing (car u)) 0)
                                           (begin (array-set! missing (car u) (- (array-ref missing (car u)) 1))
                                                  (if (= (array-ref missing (car u)) 0) (set todo (cons (car u) (get todo))) #u))
                                           #u)))
                             #u)))
               ;; Whether atom `a` is so and not founded (so: in the unfounded set, at the end).
               (loose? (lambda ((a int)) (and (array-ref rel a) (sat-lit-true? s (alit a)) (not (array-ref founded a))))))
          (begin
            (set checks (+ (get checks) 1))
            ;; Each rule whose body is so: how many of its body's atoms on cycles are not yet founded; none: it fires.
            (loop each cb-eff ((r int 0)) unit
              (if (>= r nr) #u
                  (begin
                    (if (and (>= (array-ref kind r) 0) (val (array-ref body r)))
                        (begin
                          (array-set! missing r (length (array-ref pos r)))
                          (if (null? (array-ref pos r)) (set todo (cons r (get todo))) #u))
                        #u)
                    (each (+ r 1)))))
            (loop again cb-eff () unit
              (begin
                (loop work cb-eff () unit
                  (if (null? (get todo)) #u
                      (let ((r (car (get todo))))
                        (begin
                          (set todo (cdr (get todo)))
                          ;; A disjunction supports a head only when its other heads are not so.
                          (do-each cb-eff (h ints (array-ref heads r))
                            (if (or (< (array-ref kind r) 2)
                                          (loop others cb-eff ((o ints (array-ref heads r))) bool
                                            (cond ((null? o) #t) ((and (not (= (car o) (car h))) (val (alit (car o)))) #f) (else (others (cdr o))))))
                                      (found! (car h))
                                      #u))
                          (work)))))
                ;; An aggregate is founded when the tuples founded (a condition of theirs so, and what it needs founded) are enough.
                (set grew #f)
                (loop each cb-eff ((g int 0)) unit
                  (if (>= g ng) #u
                      (begin
                        (if (and (>= (array-ref agg-of (array-ref g-heads g)) 0)
                                 (loose? (array-ref g-heads g))
                                 (>= (loop total cb-eff ((gs grps (array-ref groups g)) (v int 0)) int
                                       (if (null? gs) v
                                           (total (cdr gs)
                                                (if (loop cs cb-eff ((c (listof cnd acyclic) (extract (car gs) #:conds))) bool
                                                      (cond ((null? c) #f)
                                                            ((and (val (extract (car c) #:lit))
                                                                  (loop ps cb-eff ((p ints (extract (car c) #:pos))) bool
                                                                    (cond ((null? p) #t) ((array-ref founded (car p)) (ps (cdr p))) (else #f))))
                                                             #t)
                                                            (else (cs (cdr c)))))
                                                    (+ v (extract (car gs) #:w))
                                                    v))))
                                     (array-ref g-lows g)))
                            (found! (array-ref g-heads g))
                            #u)
                        (each (+ g 1)))))
                (if (get grew) (again) #u)))
            ;; A true atom not founded: with the others like it, an unfounded set.
            (let ((first (loop find cb-eff ((a int 0)) int (cond ((>= a na) -1) ((loose? a) a) (else (find (+ a 1)))))))
              (if (< first 0) (t-ok)
                  ;; Not `first`; or a support of one of the set from outside it: a rule that needs none of the
                  ;; set, or for an aggregate a condition (not so now) that needs none of it.
                  (t-conflict
                   (cons (neg (alit first))
                         (loop each cb-eff ((a int first) (acc ints nil)) ints
                           (if (>= a na) acc
                               (each (+ a 1)
                                     (if (not (loose? a)) acc
                                         (let ((acc (loop rs cb-eff ((rl ints (array-ref rules a)) (acc ints acc)) ints
                                                      (if (null? rl) acc
                                                          (let ((r (car rl)))
                                                            (if (loop inside cb-eff ((p ints (array-ref pos r))) bool
                                                                  (cond ((null? p) #f) ((loose? (car p)) #t) (else (inside (cdr p)))))
                                                                (rs (cdr rl) acc)
                                                                (let ((sl (loop find cb-eff ((h ints (array-ref heads r)) (sp ints (array-ref support r))) int
                                                                            (cond ((null? h) false-lit) ((= (car h) a) (car sp)) (else (find (cdr h) (cdr sp)))))))
                                                                  (rs (cdr rl) (if (or (= sl false-lit) (member? sl acc)) acc (cons sl acc))))))))))
                                           (if (< (array-ref agg-of a) 0) acc
                                               (loop gs cb-eff ((gl grps (array-ref groups (array-ref agg-of a))) (acc ints acc)) ints
                                                 (if (null? gl) acc
                                                     (gs (cdr gl)
                                                         (loop cs cb-eff ((c (listof cnd acyclic) (extract (car gl) #:conds)) (acc ints acc)) ints
                                                           (cond ((null? c) acc)
                                                                 ((or (val (extract (car c) #:lit))
                                                                      (member? (extract (car c) #:lit) acc)
                                                                      (loop inside cb-eff ((p ints (extract (car c) #:pos))) bool
                                                                        (cond ((null? p) #f) ((loose? (car p)) #t) (else (inside (cdr p))))))
                                                                  (cs (cdr c) acc))
                                                                 (else (cs (cdr c) (cons (extract (car c) #:lit) acc))))))))))))))))))))))))

;; The atoms on a positive cycle: `deps` is, for each atom, the atoms it needs. (Tarjan's components: an atom
;; is on a cycle when its component has more than it, or it needs itself.)
(hide (define* on-cycles (subr (maxeff spin (read @cb) (write @cb) (alloc @cb)) (int lists) bools)
  (lambda (na deps)
   ;; What the search keeps while it runs is in a region of its own, an arena that ends with it (`letrena`):
   ;; its type says nothing of that, only of the result made and of `deps` read.
   (letrena t
    (let ((index (the (arrayof int t) (rmake-array t (max na 1) -1)))
          (low (the (arrayof int t) (rmake-array t (max na 1) 0)))
          (on-stack (the (arrayof bool t) (rmake-array t (max na 1) #f)))
          (result (the bools (make-array (max na 1) #f)))
          (stack (the (ref ints t) (rnew t (the ints nil))))
          (counter (the (ref int t) (rnew t 0))))
      (letrec ((strong (subr (maxeff spin (read @cb) (write @cb) (alloc @cb) (read t) (write t) (alloc t)) (int) unit)
                 (lambda (v)
                   (begin
                     (array-set! index v (get counter)) (array-set! low v (get counter)) (set counter (+ (get counter) 1))
                     (set stack (cons v (get stack))) (array-set! on-stack v #t)
                     (loop each (maxeff spin (read @cb) (write @cb) (alloc @cb) (read t) (write t) (alloc t)) ((ws ints (array-ref deps v))) unit
                       (if (null? ws) #u
                           (let ((w (car ws)))
                             (begin
                               (cond ((< (array-ref index w) 0)
                                      (begin (strong w) (array-set! low v (min (array-ref low v) (array-ref low w)))))
                                     ((array-ref on-stack w) (array-set! low v (min (array-ref low v) (array-ref index w))))
                                     (else #u))
                               (each (cdr ws))))))
                     (if (= (array-ref low v) (array-ref index v))
                         ;; v's component: what is on the stack down to v.
                         (let ((alone (= (car (get stack)) v)))
                           (begin
                             (if (and alone (member? v (array-ref deps v))) (array-set! result v #t) #u)
                             (loop pop (maxeff spin (read @cb) (write @cb) (alloc @cb) (read t) (write t) (alloc t)) () unit
                               (let ((w (car (get stack))))
                                 (begin
                                   (set stack (cdr (get stack))) (array-set! on-stack w #f)
                                   (if alone #u (array-set! result w #t))
                                   (if (= w v) #u (pop)))))))
                         #u)))))
        (begin
          (loop each (maxeff spin (read @cb) (write @cb) (alloc @cb) (read t) (write t) (alloc t)) ((v int 0)) unit
            (if (>= v na) #u (begin (if (< (array-ref index v) 0) (strong v) #u) (each (+ v 1)))))
          result)))))))

"The clauses of the ground program made (after `ground!`). What it
refuses, if anything (\"\": nothing)."
(define* prepare! (subr solve-eff () string)
  (lambda ()
    (let* ((na (ground-atoms)) (rules (ground-rules)) (nr (length rules)) (aggs (ground-aggs)) (ng (length aggs))
           ;; what there was at the last `prepare!` (nothing, after `reset-solve!`)
           (na0 (get n-atoms)) (nr0 (get n-rules)) (ng0 (get n-aggs))
           (heads (the lists (make-array (max nr 1) (the ints nil))))
           (kind (the ivec (make-array (max nr 1) -1)))
           (pos (the lists (make-array (max nr 1) (the ints nil))))
           (body (the ivec (make-array (max nr 1) 0)))
           (support (the lists (make-array (max nr 1) (the ints nil))))
           (by-head (the lists (make-array (max na 1) (the ints nil))))
           (uses (the lists (make-array (max na 1) (the ints nil))))
           (supports (the lists (make-array (max na 1) (the ints nil))))
           (agg-of (the ivec (make-array (max na 1) -1)))
           (agg-head? (the bools (make-array (max na 1) #f)))
           (g-heads (the ivec (make-array (max ng 1) 0)))
           (g-lows (the ivec (make-array (max ng 1) 0)))
           (groups (the (arrayof grps @cb) (make-array (max ng 1) (the grps nil))))
           (deps (the lists (make-array (max na 1) (the ints nil))))
           ;; the atoms positive in ground literals
           (positive (lambda ((b ints)) (loop lits spin ((x ints b)) ints
                                          (cond ((null? x) nil) ((= (remainder (car x) 3) 0) (cons (quotient (car x) 3) (lits (cdr x)))) (else (lits (cdr x)))))))
           (sat-lits (lambda ((b ints)) (map-each solve-eff (x ints b) ints (blit (car x))))))
      (begin
        ;; What each atom needs, positively: the bodies of its rules, the conditions of its aggregate.
        (loop each solve-eff ((l grules rules)) unit
          (if (null? l) #u
              (let ((ps (positive (extract (car l) #:body))))
                (begin
                  (do-each solve-eff (h ints (extract (car l) #:heads))
                    (array-set! deps (car h) (append ps (array-ref deps (car h)))))
                  (each (cdr l))))))
        (loop each solve-eff ((l (listof gagg acyclic) aggs)) unit
          (if (null? l) #u
              (let ((h (extract (car l) #:head)))
                (begin
                  (array-set! agg-head? h #t)
                  (do-each solve-eff (e gelems (extract (car l) #:elems))
                    (array-set! deps h (append (positive (extract (car e) #:cond)) (array-ref deps h))))
                  (each (cdr l))))))
        (let* ((rel (on-cycles na deps))
               ;; Whether what the program has more can be added to the solver kept: if nothing made
               ;; before is changed by it. No rule since is of an atom there was (an atom is so only if one
               ;; of its rules' bodies is: said once, of the rules there were); no aggregate there was has
               ;; more elements, and none since is of an atom there was; no atom there was is newly on a
               ;; cycle, or newly external; and there is nothing to minimize.
               (more (and (get keeping) (> na0 0) (>= na na0) (>= nr nr0) (>= ng ng0) (string=? (get refused) "") (null? (ground-minimize))
                          (loop all solve-eff ((l grules rules) (r int 0)) bool
                            (cond ((null? l) #t)
                                  ((< r nr0) (all (cdr l) (+ r 1)))
                                  ((loop old spin ((h ints (extract (car l) #:heads))) bool (cond ((null? h) #f) ((< (car h) na0) #t) (else (old (cdr h))))) #f)
                                  (else (all (cdr l) (+ r 1)))))
                          (loop all solve-eff ((l (listof gagg acyclic) aggs) (g int 0)) bool
                            (cond ((null? l) #t)
                                  ((< g ng0) (if (= (length (extract (car l) #:elems)) (array-ref (get g-size) g)) (all (cdr l) (+ g 1)) #f))
                                  ((< (extract (car l) #:head) na0) #f)
                                  (else (all (cdr l) (+ g 1)))))
                          (loop all solve-eff ((a int 0)) bool
                            (cond ((>= a na0) #t)
                                  ((not (if (array-ref rel a) (array-ref (get relevant) a) (not (array-ref (get relevant) a)))) #f)
                                  ((and (atom-external? a) (not (array-ref (get a-ext) a))) #f)
                                  (else (all (+ a 1)))))))
               ;; If not: a new solver, of the whole program.
               (anew (if (or more (= na0 0)) #u
                         (begin (set solver (make-solver)) (set dead #f) (set sel 0) (set free-externals nil))))
               (a0 (if more na0 0)) (r0 (if more nr0 0)) (g0 (if more ng0 0))
               (av (the ivec (make-array (+ na 1) 0)))
               (sizes (the ivec (make-array (max ng 1) 0)))
               (exts (the bools (make-array (max na 1) #f)))
               (upto (lambda ((n int) (f (subr solve-eff (int) unit))) (loop c solve-eff ((i int 0)) unit (if (>= i n) #u (begin (f i) (c (+ i 1)))))))
               (s (get solver)))
          (begin
            (set ok (not (get dead)))
            ;; What was made of the rules, atoms and aggregates there were is kept.
            (if more
                (begin
                  (upto nr0 (lambda ((i int))
                              (begin (array-set! heads i (array-ref (get r-heads) i)) (array-set! kind i (array-ref (get r-kind) i))
                                     (array-set! pos i (array-ref (get r-pos) i)) (array-set! body i (array-ref (get r-body) i))
                                     (array-set! support i (array-ref (get r-support) i)))))
                  (upto na0 (lambda ((i int))
                              (begin (array-set! by-head i (array-ref (get a-rules) i)) (array-set! uses i (array-ref (get a-uses) i))
                                     (array-set! agg-of i (array-ref (get a-agg) i)) (array-set! av i (array-ref (get avar) i)))))
                  (upto ng0 (lambda ((i int))
                              (begin (array-set! g-heads i (array-ref (get g-head) i)) (array-set! g-lows i (array-ref (get g-low) i))
                                     (array-set! groups i (array-ref (get g-grps) i))))))
                #u)
            ;; An atom that was external with no rule, and is external no more (it was released), is not so
            ;; from now: said once, and it is assumed nothing of.
            (if more
                (upto na0 (lambda ((i int))
                            (if (and (array-ref (get a-ext) i) (not (atom-external? i)) (member? i (get free-externals)))
                                (begin
                                  (clause! (list (neg (alit i))))
                                  (set free-externals (loop drop solve-eff ((l ints (get free-externals))) ints
                                                        (cond ((null? l) nil) ((= (car l) i) (drop (cdr l))) (else (cons (car l) (drop (cdr l))))))))
                                #u)))
                #u)
            (loop each solve-eff ((l (listof gagg acyclic) aggs) (g int 0)) unit
              (if (null? l) #u (begin (array-set! sizes g (length (extract (car l) #:elems))) (each (cdr l) (+ g 1)))))
            (upto na (lambda ((i int)) (array-set! exts i (atom-external? i))))
            (set g-size sizes) (set a-ext exts)
            (set n-atoms na) (set n-rules nr)
            (set relevant rel)
            (set any-relevant (loop any solve-eff ((a int 0)) bool (cond ((>= a na) #f) ((array-ref rel a) #t) (else (any (+ a 1))))))
            ;; Variable 1 is true; then the atoms' variables (of the atoms there were not).
            (if more #u (begin (sat-new-var! s) #u))
            (loop each solve-eff ((a int a0)) unit (if (>= a na) #u (begin (array-set! av a (sat-new-var! s)) (each (+ a 1)))))
            (set avar av)
            (if more #u (clause! (list true-lit)))
            (loop each solve-eff ((l grules rules) (r int 0)) unit
              (if (null? l) #u
                  (let* ((rule (car l)) (hs (extract rule #:heads)))
                    (begin
                      (if (< r r0) #u
                      (if (null? hs) (clause! (map-each solve-eff (x ints (extract rule #:body)) ints (neg (blit (car x)))))
                          (let* ((b (all-of! (sat-lits (extract rule #:body))))
                                 (disj (and (not (extract rule #:choice)) (pair? (cdr hs))))
                                 ;; each head's support
                                 (sp (map-each solve-eff (h ints hs) ints
                                       (if disj
                                                     (all-of! (cons b (loop others solve-eff ((o ints hs)) ints
                                                                        (cond ((null? o) nil) ((= (car o) (car h)) (others (cdr o))) (else (cons (neg (alit (car o))) (others (cdr o))))))))
                                                     b))))
                            (begin
                              (cond ((extract rule #:choice) #u)
                                    (disj (clause! (cons (neg b) (map-each solve-eff (h ints hs) ints (alit (car h))))))
                                    (else (clause! (list (neg b) (alit (car hs))))))
                              (loop each solve-eff ((h ints hs) (x ints sp)) unit
                                (if (null? h) #u
                                    (begin (array-set! supports (car h) (cons (car x) (array-ref supports (car h)))) (each (cdr h) (cdr x)))))
                              ;; (ratso's limit: a disjunction with two heads on cycles is not head-cycle-free.)
                              (if (and disj (> (loop count solve-eff ((h ints hs) (n int 0)) int (if (null? h) n (count (cdr h) (if (array-ref rel (car h)) (+ n 1) n)))) 1))
                                  (set refused "unsupported: disjunctive rule whose heads share a positive cycle (not head-cycle-free)")
                                  #u)
                              ;; For the unfounded check, if a head is on a cycle.
                              (if (loop any solve-eff ((h ints hs)) bool (cond ((null? h) #f) ((array-ref rel (car h)) #t) (else (any (cdr h)))))
                                  (let ((ps (loop keep solve-eff ((p ints (positive (extract rule #:body)))) ints
                                              (cond ((null? p) nil) ((array-ref rel (car p)) (cons (car p) (keep (cdr p)))) (else (keep (cdr p)))))))
                                    (begin
                                      (array-set! heads r hs) (array-set! pos r ps) (array-set! body r b) (array-set! support r sp)
                                      (array-set! kind r (cond ((extract rule #:choice) 1) (disj 2) (else 0)))
                                      (do-each solve-eff (p ints ps)
                                        (if (member? r (array-ref uses (car p))) #u (array-set! uses (car p) (cons r (array-ref uses (car p))))))
                                      (do-each solve-eff (h ints hs)
                                        (array-set! by-head (car h) (cons r (array-ref by-head (car h)))))))
                                  #u)))))
                      (each (cdr l) (+ r 1))))))
            ;; Aggregates: the atom is so exactly when every guard holds.
            (loop each solve-eff ((l (listof gagg acyclic) aggs) (g int 0)) unit
              (cond ((null? l) #u)
                    ((< g g0) (each (cdr l) (+ g 1)))
                    (else
                  (let* ((agg (car l)) (head (extract agg #:head)) (fun (extract agg #:fun))
                         ;; its tuples, each once
                         (tuples (loop each solve-eff ((e gelems (extract agg #:elems)) (acc ints nil)) ints
                                   (cond ((null? e) (reverse acc)) ((member? (extract (car e) #:tuple) acc) (each (cdr e) acc)) (else (each (cdr e) (cons (extract (car e) #:tuple) acc))))))
                         (conds-of (lambda ((t int))
                                     (loop each solve-eff ((e gelems (extract agg #:elems))) (listof cnd acyclic)
                                       (cond ((null? e) nil)
                                             ((= (extract (car e) #:tuple) t)
                                              (cons (product (#:lit (all-of! (sat-lits (extract (car e) #:cond))))
                                                             (#:pos (loop keep solve-eff ((p ints (positive (extract (car e) #:cond)))) ints
                                                                      (cond ((null? p) nil) ((array-ref rel (car p)) (cons (car p) (keep (cdr p)))) (else (keep (cdr p)))))))
                                                    (each (cdr e))))
                                             (else (each (cdr e)))))))
                         (sum? (or (string=? fun "count") (string=? fun "sum") (string=? fun "sum+")))
                         ;; each tuple: its weight as a number (for a sum), and its conditions
                         (gs (loop each solve-eff ((t ints tuples)) grps
                               (if (null? t) nil
                                   (let ((w (if (null? (sym-args (car t))) -1 (car (sym-args (car t))))))
                                     (cons (product (#:w (cond ((string=? fun "count") 1)
                                                               ((and sum? (>= w 0) (sym-num? w)) (if (and (string=? fun "sum+") (< (sym-num-value w) 0)) 0 (sym-num-value w)))
                                                               (else 0)))
                                                    (#:conds (conds-of (car t))))
                                           (each (cdr t)))))))
                         ;; each tuple's literal: that it counts
                         (lits (map-each solve-eff (gl grps gs) ints
                                 (any-of! (map-each spin (c (listof cnd acyclic) (extract (car gl) #:conds)) ints (extract (car c) #:lit)))))
                         (guard-lits
                          (if sum?
                              (let ((p (make-pb (loop each spin ((gl grps gs) (ls ints lits)) items
                                                  (if (null? gl) nil (cons (product (#:w (extract (car gl) #:w)) (#:l (car ls))) (each (cdr gl) (cdr ls))))))))
                                (loop each solve-eff ((gd gguards (extract agg #:guards))) ints
                                  (if (null? gd) nil
                                      (let ((b (extract (car gd) #:bound)) (r (extract (car gd) #:rel)))
                                        (cons (if (sym-num? b) (pb-rel p r (sym-num-value b))
                                                  ;; a sum is a number: against what is not one, the order of the kinds decides
                                                  (let ((c (sym-compare (sym-num 0) b)))
                                                    (if (cond ((string=? r "=") (= c 0)) ((string=? r "!=") (not (= c 0))) ((string=? r "<") (< c 0))
                                                              ((string=? r "<=") (<= c 0)) ((string=? r ">") (> c 0)) (else (>= c 0)))
                                                        true-lit false-lit)))
                                              (each (cdr gd)))))))
                              ;; #min, #max: the value is the least (greatest) weight of a tuple that counts; #sup (#inf) if none does.
                              (let* ((min? (string=? fun "min"))
                                     ;; the weights, each once: least first for #min, greatest first for #max
                                     (ws (loop each solve-eff ((t ints tuples) (acc ints nil)) ints
                                           (if (null? t) acc
                                               (let ((w (if (null? (sym-args (car t))) -1 (car (sym-args (car t))))))
                                                 (each (cdr t) (if (or (< w 0) (member? w acc)) acc
                                                                   (loop ins solve-eff ((l ints acc)) ints
                                                                     (cond ((null? l) (list w))
                                                                           ((if min? (sym<? w (car l)) (sym<? (car l) w)) (cons w l))
                                                                           (else (cons (car l) (ins (cdr l))))))))))))
                                     (some-of (lambda ((w int))
                                                (any-of! (loop each solve-eff ((t ints tuples) (ls ints lits)) ints
                                                           (cond ((null? t) nil)
                                                                 ((and (pair? (sym-args (car t))) (= (car (sym-args (car t))) w)) (cons (car ls) (each (cdr t) (cdr ls))))
                                                                 (else (each (cdr t) (cdr ls))))))))
                                     (compare (lambda ((r string) (v int) (b int))
                                                (let ((c (sym-compare v b)))
                                                  (cond ((string=? r "=") (= c 0)) ((string=? r "!=") (not (= c 0))) ((string=? r "<") (< c 0))
                                                        ((string=? r "<=") (<= c 0)) ((string=? r ">") (> c 0)) (else (>= c 0))))))
                                     ;; for each weight in order, "the value is it": some tuple of it counts and none before it does;
                                     ;; and at the end, "none counts"
                                     (cases (loop each solve-eff ((l ints ws) (none int true-lit)) items
                                              (if (null? l) (list (product (#:w (if min? (sym-sup) (sym-inf))) (#:l none)))
                                                  (let ((some (some-of (car l))))
                                                    (cons (product (#:w (car l)) (#:l (all-of! (list none some))))
                                                          (each (cdr l) (all-of! (list none (neg some))))))))))
                                (map-each solve-eff (gd gguards (extract agg #:guards)) ints
                                  (any-of! (loop cs solve-eff ((c items cases)) ints
                                                       (cond ((null? c) nil)
                                                             ((compare (extract (car gd) #:rel) (extract (car c) #:w) (extract (car gd) #:bound)) (cons (extract (car c) #:l) (cs (cdr c))))
                                                             (else (cs (cdr c))))))))))
                         (rhs (all-of! guard-lits)))
                    (begin
                      (clause! (list (neg (alit head)) rhs))
                      (clause! (list (alit head) (neg rhs)))
                      (array-set! g-heads g head)
                      ;; On a cycle: for the unfounded check, if it only grows with its tuples; else refused.
                      (if (array-ref rel head)
                          (let ((grows (and sum?
                                            (loop all spin ((gl grps gs)) bool (cond ((null? gl) #t) ((< (extract (car gl) #:w) 0) #f) (else (all (cdr gl)))))
                                            (loop all solve-eff ((gd gguards (extract agg #:guards))) bool
                                              (cond ((null? gd) #t) ((or (string=? (extract (car gd) #:rel) "!=") (not (sym-num? (extract (car gd) #:bound)))) #f) (else (all (cdr gd))))))))
                            (if (not grows) (set refused "unsupported: aggregate involved in positive recursion (and not one that only grows with its elements)")
                                (begin
                                  (array-set! agg-of head g) (array-set! groups g gs)
                                  ;; the least the sum must be (if no guard says: any sum will do)
                                  (array-set! g-lows g
                                              (loop low solve-eff ((gd gguards (extract agg #:guards)) (v int -1000000000000)) int
                                                (if (null? gd) v
                                                    (let ((r (extract (car gd) #:rel)) (b (sym-num-value (extract (car gd) #:bound))))
                                                      (low (cdr gd) (cond ((or (string=? r ">=") (string=? r "=")) (max v b)) ((string=? r ">") (max v (+ b 1))) (else v))))))))))
                          #u)
                      (each (cdr l) (+ g 1)))))))
            (set n-aggs ng)
            (set r-heads heads) (set r-kind kind) (set r-pos pos) (set r-body body) (set r-support support)
            (set a-rules by-head) (set a-uses uses) (set a-agg agg-of) (set g-head g-heads) (set g-low g-lows) (set g-grps groups)
            ;; An atom (not an aggregate's) is so only if one of its supports is. (An external atom with none: not so.)
            (loop each solve-eff ((a int a0)) unit
              (if (>= a na) #u
                  (begin
                    (cond ((array-ref agg-head? a) #u)
                          ;; (when the solver is kept, whether such an atom is so is assumed at each solving)
                          ((and (get keeping) (atom-external? a) (null? (array-ref supports a))) (set free-externals (cons a (get free-externals))))
                          ((and (atom-external? a) (null? (array-ref supports a)) (loop in solve-eff ((l ints (get true-externals))) bool (cond ((null? l) #f) ((= (car l) a) #t) (else (in (cdr l))))))
                           (clause! (list (alit a))))
                          (else (clause! (cons (neg (alit a)) (array-ref supports a)))))
                    (each (+ a 1)))))
            ;; Classical negation: not both p and -p.
            (loop each solve-eff ((a int a0)) unit
              (if (>= a na) #u
                  (let ((sy (atom-symbol a)))
                    (begin
                      (if (sym-neg? sy)
                          (let ((o (atom-of-symbol (sym-flip sy)))) (if (>= o 0) (clause! (list (neg (alit a)) (neg (alit o)))) #u))
                          ;; (and p with a -p there was)
                          (if (and more (= (sym-tag sy) tag-fun))
                              (let ((o (atom-of-symbol (sym-flip sy)))) (if (and (>= o 0) (< o a0)) (clause! (list (neg (alit a)) (neg (alit o)))) #u))
                              #u))
                      (each (+ a 1))))))
            ;; What costs: by priority (the greatest first), each (weight, tuple) once, when any of its conditions holds.
            (let* ((ms (ground-minimize))
                   (prios (loop each solve-eff ((m (listof gmin acyclic) ms) (acc ints nil)) ints
                            (if (null? m) acc
                                (let ((p (extract (car m) #:prio)))
                                  (each (cdr m) (if (member? p acc) acc
                                                    (loop ins spin ((l ints acc)) ints
                                                      (cond ((null? l) (list p)) ((> p (car l)) (cons p l)) (else (cons (car l) (ins (cdr l))))))))))))
                   (level-of (lambda ((p int))
                               (let ((its (loop each solve-eff ((m (listof gmin acyclic) ms) (done (listof gmin acyclic) nil)) items
                                            (cond ((null? m) nil)
                                                  ((or (not (= (extract (car m) #:prio) p))
                                                       (loop in spin ((d (listof gmin acyclic) done)) bool
                                                         (cond ((null? d) #f)
                                                               ((and (= (extract (car d) #:weight) (extract (car m) #:weight)) (= (extract (car d) #:tuple) (extract (car m) #:tuple))) #t)
                                                               (else (in (cdr d))))))
                                                   (each (cdr m) done))
                                                  (else
                                                   (cons (product (#:w (extract (car m) #:weight))
                                                                  (#:l (any-of! (loop same solve-eff ((x (listof gmin acyclic) m)) ints
                                                                                  (cond ((null? x) nil)
                                                                                        ((and (= (extract (car x) #:prio) p) (= (extract (car x) #:weight) (extract (car m) #:weight))
                                                                                              (= (extract (car x) #:tuple) (extract (car m) #:tuple)))
                                                                                         (cons (all-of! (sat-lits (extract (car x) #:cond))) (same (cdr x))))
                                                                                        (else (same (cdr x))))))))
                                                         (each (cdr m) (cons (car m) done))))))))
                                 (product (#:prio p) (#:pb (make-pb its)) (#:items its))))))
              (set levels (map-each solve-eff (p ints prios) (listof level acyclic) (level-of (car p)))))
            ;; (Answers are told apart by the atoms that are not facts: a fact is so in all of them.)
            (set block-atoms (loop each solve-eff ((a int (- na 1)) (acc ints nil)) ints (if (< a 0) acc (each (- a 1) (if (atom-fact? a) acc (cons a acc))))))
            ;; When the solver is kept, the clauses "not this answer again" of this solving need a literal
            ;; of their own, assumed for now: the last one's is not so from now, and those clauses with it.
            (if (get keeping)
                (begin (if (> (get sel) 0) (clause! (list (neg (get sel)))) #u) (set sel (fresh!)))
                #u)
            (sat-set-theory! s (product (#:check check) (#:backtrack (lambda ((n int)) #u))))
            (get refused)))))))

"Everything forgotten: a new solver, for another ground program."
(define* reset-solve! (subr cb-eff () unit)
  (lambda ()
    (begin (set solver (make-solver)) (set ok #t) (set refused "") (set levels nil) (set cost nil) (set any-relevant #f)
           (set block-atoms nil) (set true-externals nil) (set open-externals nil) (set n-aggs 0) (set n-atoms 0) (set n-rules 0)
           (set dead #f) (set sel 0) (set free-externals nil))))
"Whether `prepare!` keeps the solver: then a `prepare!` after another (with no `reset-solve!` between) adds
to the solver what the ground program has more, if that changes nothing made before (and makes all anew if
it does); the external atoms that are so can be said anew before each; and the answers found before are
answers again."
(define* solve-keep! (subr (write @cb) (bool) unit) (lambda (on) (set keeping on)))
"These external atoms (of `#external`) are to be so: said before `prepare!`."
(define* externals-true! (subr (maxeff spin (read @cb) (write @cb) (alloc @cb)) (ints) unit)
  (lambda (atoms) (set true-externals (map-each (maxeff spin (alloc @cb)) (l ints atoms) ints (car l)))))

"These external atoms may be so or not, as an answer has it (when the solver is kept: `solve-keep!`). Said
before `prepare!`, as `externals-true!`."
(define* externals-free! (subr (maxeff spin (read @cb) (write @cb) (alloc @cb)) (ints) unit)
  (lambda (atoms) (set open-externals (map-each (maxeff spin (alloc @cb)) (l ints atoms) ints (car l)))))

"Answers are to differ in these atoms (for `--project`): not in any atom."
(define* project-on! (subr (write @cb) (ints) unit) (lambda (atoms) (set block-atoms atoms)))

"Whether there is something to minimize; and the cost of the last answer, by priority (the greatest first)."
(define* optimizing? (subr (read @cb) () bool) (lambda () (pair? (get levels))))
(define* last-cost (subr (read @cb) () ints) (lambda () (get cost)))

"The next answer set: its atoms that are so (in the order the grounder
made them), in a list of one; or no list, when there are no more. When
there is something to minimize, the next is one that costs less."
(define* next-answer! (subr solve-eff () (listof ints acyclic))
  (lambda ()
    (if (not (get ok)) nil
        (let ((s (get solver)) (na (get n-atoms)))
          (if (not (= (sat-solve s (if (get keeping)
                                       (cons (get sel)
                                             (loop each solve-eff ((l ints (get free-externals))) ints
                                               (cond ((null? l) nil)
                                                     ((member? (car l) (get true-externals)) (cons (alit (car l)) (each (cdr l))))
                                                     ((member? (car l) (get open-externals)) (each (cdr l)))
                                                     (else (cons (neg (alit (car l))) (each (cdr l)))))))
                                       nil))
                      sat-sat))
              (begin (set ok #f) nil)
              (let ((trues (loop each solve-eff ((a int (- na 1)) (acc ints nil)) ints
                             (if (< a 0) acc (each (- a 1) (if (sat-value s (array-ref (get avar) a)) (cons a acc) acc))))))
                (begin
                  (if (null? (get levels))
                      ;; Not this one again: some atom differs.
                      (clause! (loop each solve-eff ((l ints (get block-atoms))) ints
                                 (if (null? l) (if (get keeping) (list (neg (get sel))) nil)
                                     (cons (if (sat-value s (array-ref (get avar) (car l))) (neg (alit (car l))) (alit (car l))) (each (cdr l))))))
                      ;; Its cost; and from now, less: at the first priority, or the same there and less after.
                      (let ((costs (map-each solve-eff (l (listof level acyclic) (get levels)) ints
                                     (loop total solve-eff ((it items (extract (car l) #:items)) (v int 0)) int
                                                 (if (null? it) v (total (cdr it) (if (sat-lit-value s (extract (car it) #:l)) (+ v (extract (car it) #:w)) v)))))))
                        (begin
                          (set cost costs)
                          (clause! (list (loop better solve-eff ((l (listof level acyclic) (get levels)) (c ints costs)) int
                                           (let ((less (neg (pb-geq (extract (car l) #:pb) (car c)))))
                                             (if (null? (cdr l)) less
                                                 (any-of! (list less (all-of! (list (neg (pb-geq (extract (car l) #:pb) (+ (car c) 1))) (better (cdr l) (cdr c))))))))))))))
                  (list trues))))))))

"Whether ground literal `b` holds in the last answer."
(define* holds-in-answer? (subr (read @cb) (int) bool)
  (lambda (b) (let ((v (sat-value (get solver) (array-ref (get avar) (quotient b 3))))) (if (= (remainder b 3) 1) (not v) v))))

"Whether there may be more answer sets (#f once the solver has said not)."
(define* more? (subr (read @cb) () bool) (lambda () (get ok)))
"How many times the unfounded check ran."
(define* unfounded-checks (subr (read @cb) () int) (lambda () (get checks)))
