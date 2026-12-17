;;; control.fx: alibi as a library, for a program that grounds and solves in steps of its own choosing
;;; ("multi-shot" solving). It is ratso's control.rs (clingo's `Control` object), as FX-26 procedures:
;;;
;;;   (control-reset! consts)            a new, empty program; `consts`: name=value texts, over the program's own
;;;   (control-add! part params text)    program text (alibi's notation) added to a part: `(program step t)`
;;;                                      forms within the text change the part, as in a file
;;;   (control-ground! part args)        that part made ground, its parameters the terms `args`, against all
;;;                                      that is ground so far
;;;   (control-assign-external! t v)     the external atom that is term t is, from now: not so, so, or either
;;;   (control-release-external! t)      it is external no more, for good (so only if a rule says so)
;;;   (control-solve!)                   ready to answer for what is ground and assigned now
;;;   (control-next!)                    the next answer set, or none
;;;   (control-each-answer! most f)      f of each answer set (at most `most`; 0: all), f a procedure of the
;;;                                      caller's with whatever effect the caller's has
;;;   (control-more?)                    whether there may be another
;;;   (answer-shown answer clingo?)      what an answer shows, written
;;;
;;; What the types say:
;;;   - A `term` (a number, a name, a function of terms) and an `atom` (of the ground program) are types of
;;;     their own, which only this file makes and takes apart (`define-generative`): inside they are the
;;;     grounder's numbers, and outside neither can be given where the other is wanted, nor a number where
;;;     either is. (`term-number`, `term-name`, `term-apply` make terms; `atom-term` is an atom's.)
;;;   - What can go wrong is a result to be looked at (`outcome`: done, or refused and why), not a text that
;;;     is empty when nothing did; an external's value is one of three cases by name (`truth`).
;;;   - `control-each-answer!` is of any effect its caller's procedure has (a `poly` over an effect): the
;;;     procedure may write the caller's own state, print, or leave by a continuation of the caller's, and
;;;     the call's effect is the grounder's and solver's and that.
;;; There is one program at a time for each making of these modules: the grounder's and the solver's state
;;; are the modules' own. A host that makes the modules twice has two programs (tests/control/host.fx does).
;;;
;;; As in clingo and ratso: a part made ground is not made ground again when later parts add atoms (rules
;;; see what there was when they were instantiated); an external atom that is assigned nothing is not so.
;;; Unlike ratso, the solver is kept from one `control-solve!` to the next (solve.fx, `solve-keep!`) when
;;; what was added changes nothing it was made of. Parts are made ground one call at a time: ratso's
;;; `ground` takes several at once and orders their rules together.
;;;
;;; alibi's incremental mode (main.fx) is a client of this; tests/control/ has another.

(module-parameters ((m-sym (load-moduleof "symbol.fx") #:unqualified)
                    (m-read (load-moduleof "read.fx") #:unqualified)
                    (m-ground (load-moduleof "ground.fx" m-sym m-read) #:unqualified)
                    (m-solve (load-moduleof "solve.fx" m-sym m-read m-ground) #:unqualified)))

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop map-each)))

"What these do: the grounder's and the solver's state used."
(define-effect control-eff (maxeff solve-eff stage))

"A ground term, and an atom of the ground program: each a type of its own outside this file."
(define-generative term int #:seal as-term #:unseal term-symbol)
(define-generative atom int #:seal as-atom #:unseal atom-number)
(define-type terms (listof term acyclic))
(define-type atoms (listof atom acyclic))
"What was asked was done; or was refused, and why."
(define-type outcome (sumof (#:done unit) (#:refused string)))
"What an external atom is: not so, so, or either (as an answer has it)."
(define-type truth (sumof (#:not-so unit) (#:so unit) (#:either unit)))
"An answer set (its atoms that are so), or none."
(define-type answer (sumof (#:none unit) (#:answer atoms)))

(hide (define* outcome-of (subr pure (string) outcome) (lambda (why) (if (string=? why "") (sum #:done #u) (sum #:refused why)))))
(hide (define* symbols-of (subr spin (terms) ints) (lambda (l) (map-each spin (l terms l) ints (term-symbol (car l))))))
(hide (define* atoms-of (subr spin (ints) atoms) (lambda (l) (map-each spin (l ints l) atoms (as-atom (car l))))))
(hide (define* numbers-of (subr spin (atoms) ints) (lambda (l) (map-each spin (l atoms l) ints (atom-number (car l))))))

"The term that is a number; that is a name (`#:ann`); and that is a function `name` of terms (with no name: a
tuple of them)."
(define* term-number (subr control-eff (int) term) (lambda (n) (as-term (sym-num n))))
(define* term-name (subr control-eff (string) term) (lambda (name) (as-term (sym-id name #f))))
(define* term-apply (subr control-eff (string terms) term) (lambda (name args) (as-term (sym-fun name (symbols-of args) #f))))
"A term written: as clingo writes it, or as alibi does."
(define* term-text (subr control-eff (term bool) string) (lambda (t clingo) (if clingo (sym-clingo (term-symbol t)) (sym-text (term-symbol t)))))
"The term an atom is."
(define* atom-term (subr control-eff (atom) term) (lambda (a) (as-term (atom-symbol (atom-number a)))))

;; The statements added, in order; the constants given; what each external atom assigned is (by its
;; symbol: 0, 1 or 2); the symbols released; and what was refused at the last `control-solve!`.
(hide (define-type assigned (productof (#:sym int) (#:truth int))))
(hide (define statements (ref nodes @al) (new nil)))
(hide (define given (ref strings @al) (new nil)))
(hide (define assignments (ref (listof assigned acyclic) @al) (new nil)))
(hide (define released (ref ints @al) (new nil)))
(hide (define trouble (ref string @al) (new "")))

"A new, empty program. `consts`: constants as name=value texts (as -c gives them), which are over the
program's own `(const name value)`."
(define* control-reset! (subr control-eff (strings) unit)
  (lambda (consts)
    (begin (reset-ground!) (reset-solve!) (solve-keep! #t)
           (set statements nil) (set given consts) (set assignments nil) (set released nil) (set trouble ""))))

"Statements as read (read.fx's `read-program`, or a file's with its includes) added, as they are."
(define* control-add-statements! (subr control-eff (nodes) unit)
  (lambda (l) (set statements (append (get statements) l))))

"Program text added to the part `part` of parameters `params` (`base` has none); or refused, for what is
wrong with the text."
(define* control-add! (subr control-eff (string strings string) outcome)
  (lambda (part params text)
    (let ((stmts (read-program (string-append "(program " part
                                             (apply string-append (loop each spin ((p strings params)) strings (if (null? p) nil (cons " " (cons (car p) (each (cdr p)))))))
                                             ")\n" text))))
      (loop find control-eff ((l nodes stmts)) outcome
        (cond ((null? l) (begin (set statements (append (get statements) stmts)) (outcome-of "")))
              ((kind? (car l) "error") (outcome-of (extract (car l) #:s)))
              ((kind? (car l) "include") (outcome-of "(include \"file\") is for the caller to read: add the file's text"))
              (else (find (cdr l))))))))

"The part `part` made ground, its parameters the terms `args`, and added to what is ground; or refused."
(define* control-ground! (subr control-eff (string terms) outcome)
  (lambda (part args) (begin (ground-part! (get statements) part (symbols-of args) (get given)) (outcome-of (ground-trouble)))))

"The value of a constant of the program, if it has one."
(define* control-const (subr control-eff (string) (sumof (#:none unit) (#:some term)))
  (lambda (name) (let ((c (ground-const name))) (if (< c 0) (sum #:none #u) (sum #:some (as-term c))))))

"The external atom that is term `t` is, from the next `control-solve!`: not so (as one assigned nothing
is), so, or either, as an answer has it. (Of an atom that is not external, or has a rule, it says nothing.)"
(define* control-assign-external! (subr control-eff (term truth) unit)
  (lambda (t value)
    (let ((s (term-symbol t)) (truth (tagcase value (#:not-so u 0) (#:so u 1) (#:either u 2))))
     (set assignments (cons (product (#:sym s) (#:truth truth))
                           (loop drop spin ((l (listof assigned acyclic) (get assignments))) (listof assigned acyclic)
                             (cond ((null? l) nil) ((= (extract (car l) #:sym) s) (drop (cdr l))) (else (cons (car l) (drop (cdr l)))))))))))

"The atom that is term `t` is external no more, for good: it is so only if a rule says so, whatever it is
assigned, and whatever declares it external after."
(define* control-release-external! (subr control-eff (term) unit)
  (lambda (t) (set released (cons (term-symbol t) (get released)))))

"Ready to answer for what is ground now, under what the externals are assigned now: `control-next!` then
gives the answer sets, from the first; or refused (a program alibi does not take)."
(define* control-solve! (subr control-eff () outcome)
  (lambda ()
    (let ((free? (lambda ((s int)) (loop in spin ((l ints (get released))) bool (cond ((null? l) #t) ((= (car l) s) #f) (else (in (cdr l))))))))
      (begin
        (loop each control-eff ((l ints (get released))) unit
          (if (null? l) #u
              (let ((a (atom-of-symbol (car l)))) (begin (if (>= a 0) (ground-release-external! a) #u) (each (cdr l))))))
        (let ((of (lambda ((truth int))
                    (loop each control-eff ((l (listof assigned acyclic) (get assignments))) ints
                      (if (null? l) nil
                          (let ((a (atom-of-symbol (extract (car l) #:sym))))
                            (if (and (= (extract (car l) #:truth) truth) (>= a 0) (free? (extract (car l) #:sym)))
                                (cons a (each (cdr l)))
                                (each (cdr l)))))))))
          (begin (externals-true! (of 1)) (externals-free! (of 2))))
        (let ((r (if (string=? (ground-trouble) "") (prepare!) (ground-trouble))))
          (begin (set trouble r) (outcome-of r)))))))

"The next answer set; or none, when there are no more (or `control-solve!` refused). With something to
minimize, the next is one that costs less (solve.fx, `last-cost`)."
(define* control-next! (subr control-eff () answer)
  (lambda ()
    (let ((m (if (string=? (get trouble) "") (next-answer!) (the (listof ints acyclic) nil))))
      (if (null? m) (sum #:none #u) (sum #:answer (atoms-of (car m)))))))

"`control-solve!`, then `f` of each answer set in turn: of at most `most` (0: of all). `f` is the caller's, of
any effect: this is of that effect too. Refused if `control-solve!` is."
(define control-each-answer!
  (poly ((e effect)) (subr (maxeff control-eff e) (int (subr e (atoms) unit)) outcome))
  (plambda ((e effect))
    (lambda (most f)
      (let ((ready (control-solve!)))
        (begin
          (loop go (maxeff control-eff e) ((n int 0)) unit
            (if (and (> most 0) (>= n most)) #u
                (tagcase (control-next!)
                  (#:none u #u)
                  (#:answer a (begin (f a) (go (+ n 1)))))))
          ready)))))

"Whether there may be another answer set (#f once `control-next!` has given none)."
(define* control-more? (subr control-eff () bool) (lambda () (and (string=? (get trouble) "") (more?))))

"Whether an atom's signature is among `sigs`."
(define* of-sigs? (subr (maxeff spin (read @al)) (int (listof sig acyclic)) bool)
  (lambda (a sigs)
    (let* ((s (atom-symbol a)) (name (sym-name s)) (arity (length (sym-args s))) (neg (sym-neg? s)))
      (loop go spin ((l (listof sig acyclic) sigs)) bool
        (cond ((null? l) #f)
              ((and (string=? (extract (car l) #:name) name) (= (extract (car l) #:arity) arity) (if neg (extract (car l) #:neg) (not (extract (car l) #:neg)))) #t)
              (else (go (cdr l))))))))
"Whether an atom is to be shown: never one the grounder made up (its name begins `#`)."
(define* shown? (subr (maxeff spin (read @al)) (int) bool)
  (lambda (a)
    (cond ((char=? (string-ref (sym-name (atom-symbol a)) 0) #\#) #f)
          ((show-given?) (of-sigs? a (shown-sigs)))
          (else #t))))

;; Symbols in clingo's order, each once.
(hide (define* sorted (subr (maxeff spin (read @al)) (ints) ints)
  (lambda (l)
    (if (or (null? l) (null? (cdr l))) l
        (let* ((halves (loop split spin ((l ints l) (a ints nil) (b ints nil)) (productof (#:a ints) (#:b ints))
                         (if (null? l) (product (#:a a) (#:b b)) (split (cdr l) (cons (car l) b) a))))
               (x (sorted (extract halves #:a))) (y (sorted (extract halves #:b))))
          (loop merge (maxeff spin (read @al)) ((x ints x) (y ints y)) ints
            (cond ((null? x) y) ((null? y) x)
                  ((= (car x) (car y)) (merge x (cdr y)))
                  ((sym<? (car y) (car x)) (cons (car y) (merge x (cdr y))))
                  (else (cons (car x) (merge (cdr x) y))))))))))

;; What is shown, in clingo's order of the symbols, each once (an atom: -1 less its symbol; a term: its symbol).
(hide (define* sorted-shown (subr (maxeff spin (read @al)) (ints) ints)
  (lambda (l)
    (let ((sym (lambda ((x int)) (if (< x 0) (- -1 x) x))))
      (if (or (null? l) (null? (cdr l))) l
          (let* ((halves (loop split spin ((l ints l) (a ints nil) (b ints nil)) (productof (#:a ints) (#:b ints))
                           (if (null? l) (product (#:a a) (#:b b)) (split (cdr l) (cons (car l) b) a))))
                 (x (sorted-shown (extract halves #:a))) (y (sorted-shown (extract halves #:b))))
            (loop merge (maxeff spin (read @al)) ((x ints x) (y ints y)) ints
              (cond ((null? x) y) ((null? y) x)
                    ((= (sym (car x)) (sym (car y))) (merge x (cdr y)))
                    ((sym<? (sym (car y)) (sym (car x))) (cons (car y) (merge x (cdr y))))
                    (else (cons (car x) (merge (cdr x) y)))))))))))

"`answer-shown`, of an answer as solve.fx gives it (the atoms' numbers): for alibi's own command line."
(define* answer-texts (subr control-eff (ints bool) strings)
  (lambda (trues clingo)
    ;; (an atom is kept apart from a term shown, to be written as an atom: it is -1 less its symbol, while sorting)
    (loop each control-eff ((l ints (sorted-shown (append
                                                   (loop keep control-eff ((l ints trues)) ints
                                                     (cond ((null? l) nil) ((shown? (car l)) (cons (- -1 (atom-symbol (car l))) (keep (cdr l)))) (else (keep (cdr l)))))
                                                   (loop keep control-eff ((l (listof gshow acyclic) (ground-shows))) ints
                                                     (cond ((null? l) nil)
                                                           ((loop all control-eff ((c ints (extract (car l) #:cond))) bool
                                                              (cond ((null? c) #t) ((holds-in-answer? (car c)) (all (cdr c))) (else #f)))
                                                            (cons (extract (car l) #:sym) (keep (cdr l))))
                                                           (else (keep (cdr l))))))))) strings
      (if (null? l) nil
          (let ((s (if (< (car l) 0) (- -1 (car l)) (car l))))
            (cons (cond (clingo (sym-clingo s)) ((< (car l) 0) (sym-atom-text s)) (else (sym-text s))) (each (cdr l))))))))

"What an answer shows, each written, in clingo's order: the atoms shown, and the terms shown whose conditions
hold. `clingo`: as clingo writes them, not as alibi does. (Of the answer `control-next!` gave last: a
term shown is so by what that answer was.)"
(define* answer-shown (subr control-eff (atoms bool) strings) (lambda (a clingo) (answer-texts (numbers-of a) clingo)))
