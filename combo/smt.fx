;;; smt.fx: an SMT solver context, combo's interface for programs that link
;;; it in (lockpick's `(lockpick smt)`):
;;;   (define c (make-smt))
;;;   (smt-assert! c term)                 ; terms from term.fx, bv.fx, arith.fx
;;;   (smt-push! c) ... (smt-pop! c)
;;;   (smt-check c assumption-terms)       ; sat-sat, sat-unsat or sat-unknown
;;;   (smt-value c term)                   ; after sat: its value
;;;
;;; The assertion stack is kept with activation literals: each level above 0
;;; has a SAT variable a, and an assertion t made at that level is added as
;;; the clauses of a -> t. A check assumes the activation literals of the
;;; levels in force. Popping a level adds the unit clause (not a), which
;;; satisfies its clauses for good (they are deleted at the next
;;; simplification), and also every clause learnt from them. The other
;;; learnt clauses stay. Literals given to terms stay too: the clauses that
;;; define them are unguarded, and hold at every level.

(module-parameters ((m-sat (load-moduleof "sat.fx") #:unqualified) (m-rat (load-moduleof "rat.fx") #:unqualified)
                    (m-term (load-moduleof "term.fx" m-sat m-rat) #:unqualified)
                    (m-bv (load-moduleof "bv.fx" m-sat m-rat m-term) #:unqualified)
                    (m-arith (load-moduleof "arith.fx" m-sat m-rat m-term) #:unqualified)
                    (m-eval (load-moduleof "eval.fx" m-sat m-rat m-term) #:unqualified)
                    (m-simplex (load-moduleof "simplex.fx" m-sat m-rat) #:unqualified)
                    (m-blast (load-moduleof "blast.fx" m-sat m-rat m-term m-bv m-arith m-eval m-simplex) #:unqualified)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))

(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member?))

"A level above 0: its activation literal, and its assertions, newest first."
(define-type smt-frame (productof (#:act int) (#:assertions (ref ints @cb))))
(define-type smt
  (productof
   (#:solver sat-solver) (#:blaster blaster)
   (#:frames (ref (listof smt-frame acyclic) @cb))     ; innermost first
   (#:base (ref ints @cb))                         ; level 0's assertions, newest first
   (#:has-model (ref bool @cb))
   (#:failed (ref ints @cb))
   (#:reason (ref string @cb))
   (#:timeout (ref int @cb))                       ; milliseconds, or -1
   (#:check-models (ref bool @cb))
   ;; What went wrong inside the last check (\"\": nothing): a model that
   ;; does not satisfy an assertion is combo's bug.
   (#:problem (ref string @cb))))

(define* make-smt (subr cb-eff () smt)
  (lambda ()
    (let ((s (make-solver)))
      (product (#:solver s) (#:blaster (make-blaster s))
               (#:frames (new (the (listof smt-frame acyclic) nil))) (#:base (new (the ints nil)))
               (#:has-model (new #f)) (#:failed (new (the ints nil))) (#:reason (new "unknown"))
               (#:timeout (new -1)) (#:check-models (new #t)) (#:problem (new ""))))))

(hide (define* smt-solver (subr pure (smt) sat-solver) (lambda (c) (extract c #:solver))))
(hide (define* smt-level (subr (read @cb) (smt) int) (lambda (c) (list-length (get (extract c #:frames))))))
(define* smt-timeout (subr (read @cb) (smt) int) (lambda (c) (get (extract c #:timeout))))
(define* smt-set-timeout! (subr (write @cb) (smt int) unit) (lambda (c ms) (set (extract c #:timeout) ms)))
(define* smt-set-check-models! (subr (write @cb) (smt bool) unit) (lambda (c b) (set (extract c #:check-models) b)))
(define* smt-model-available? (subr (read @cb) (smt) bool) (lambda (c) (get (extract c #:has-model))))
(define* smt-reason-unknown (subr (read @cb) (smt) string) (lambda (c) (get (extract c #:reason))))
(hide (define* smt-failed-assumptions (subr (read @cb) (smt) ints) (lambda (c) (get (extract c #:failed)))))
(define* smt-problem (subr (read @cb) (smt) string) (lambda (c) (get (extract c #:problem))))
(define* smt-stats (subr (read @cb) (smt) (listof stat acyclic)) (lambda (c) (sat-stats (extract c #:solver))))

"The assertions in force, oldest first."
(hide (define* smt-assertions (subr cb-eff (smt) ints)
  (lambda (c)
    (let-fields c ((base #:base) (frames #:frames)) (loop go cb-eff ((fs (listof smt-frame acyclic) (get frames)) (acc ints nil)) ints
      (if (null? fs) (the ints (append (reverse (get base)) acc))
          (go (cdr fs) (the ints (append (reverse (get (extract (car fs) #:assertions))) acc)))))))))

"Assert a Boolean term."
(define* smt-assert! (subr cb-eff (smt int) unit)
  (lambda (c t)
    (let-fields c ((has-model #:has-model) (base #:base) (blaster #:blaster) (c-frames #:frames)) (let ((frames (get c-frames)))
      (begin
        (set has-model #f)
        (if (null? frames)
            (begin (set base (cons t (get base))) (blast-assert! blaster t 0))
            (let ((f (car frames)))
              (let-fields f ((assertions #:assertions) (act #:act)) (begin (set assertions (cons t (get assertions)))
                     (blast-assert! blaster t act))))))))))

(define* smt-push! (subr cb-eff (smt) unit)
  (lambda (c)
    (let-fields c ((frames #:frames) (solver #:solver)) (let ((a (make-lit (sat-new-var! solver) #f)))
      (set frames (cons (product (#:act a) (#:assertions (the (ref ints @cb) (new (the ints nil))))) (get frames)))))))

"Pop a level (there is one)."
(define* smt-pop! (subr cb-eff (smt) unit)
  (lambda (c)
    (let-fields c ((frames #:frames) (has-model #:has-model) (solver #:solver)) (let ((a (extract (car (get frames)) #:act)))
      (begin (set frames (cdr (get frames)))
             (set has-model #f)
             (sat-add-clause! solver (list (lit-neg a)))
             #u)))))

"The literals of -bound <= x <= bound for each integer variable (none if
`bound` is -1)."
(hide (define* box-lits (subr cb-eff (blaster int) ints)
  (lambda (b bound)
    (if (< bound 0) nil
        (loop go cb-eff ((ts ints (blaster-int-terms b)) (acc ints nil)) ints
          (if (null? ts) acc
              (let* ((hi (blast-bool! b (mk-le (car ts) (num-int bound int-sort))))
                     (lo (blast-bool! b (mk-ge (car ts) (num-int (- 0 bound) int-sort)))))
                (go (cdr ts) (cons hi (cons lo acc))))))))))

"Check the assertions in force, with the Boolean terms `assumptions`
assumed too: sat-sat, sat-unsat or sat-unknown.

With integer variables, branch and bound may wander off without end where
they are unbounded. So the check is first made with every integer variable
assumed to be in [-B, B], for B = 2^8 and 2^16, and only then without
bounds: an answer sat, or unsat with no bound among the failed
assumptions, is the answer. No cuts in the first box: there branch and
bound soon ends, and cuts (valid, but with growing coefficients) led a
fuzzed formula away from its small solutions."
(define* smt-check (subr cb-eff (smt ints) int)
  (lambda (c assumptions)
    (let-fields c ((has-model #:has-model) (c-failed #:failed) (problem #:problem) (timeout #:timeout) (solver #:solver) (blaster #:blaster) (frames #:frames)) (let* ((s solver) (b blaster)
           (alits (blast-list! b assumptions))
           (acts (reverse (loop go cb-eff ((fs (listof smt-frame acyclic) (get frames))) ints
                            (if (null? fs) nil (cons (extract (car fs) #:act) (go (cdr fs))))))))
      (begin
        (set has-model #f)
        (set c-failed nil)
        (set problem "")
        (sat-set-deadline! s (if (< (get timeout) 0) -1 (+ (now-ns) (* (get timeout) 1000000))))
        (loop go cb-eff ((bounds ints (if (null? (blaster-int-terms b)) (list -1) (list 256 65536 -1)))) int
          (begin
            (if (blaster-has-simplex? b) (simplex-set-cuts! (blaster-simplex b) (not (= (car bounds) 256))) #u)
            (let* ((blits (box-lits b (car bounds)))
                   (answer (sat-solve s (the ints (append acts (the ints (append alits blits)))))))
              (if (and (= answer sat-unsat) (>= (car bounds) 0)
                       (let ((failed (sat-final-conflict s)))
                         (loop any cb-eff ((ls ints blits)) bool
                           (and (pair? ls) (or (member? (car ls) failed =) (any (cdr ls)))))))
                  (go (cdr bounds))
                  (finish-check! c answer assumptions alits))))))))))

(hide (define* finish-check! (subr cb-eff (smt int ints ints) int)
  (lambda (c answer assumptions alits)
    (let-fields c ((has-model #:has-model) (check-models #:check-models) (c-failed #:failed) (reason #:reason) (timeout #:timeout) (solver #:solver) (blaster #:blaster)) (let ((s solver) (b blaster))
      (begin
        (cond ((= answer sat-sat)
               (begin (set has-model #t)
                      (if (get check-models) (check-model c (the ints (append assumptions (smt-assertions c)))) #u)))
              ((= answer sat-unsat)
               (let ((failed (sat-final-conflict s)))
                 (set c-failed
                      (loop go cb-eff ((ts ints assumptions) (ls ints alits)) ints
                        (cond ((null? ts) nil)
                              ((member? (car ls) failed =) (cons (car ts) (go (cdr ts) (cdr ls))))
                              (else (go (cdr ts) (cdr ls))))))))
              (else (set reason (if (< (get timeout) 0) "unknown" "timeout"))))
        answer))))))

"Every term must be true in the model: if not, combo has a bug, said by
`smt-problem`."
(hide (define* check-model (subr cb-eff (smt ints) unit)
  (lambda (c terms)
    (if (null? terms) #u
        (if (rat-true? (smt-value c (car terms)))
            (check-model c (cdr terms))
            (set (extract c #:problem) "combo: internal error: the model does not satisfy an assertion"))))))

"The value of a term in the model of the last check (which was sat):
Bool 1 or 0, integers for Int and bitvectors, rationals for Real."
(define* smt-value (subr cb-eff (smt int) rat)
  (lambda (c t) (eval-term t (lambda ((v int)) (blaster-var-value (extract c #:blaster) v)))))
