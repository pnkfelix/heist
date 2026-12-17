;;; host.fx: a program that uses alibi as a library (../../control.fx): it adds program text in parts,
;;; makes parts ground when it chooses, sets external atoms, and solves again and again. Its five cases are
;;; ratso's own tests of its `Control` (tests/control_api.rs, at 89fda00e81), the programs in alibi's
;;; notation, with what ratso's tests expect. Then alibi's own: asking twice gives the same answers; a
;;; procedure of this program's is given each answer, and writes this program's own state; it leaves the
;;; answers early by a continuation; and two programs are held at once, the modules made twice.
;;;   cd alibi/tests/control && ../../../fixpt/target/release/fixpt run host.fx
(define m-sym ((load-module "../../symbol.fx")))
(define m-read ((load-module "../../read.fx")))
(define m-ground ((load-module "../../ground.fx") m-sym m-read))
(define m-solve ((load-module "../../solve.fx") m-sym m-read m-ground))
(define m-control ((load-module "../../control.fx") m-sym m-read m-ground m-solve))

;; What this program does: what the library does (whatever that is: its own name for it), and writing out,
;; its own state (@mine), and leaving by its own continuation (a prompt at @mine).
(define-effect host-eff (maxeff (select m-control control-eff) (io stdout) (read @mine) (write @mine) (alloc @mine) (goto @mine) (comefrom @mine)))
(define-type term (select m-control term))
(define-type atoms (select m-control atoms))
(define-type strings (listof string acyclic))

(define say (subr host-eff (string) unit) (lambda (s) (tagcase (write-out (string-append s "\n")) (#:done u #u) (#:failed e #u))))
(define joined (subr host-eff (strings string) string)
  (lambda (l sep)
    (letrec ((go (subr host-eff (strings bool) string)
               (lambda (l first) (if (null? l) "" (string-append (if first "" sep) (car l) (go (cdr l) #f))))))
      (go l #t))))
(define insert (subr host-eff (string strings) strings)
  (lambda (x l) (cond ((null? l) (list x)) ((string<? x (car l)) (cons x l)) (else (cons (car l) (insert x (cdr l)))))))

;; Every answer set of what is ground now, each as clingo writes what it shows, in order: "{a e}{b}".
(define answers (subr host-eff () string)
  (lambda ()
    (tagcase (m-control::control-solve!)
      (#:refused why (string-append "refused: " why))
      (#:done u
        (letrec ((go (subr host-eff (strings) strings)
                   (lambda (acc)
                     (tagcase (m-control::control-next!)
                       (#:none u acc)
                       (#:answer a (go (insert (string-append "{" (joined (m-control::answer-shown a #t) " ") "}") acc)))))))
          (joined (go nil) ""))))))

(define failures (ref int @mine) (new 0))
(define expect (subr host-eff (string string string) unit)
  (lambda (what got wanted)
    (if (string=? got wanted) (say (string-append "ok   " what))
        (begin (set failures (+ (get failures) 1)) (say (string-append "FAIL " what ": " got " (wanted " wanted ")"))))))
(define added (subr host-eff ((select m-control outcome)) unit)
  (lambda (r) (tagcase r (#:done u #u) (#:refused why (begin (set failures (+ (get failures) 1)) (say (string-append "FAIL: " why)))))))
(define num (subr host-eff (int) term) (lambda (n) (m-control::term-number n)))
(define e-atom (subr host-eff () term) (lambda () (m-control::term-name "e")))
(define query (subr host-eff (int) term) (lambda (t) (m-control::term-apply "query" (list (num t)))))

;; A second making of the modules: another program, held at the same time as the first.
(define n-sym ((load-module "../../symbol.fx")))
(define n-read ((load-module "../../read.fx")))
(define n-ground ((load-module "../../ground.fx") n-sym n-read))
(define n-solve ((load-module "../../solve.fx") n-sym n-read n-ground))
(define n-control ((load-module "../../control.fx") n-sym n-read n-ground n-solve))
(define other-answers (subr (maxeff host-eff (select n-control control-eff)) () string)
  (lambda ()
    (tagcase (n-control::control-solve!)
      (#:refused why (string-append "refused: " why))
      (#:done u
        (letrec ((go (subr (maxeff host-eff (select n-control control-eff)) (strings) strings)
                   (lambda (acc)
                     (tagcase (n-control::control-next!)
                       (#:none u acc)
                       (#:answer a (go (insert (string-append "{" (joined (n-control::answer-shown a #t) " ") "}") acc)))))))
          (joined (go nil) ""))))))

;; This program's own state, and its own way out.
(define seen (ref int @mine) (new 0))
(define enough (the (prompt-tag int int host-eff @mine) (make-continuation-prompt-tag)))

(define main (subr (maxeff host-eff (select n-control control-eff)) () int)
  (lambda ()
    (begin
      ;; Parts with parameters, made ground one after another.
      (m-control::control-reset! nil)
      (added (m-control::control-add! "base" nil "(p 0) (program step t) (:- (p t) (p (- t 1)) (< t 3))"))
      (added (m-control::control-ground! "base" nil))
      (expect "parts: base" (answers) "{p(0)}")
      (added (m-control::control-ground! "step" (list (num 1))))
      (expect "parts: step 1" (answers) "{p(0) p(1)}")
      (added (m-control::control-ground! "step" (list (num 2))))
      (added (m-control::control-ground! "step" (list (num 3))))
      (expect "parts: steps 2 and 3 (t < 3 drops the last)" (answers) "{p(0) p(1) p(2)}")
      (expect "parts: asked again, the same" (answers) "{p(0) p(1) p(2)}")

      ;; An external atom: not so, so, either; and released.
      (m-control::control-reset! nil)
      (added (m-control::control-add! "base" nil "(external (e)) (:- (a) (e)) (:- (b) (not (e)))"))
      (added (m-control::control-ground! "base" nil))
      (expect "external: assigned nothing" (answers) "{b}")
      (m-control::control-assign-external! (e-atom) (sum #:so #u))
      (expect "external: so" (answers) "{a e}")
      (m-control::control-assign-external! (e-atom) (sum #:either #u))
      (expect "external: either" (answers) "{a e}{b}")
      (m-control::control-assign-external! (e-atom) (sum #:not-so #u))
      (expect "external: not so" (answers) "{b}")
      (m-control::control-release-external! (e-atom))
      (m-control::control-assign-external! (e-atom) (sum #:so #u))
      (m-control::control-release-external! (e-atom))
      (expect "external: released, whatever it is assigned" (answers) "{b}")

      ;; The pattern of incremental mode: a query external at each step, released as steps pass.
      (m-control::control-reset! nil)
      (added (m-control::control-add! "base" nil
               "(program check t) (external (query t)) (:- (found) (query t) (>= t 2)) (program step t) (at t)"))
      (added (m-control::control-ground! "check" (list (num 0))))
      (m-control::control-assign-external! (query 0) (sum #:so #u))
      (expect "query: solved between the parts" (answers) "{query(0)}")
      (letrec ((steps (subr host-eff (int) unit)
                 (lambda (t)
                   (if (> t 2) #u
                       (begin
                         (added (m-control::control-ground! "step" (list (num t))))
                         (added (m-control::control-ground! "check" (list (num t))))
                         (m-control::control-release-external! (query (- t 1)))
                         (m-control::control-assign-external! (query t) (sum #:so #u))
                         (steps (+ t 1)))))))
        (steps 1))
      ;; (what an answer shows is in clingo's order: `found`, of no arguments, is first)
      (expect "query: after two steps" (answers) "{found at(1) at(2) query(2)}")

      ;; What was made ground is not made ground again when a later part adds atoms.
      (m-control::control-reset! nil)
      (added (m-control::control-add! "base" nil "(q 1) (:- (r x) (q x)) (program more) (q 2)"))
      (added (m-control::control-ground! "base" nil))
      (expect "not again: base" (answers) "{q(1) r(1)}")
      (added (m-control::control-ground! "more" nil))
      (expect "not again: more (r's rule has been instantiated)" (answers) "{q(1) q(2) r(1)}")

      ;; A constant given is over the program's own.
      (m-control::control-reset! (list "n=5"))
      (added (m-control::control-add! "base" nil "(const n 3) (p n)"))
      (added (m-control::control-ground! "base" nil))
      (expect "constants: the one given" (answers) "{p(5)}")

      ;; Text that is wrong is said to be.
      (m-control::control-reset! nil)
      (expect "text: wrong" (tagcase (m-control::control-add! "base" nil "(p 1") (#:done u "taken") (#:refused why "refused")) "refused")

      ;; A procedure of this program's is given each answer: it counts them in this program's own state.
      (m-control::control-reset! nil)
      (added (m-control::control-add! "base" nil "(n (.. 1 3)) (choose (for (in x) (n x)))"))
      (added (m-control::control-ground! "base" nil))
      (set seen 0)
      (added (m-control::control-each-answer! 0 (lambda ((a atoms)) (set seen (+ (get seen) 1)))))
      (expect "each answer: counted here" (int->string (get seen)) "8")
      (set seen 0)
      (added (m-control::control-each-answer! 3 (lambda ((a atoms)) (set seen (+ (get seen) 1)))))
      (expect "each answer: at most three" (int->string (get seen)) "3")
      ;; ... and it may leave, by a continuation of this program's, when it has seen enough.
      (set seen 0)
      (expect "each answer: left at the fifth"
              (int->string
               (prompt enough
                 (begin
                   (added (m-control::control-each-answer! 0
                            (lambda ((a atoms))
                              (begin (set seen (+ (get seen) 1))
                                     (if (= (get seen) 5) (abort-current-continuation enough (get seen)) #u)))))
                   -1)
                 (lambda ((n int)) n)))
              "5")
      (expect "each answer: and all are there after" (int->string (begin (set seen 0) (added (m-control::control-each-answer! 0 (lambda ((a atoms)) (set seen (+ (get seen) 1))))) (get seen))) "8")

      ;; Two programs at once: the modules made twice, each with a program of its own, asked in turn.
      (m-control::control-reset! nil)
      (n-control::control-reset! nil)
      (added (m-control::control-add! "base" nil "(p 1) (program more) (p 2)"))
      (tagcase (n-control::control-add! "base" nil "(q #:a) (choose (r))") (#:done u #u) (#:refused why (say why)))
      (added (m-control::control-ground! "base" nil))
      (tagcase (n-control::control-ground! "base" nil) (#:done u #u) (#:refused why (say why)))
      (expect "two programs: the first" (answers) "{p(1)}")
      (expect "two programs: the second" (other-answers) "{q(a)}{r q(a)}")
      (added (m-control::control-ground! "more" nil))
      (expect "two programs: the first, grown" (answers) "{p(1) p(2)}")
      (expect "two programs: the second, as it was" (other-answers) "{q(a)}{r q(a)}")

      (say (if (= (get failures) 0) "all as expected" (string-append (int->string (get failures)) " not as expected")))
      (if (= (get failures) 0) 0 1))))
