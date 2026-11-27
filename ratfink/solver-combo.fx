;;; solver-combo.fx: combo (../combo), the SMT solver in FX-26, in this
;;; process, through its interface on terms (combo/smt.fx): no process, no
;;; SMT-LIB text. shakedown's `(shakedown lockpick)`; `--solver combo`.
;;;
;;; Terms are translated to combo's (hash-consed too), each once: combo's
;;; variables and terms are not scoped by push and pop, nor by context, and
;;; a translation asserts nothing, so the translations are kept while the
;;; solver is (a program's check: ratfink's term ids start again with the
;;; next).
;;;
;;; combo does linear arithmetic only. lockpick rejects what it does not
;;; support (a product of two terms, division by a term) with an error when
;;; the term is asserted; combo's blaster fails there, so here an assertion
;;; is looked through first for what the blaster refuses (`beyond?`: combo's
;;; term as its constructors left it, so what they folded away does not
;;; count, as it does not for lockpick). Such an assertion is left out, and
;;; a check while it is in force answers unknown, as shakedown's does.
;;;
;;; Where lockpick.sld makes terms in an order, this makes them in it: the
;;; ids of combo's terms follow the order, and its search with them.

(module-parameters ((m-core (load-moduleof "core.fx") #:unqualified) (m-term (load-moduleof "term.fx" m-core) #:unqualified)
                    (m-print (load-moduleof "print.fx" m-core) #:unqualified)
                    (m-numbers (load-moduleof "numbers.fx" m-core) #:unqualified)
                    (m-reader (load-moduleof "reader.fx" m-core m-numbers) #:unqualified)
                    (m-smt (load-moduleof "smt.fx" m-core m-term m-print m-numbers m-reader) #:unqualified)
                    (c-sat (load-moduleof "../combo/sat.fx") #:qualified)
                    (c-rat (load-moduleof "../combo/rat.fx") #:qualified)
                    (c-term (load-moduleof "../combo/term.fx" c-sat c-rat) #:qualified)
                    (c-arith (load-moduleof "../combo/arith.fx" c-sat c-rat c-term) #:qualified)
                    (c-smt (load-moduleof "../combo/smt.fx" c-sat c-rat c-term
                                          (load-moduleof "../combo/bv.fx" c-sat c-rat c-term)
                                          c-arith
                                          (load-moduleof "../combo/eval.fx" c-sat c-rat c-term)
                                          (load-moduleof "../combo/simplex.fx" c-sat c-rat)
                                          (load-moduleof "../combo/blast.fx" c-sat c-rat c-term
                                                         (load-moduleof "../combo/bv.fx" c-sat c-rat c-term)
                                                         c-arith
                                                         (load-moduleof "../combo/eval.fx" c-sat c-rat c-term)
                                                         (load-moduleof "../combo/simplex.fx" c-sat c-rat)))
                           #:qualified)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only iterate let-fields)))

(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists map filter list-ref))

;; combo's names: those ratfink has too (term-bool? beside its own terms') are
;; said through their module, `c-term::term-bool?`.
(hide (import c-sat sat-sat sat-unsat))
(hide (import c-rat rat-num rat-zero? (type rat)))
(hide (import c-term make-var bool-sort int-sort true-term false-term bool-term
              mk-not mk-and mk-or mk-eq mk-ite mk-card))
(hide (import c-arith num-int num? num-value mk-add mk-sub mk-mul mk-idiv mk-imod mk-abs mk-lt mk-le mk-arith-eq))
(hide (import c-smt make-smt smt-set-timeout! smt-set-check-models! smt-assert! smt-push! smt-pop! smt-check smt-value
              (type smt)))

"The solver: combo's context; the limit on each check, in seconds, or -1;
for each level, innermost first, ending with level 0, whether an assertion
made there was left out; the translations, by ratfink's terms' ids:
combo's term, and an index constant's bits; and, by combo's terms' ids,
whether the blaster refuses the term."
(hide (define-type combo-state
  (productof (#:context (ref smt @rf)) (#:timeout int)
             (#:unsupported (ref (listof bool acyclic) @rf))
             (#:translations (table int int @rf))
             (#:bad (table int bool @rf))
             (#:bits (table int ints @rf)))))

(hide (define combo-reset! (subr rf-eff (combo-state) unit)
  (lambda (s)
    (let-fields s ((timeout #:timeout) (context #:context) (unsupported #:unsupported)) (let ((c (make-smt)))
      (begin
        (if (>= timeout 0) (smt-set-timeout! c (* 1000 timeout)) #u)
        ;; ratfink asks for the values it needs; combo checking each model
        ;; against every assertion is a test of combo.
        (smt-set-check-models! c #f)
        (set context c)
        (set unsupported (list #f))))))))

;;; ------------------------------------------------------------ translation

(hide (define combo-literal (subr rf-eff (rf-value) int)
  (lambda (x) (tagcase x (#:bool b (bool-term b)) (#:int i (num-int i int-sort)) (else y (false-term))))))

(hide (define translated? (subr rf-st (combo-state rf-value) bool)
  (lambda (s t) (table-has? (extract s #:translations) (tid t)))))
(hide (define arg (subr rf-eff (combo-state rf-value) int)
  (lambda (s x) (if (rf-term? x) (table-ref (extract s #:translations) (tid x) 1) (combo-literal x)))))
(hide (define constant-name (subr rf-st (rf-value) string) (lambda (k) (string-append "k" (int->string (tid k))))))

"An index constant k in [0, n) is n Boolean variables, exactly one of them
true (combo's cardinality constraint, asserted when k is declared), the
true one picking its value. A comparison of it with a number is then a
Boolean term, and combo's arithmetic does not see the indices at all."
(hide (define index-term (subr rf-eff (combo-state rf-value int) int)
  (lambda (s k n)
    (let ((bits (iterate loop rf-eff ((i int (- n 1)) (acc ints nil)) ints
                  (if (< i 0) acc
                      (loop (- i 1) (cons (make-var (string-append (constant-name k) (string-append "_" (int->string i))) bool-sort) acc))))))
      (begin
        (table-set! (extract s #:bits) (tid k) bits)
        (iterate loop rf-eff ((i int (- n 2)) (acc int (num-int (- n 1) int-sort))) int
          (if (< i 0) acc
              (loop (- i 1) (let* ((b (list-ref bits i)) (v (num-int i int-sort))) (mk-ite b v acc))))))))))

"k = j: bit j."
(hide (define index-equals (subr rf-eff (combo-state rf-value int) int)
  (lambda (s k j)
    (if (and (< -1 j) (< j (constant-range k)))
        (list-ref (table-ref (extract s #:bits) (tid k) nil) j)
        (false-term)))))

"The translation of t, a comparison of an index constant with a number:
(= j k), and the bounds (<= 0 k) and (< k n). Else -1."
(hide (define index-atom (subr rf-eff (combo-state rf-value) int)
  (lambda (s t)
    (let* ((index? (lambda ((a rf-value)) (and (constant? a) (>= (constant-range a) 0))))
           (op (op-name (term-op (term-of t)))))
      (cond ((string=? op "=")
             (if (and (rf-exact-integer? (targ1 t)) (index? (targ2 t))) (index-equals s (targ2 t) (rf-int-of (targ1 t))) -1))
            ((string=? op "<=") (if (and (rf-eqv? (targ1 t) (rf-int 0)) (index? (targ2 t))) (true-term) -1))
            ((string=? op "<")
             (if (and (index? (targ1 t)) (rf-exact-integer? (targ2 t)) (>= (rf-int-of (targ2 t)) (constant-range (targ1 t)))) (true-term) -1))
            (else -1))))))

"Whether the blaster refuses combo's term c, or a term it is made of: a
product of two terms that are not numbers (what arith.fx's mk-mul leaves
as a `*`), a division by other than a number that is not zero. Iterative
over the DAG, each term looked at once."
(hide (define refused? (subr rf-eff (int) bool)
  (lambda (c)
    (let ((op (c-term::term-op c)))
      (cond ((or (string=? op "*") (string=? op "/")) #t)
            ((or (string=? op "div") (string=? op "mod"))
             (let ((d (car (cdr (c-term::term-args c))))) (not (and (num? d) (not (rat-zero? (num-value d)))))))
            (else #f))))))
(hide (define beyond? (subr rf-eff (combo-state int) bool)
  (lambda (s c)
    (let ((bad (extract s #:bad)))
      (iterate loop rf-eff ((stack ints (list c))) bool
        (if (null? stack) (table-ref bad c #f)
            (let ((u (car stack)))
              (if (table-has? bad u) (loop (cdr stack))
                  (let ((pending (the ints (filter (lambda ((a int)) (not (table-has? bad a))) (c-term::term-args u)))))
                    (if (pair? pending)
                        (loop (the ints (append pending stack)))
                        (begin
                          (table-set! bad u
                                      (or (refused? u)
                                          (iterate any rf-eff ((as ints (c-term::term-args u))) bool
                                            (and (pair? as) (or (table-ref bad (car as) #f) (any (cdr as)))))))
                          (loop (cdr stack)))))))))))))

(hide (define build (subr rf-eff (string ints) int)
  (lambda (op args)
    (let ((a1 (lambda () (car args))) (a2 (lambda () (car (cdr args)))))
      (cond ((string=? op "not") (mk-not (a1)))
            ((string=? op "and") (mk-and args))
            ((string=? op "or") (mk-or args))
            ((string=? op "ite") (mk-ite (a1) (a2) (car (cdr (cdr args)))))
            ((string=? op "=") (if (c-term::term-bool? (a1)) (mk-eq (a1) (a2)) (mk-arith-eq (a1) (a2))))
            ((string=? op "<") (mk-lt (a1) (a2)))
            ((string=? op "<=") (mk-le (a1) (a2)))
            ((string=? op "+") (mk-add args))
            ((string=? op "-") (mk-sub (a1) (cdr args)))
            ((string=? op "*") (mk-mul args))
            ((string=? op "div") (mk-idiv (a1) (a2)))
            ((string=? op "mod") (mk-imod (a1) (a2)))
            (else (mk-abs (a1))))))))

"combo's term for x. Iterative over the DAG, as smt.fx's define! is."
(hide (define translate (subr rf-eff (combo-state rf-value) int)
  (lambda (s t)
    (let-fields s ((translations #:translations)) (if (not (rf-term? t)) (combo-literal t)
        (iterate loop rf-eff ((stack rf-vals (list t))) int
          (if (null? stack) (arg s t)
              (let ((u (car stack)))
                (cond ((translated? s u) (loop (cdr stack)))
                      ((constant? u)
                       (begin
                         (table-set! translations (tid u)
                                     (if (>= (constant-range u) 0)
                                         (index-term s u (constant-range u))
                                         (make-var (constant-name u) (if (= (term-sort (term-of u)) sort-int) int-sort bool-sort))))
                         (loop (cdr stack))))
                      (else
                       (let ((pending (filter (lambda ((a rf-value)) (and (rf-term? a) (not (translated? s a)))) (targs u))))
                         (if (pair? pending)
                             (loop (vals-append pending stack))
                             (let ((atom (index-atom s u)))
                               (begin
                                 (table-set! translations (tid u)
                                             (if (>= atom 0) atom
                                                 (build (op-name (term-op (term-of u)))
                                                        (the ints (map (lambda ((a rf-value)) (arg s a)) (targs u))))))
                                 (loop (cdr stack))))))))))))))))

;;; ------------------------------------------------------------ commands

(hide (define combo-declare! (subr rf-eff (combo-state rf-value) unit)
  (lambda (s t)
    (let-fields s ((bits #:bits) (context #:context)) (begin
      (translate s t)
      (if (and (constant? t) (table-has? bits (tid t)))
          (smt-assert! (get context) (mk-card 1 1 (table-ref bits (tid t) nil)))
          #u))))))

(hide (define combo-assert! (subr rf-eff (combo-state rf-value) unit)
  (lambda (s formula)
    (let-fields s ((unsupported #:unsupported) (context #:context)) (let ((f (translate s formula)))
      (if (beyond? s f)
          (set unsupported (cons #t (cdr (get unsupported))))
          (smt-assert! (get context) f)))))))

(hide (define combo-check (subr rf-eff (combo-state) symbol)
  (lambda (s)
    (let-fields s ((unsupported #:unsupported) (context #:context)) (if (iterate any rf-st ((l (listof bool acyclic) (get unsupported))) bool
          (and (pair? l) (or (car l) (any (cdr l)))))
        'unknown
        (let ((a (smt-check (get context) nil)))
          (cond ((= a sat-sat) 'sat) ((= a sat-unsat) 'unsat) (else 'unknown))))))))

"The value of each term in the model of the last check (which was sat)."
(hide (define combo-values (subr rf-eff (combo-state rf-vals) rf-vals)
  (lambda (s terms)
    (map (lambda ((t rf-value))
           (let ((v (smt-value (get (extract s #:context)) (translate s t))))
             (if (bool-like? t) (rf-bool (not (rat-zero? v))) (rf-int (rat-num v)))))
         terms))))

"Start combo. timeout: the limit on each check, in seconds, or -1."
(define start-combo (subr rf-eff (int) solver)
  (lambda (timeout)
    (let ((s (the combo-state
               (product (#:context (new (make-smt))) (#:timeout timeout) (#:unsupported (new (list #f)))
                        (#:translations (the (table int int @rf) (make-table id-hash id-same?)))
                        (#:bad (the (table int bool @rf) (make-table id-hash id-same?)))
                        (#:bits (the (table int ints @rf) (make-table id-hash id-same?)))))))
      (let-fields s ((context #:context) (unsupported #:unsupported)) (begin
        (combo-reset! s)
        (product (#:declare! (lambda ((t rf-value)) (combo-declare! s t)))
                 (#:assert! (lambda ((f rf-value)) (combo-assert! s f)))
                 (#:push! (lambda () (begin (smt-push! (get context))
                                          (set unsupported (cons #f (get unsupported))))))
                 (#:pop! (lambda () (begin (smt-pop! (get context))
                                         (set unsupported (cdr (get unsupported))))))
                 (#:check (lambda () (combo-check s)))
                 (#:values (lambda ((ts rf-vals)) (combo-values s ts)))
                 (#:reset! (lambda () (combo-reset! s)))
                 (#:stop! (lambda () #u))))))))
