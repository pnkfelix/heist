;;; eval.fx: symbolic evaluation of Scheme programs: shakedown's
;;; `(shakedown eval)`.
;;;
;;; An expression is compiled once to a procedure of a frame and a context
;;; (core.fx's rf-proc), which computes its value; the value may be
;;; symbolic. An if whose test is symbolic evaluates both arms, under the
;;; test and its negation, and merges what they give.
;;;
;;; Frames are arrays: slot 0 holds the enclosing frame, and the others the
;;; variables, at indexes found when compiling. Globals are cells (one-slot
;;; arrays), so that the store can log writes to either.
;;;
;;; The unwinding bound: a procedure's activation counts against it when the
;;; procedure is already active, further out, and evaluation has gone into a
;;; symbolic branch since then.
;;;
;;; Contracts (define/contract, contracts-for), loops with invariants, and
;;; libraries are as shakedown has them: see its eval.sld, whose comments
;;; are kept here where the code is.
;;;
;;; Order: where shakedown's code compiles parts of a form in a `let`'s
;;; inits, they are compiled here in the order Twobit runs them (right to
;;; left), since compiling makes aliases and temporaries whose names a
;;; playback program shows.

(module-parameters ((m-core (load-moduleof "core.fx") #:unqualified) (m-term (load-moduleof "term.fx" m-core) #:unqualified)
                    (m-value (load-moduleof "value.fx" m-core m-term) #:unqualified)
                    (m-print (load-moduleof "print.fx" m-core) #:unqualified)
                    (m-syntax (load-moduleof "syntax.fx" m-core m-print) #:unqualified)
                    (m-numbers (load-moduleof "numbers.fx" m-core) #:unqualified)
                    (m-reader (load-moduleof "reader.fx" m-core m-numbers) #:unqualified)
                    (m-machine (load-moduleof "machine.fx" m-core m-term m-value) #:unqualified)
                    (m-prims (load-moduleof "prims.fx" m-core m-term m-value m-print m-syntax m-numbers m-reader m-machine) #:unqualified)
                    (m-hashtables (load-moduleof "hashtables.fx" m-core m-term m-value m-print m-syntax m-numbers m-reader m-machine m-prims) #:unqualified)
                    (m-ports (load-moduleof "ports.fx" m-core m-term m-value m-print m-syntax m-numbers m-reader m-machine m-prims m-hashtables) #:unqualified)
                    (m-prelude (load-moduleof "prelude.fx" m-core m-numbers m-reader) #:unqualified)
                    (m-library (load-moduleof "library.fx" m-core m-print m-syntax m-numbers m-reader) #:unqualified)))

;; Macros: kit's, and `if-so`, kit's `when` by another name, as `havoc!`
;; has a parameter `when` (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only iterate unless let-fields)))
(define-syntax if-so
  (macro (_ c @ expr e @ expr ...) expr)
  (syntax-rules ((_ c e ...) (if c (begin e ...) #u))))

(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists map map2 for-each for-each2 filter find))

;;; ------------------------------------------------------------ small things

(define L1 (subr rf-st (rf-value) rf-value) (lambda (a) (rf-list1 a)))
(define L2 (subr rf-st (rf-value rf-value) rf-value) (lambda (a b) (rf-list2 a b)))
(define L3 (subr rf-st (rf-value rf-value rf-value) rf-value) (lambda (a b c) (rf-list3 a b c)))
(define L4 (subr rf-st (rf-value rf-value rf-value rf-value) rf-value) (lambda (a b c d) (rf-cons a (rf-list3 b c d))))
(define head-is? (subr rf-st (rf-value symbol) bool)
  (lambda (x s) (and (rf-pair? x) (rf-eqv? (rf-car x) (rf-sym s)))))
(define str-of-sym (subr rf-st (rf-value) string) (lambda (v) (symbol->string (rf-sym-of v))))

"shakedown's (error (string-append \"shakedown: \" message) form)."
(define syntax-error (subr rf-eff (string rf-value) void)
  (lambda (message form) (rf-error (string-append "ratfink: " message) (list form))))

;;; ------------------------------------------------------------ globals

(hide (define new-genv (subr rf-st ((sumof (#:none unit) (#:some rf-genv))) rf-genv)
  (lambda (parent)
    (product (#:cells (the (table symbol rf-slots @rf) (make-table symbol-hash symbol=?)))
             (#:macros (the (table symbol rf-maybe-macro @rf) (make-table symbol-hash symbol=?)))
             (#:parent parent)))))
"The global environment being compiled in, and the built-in one."
(define globals (ref rf-genv @rf) (new (new-genv (sum #:none #u))))
(hide (define builtin-genv (ref rf-genv @rf) (new (get globals))))

(hide (define new-cell (subr rf-st (rf-value) rf-slots) (lambda (v) (the rf-slots (make-array 1 v)))))
"The cell of name, in genv or what it inherits from; one of genv's own,
unbound, if there is none."
(hide (define global-cell-in (subr rf-st (symbol rf-genv) rf-slots)
  (lambda (name genv)
    (letrec ((find (subr rf-st (rf-genv) (sumof (#:none unit) (#:some rf-slots)))
               (lambda (g)
                 (let-fields g ((cells #:cells) (parent #:parent)) (if (table-has? cells name)
                     (sum #:some (table-ref cells name no-slots))
                     (tagcase parent (#:some p (find p)) (#:none u (sum #:none #u))))))))
      (tagcase (find genv)
        (#:some c c)
        (#:none u (let ((cell (new-cell rf-unbound))) (begin (table-set! (extract genv #:cells) name cell) cell))))))))
(hide (define global-cell (subr rf-st (symbol) rf-slots) (lambda (name) (global-cell-in name (get globals)))))
(hide (define global-macro (subr rf-st (symbol rf-genv) (sumof (#:none unit) (#:some rf-macro)))
  (lambda (name genv)
    (let-fields genv ((parent #:parent) (macros #:macros)) (tagcase (table-ref macros name (sum #:none #u))
      (#:some m (sum #:some m))
      (#:none u (tagcase parent (#:some p (global-macro name p)) (#:none u (sum #:none #u)))))))))
"A cell of genv's own for name (not inherited), new if need be."
(hide (define own-cell! (subr rf-st (symbol rf-genv) rf-slots)
  (lambda (name genv)
    (let-fields genv ((cells #:cells)) (if (table-has? cells name) (table-ref cells name no-slots)
        (let ((cell (new-cell rf-unbound))) (begin (table-set! cells name cell) cell)))))))
(hide (define define-global! (subr rf-st (symbol rf-value) unit)
  (lambda (name v)
    (begin (table-set! (extract (get globals) #:macros) name (sum #:none #u))
           (array-set! (global-cell name) 0 v)))))
(hide (define define-global-macro! (subr rf-st (symbol rf-macro) unit)
  (lambda (name m) (table-set! (extract (get globals) #:macros) name (sum #:some m)))))

;;; ------------------------------------------------------------ proofs

(define-type proof
  (productof (#:name symbol) (#:unwind int) (#:split bool) (#:stubs symbols) (#:for-contract (sumof (#:none unit) (#:some symbol)))
             (#:body rf-value) (#:source rf-value) (#:library rf-value)))
(define-type proofs (listof proof acyclic))
(hide (define the-proofs (ref proofs @rf) (new nil)))
(define all-proofs (subr rf-st () proofs) (lambda () (the proofs (reverse (get the-proofs)))))

;;; ------------------------------------------------------------ compile-time environments

(hide (define var-depth (subr rf-st (rf-cenv) int)
  (lambda (cenv) (cond ((null? cenv) 0) (else (tagcase (car cenv) (#:vframe v (+ 1 (var-depth (cdr cenv)))) (#:sframe s (var-depth (cdr cenv)))))))))

"What x means in cenv: a local variable, a macro, or a global."
(define-type resolution
  (sumof (#:var (productof (#:depth int) (#:index int))) (#:macro rf-macro) (#:global (productof (#:name symbol) (#:genv rf-genv)))))
(define resolve (subr rf-st (rf-cenv symbol) resolution)
  (lambda (cenv x)
    (iterate loop rf-st ((frames rf-cenv cenv) (depth int 0)) resolution
      (if (null? frames)
          (if (alias? x)
              (let ((r (resolve-in (alias-cenv x) (alias-symbol x) (alias-genv x))))
                (tagcase r
                  ;; The macro's environment is inside this one.
                  (#:var v (let-fields v ((depth #:depth) (index #:index)) (sum #:var (product (#:depth (+ depth (- (var-depth cenv) (var-depth (alias-cenv x))))) (#:index index)))))
                  (else y r)))
              (tagcase (global-macro x (get globals))
                (#:some m (sum #:macro m))
                (#:none u (sum #:global (product (#:name x) (#:genv (get globals)))))))
          (tagcase (car frames)
            (#:vframe vf
              (iterate find rf-st ((vars symbols (get (extract vf #:vars))) (i int 1)) resolution
                (cond ((null? vars) (loop (cdr frames) (+ depth 1)))
                      ((eq? (car vars) x) (sum #:var (product (#:depth depth) (#:index i))))
                      (else (find (cdr vars) (+ i 1))))))
            (#:sframe sf
              (iterate find rf-st ((ms (listof (productof (#:name symbol) (#:macro rf-macro)) acyclic) (get sf))) resolution
                (cond ((null? ms) (loop (cdr frames) depth))
                      ((eq? (extract (car ms) #:name) x) (sum #:macro (extract (car ms) #:macro)))
                      (else (find (cdr ms)))))))))))
"As resolve, with genv as the global environment."
(hide (define resolve-in (subr rf-st (rf-cenv symbol rf-genv) resolution)
  (lambda (cenv x genv)
    (let ((outer (get globals)))
      (begin (set globals genv)
             (let ((r (resolve cenv x))) (begin (set globals outer) r)))))))
(hide (define resolve-value (subr rf-st (rf-cenv rf-value) (sumof (#:none unit) (#:some resolution)))
  (lambda (cenv x) (tagcase x (#:sym s (sum #:some (resolve cenv s))) (else y (sum #:none #u))))))
"The special form or global name a form's head is, if it is one: '|| if not."
(hide (define head-keyword (subr rf-st (rf-cenv rf-value) symbol)
  (lambda (cenv head)
    (tagcase (resolve-value cenv head)
      (#:some r (tagcase r (#:global g (extract g #:name)) (else y '||)))
      (#:none u '||)))))
(define lookup (subr rf-st (rf-cenv symbol) (sumof (#:none unit) (#:some (productof (#:depth int) (#:index int)))))
  (lambda (cenv x) (tagcase (resolve cenv x) (#:var v (sum #:some v)) (else y (sum #:none #u)))))

(define expand (subr rf-eff (rf-cenv rf-macro rf-value) rf-value)
  (lambda (cenv m x) (expand-macro m x syntax-error)))
(hide (define frame-up (subr rf-st (rf-slots int) rf-slots)
  (lambda (env depth) (if (= depth 0) env (frame-up (rf-slots-of (array-ref env 0)) (- depth 1))))))
(define constant (subr rf-st (rf-value) rf-proc) (lambda (v) (lambda ((env rf-slots) (ctx rf-ctx)) v)))

;;; ------------------------------------------------------------ compiling

"A loop with an invariant whose body an expression is in tail position of."
(define-type tail-loop (sumof (#:none unit) (#:some rf-loop)))
(hide (define no-tail tail-loop (sum #:none #u)))
"A special form's compiler: of the form, the compile-time environment and
the hint (what the value will be bound to, or #f)."
(define-type special (subr rf-eff (rf-value rf-cenv rf-value) rf-proc))
(define special-forms (ref (table symbol special @rf) @rf) (new (the (table symbol special @rf) (make-table symbol-hash symbol=?))))
(hide (define special-form (subr rf-st (symbol) (sumof (#:none unit) (#:some special)))
  (lambda (name)
    (cond ((and (get fx26?) (table-has? (get fx26-forms) name))
           (sum #:some (table-ref (get fx26-forms) name (lambda ((x rf-value) (c rf-cenv) (h rf-value)) (constant x)))))
          ((table-has? (get special-forms) name)
           (sum #:some (table-ref (get special-forms) name (lambda ((x rf-value) (c rf-cenv) (h rf-value)) (constant x)))))
          (else (sum #:none #u))))))
"Whether an FX-26 program is being compiled (fx26.fx): then FX-26's own
forms are special forms too (fx26-forms), and a Scheme program's names
like product and sum are left alone."
(hide (define fx26? (ref bool @rf) (new #f)))
(define set-fx26! (subr rf-st (bool) unit) (lambda (b) (set fx26? b)))
(hide (define fx26-forms (ref (table symbol special @rf) @rf) (new (the (table symbol special @rf) (make-table symbol-hash symbol=?)))))
(hide (define define-fx26-form! (subr rf-st (symbol special) unit) (lambda (name proc) (table-set! (get fx26-forms) name proc))))
(hide (define define-fx26-rewrite! (subr rf-st (symbol (subr rf-eff (rf-value) rf-value)) unit)
  (lambda (name rewrite)
    (define-fx26-form! name (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
                              (let ((tail (get form-tail)))
                                (compile (rewrite x) cenv hint tail)))))))
(hide (define define-special! (subr rf-st (symbol special) unit)
  (lambda (name proc) (table-set! (get special-forms) name proc))))
"The tail of the special form being compiled."
(hide (define form-tail (ref tail-loop @rf) (new no-tail)))
"A special form defined by rewriting into others."
(hide (define define-rewrite! (subr rf-st (symbol (subr rf-eff (rf-value) rf-value)) unit)
  (lambda (name rewrite)
    (define-special! name (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
                            (let ((tail (get form-tail)))
                              (compile (rewrite x) cenv hint tail)))))))

"Compile expression x in cenv; hint names what the value will be bound to;
tail is the loop with an invariant whose body x is in tail position of."
(define compile (subr rf-eff (rf-value rf-cenv rf-value tail-loop) rf-proc)
  (lambda (x cenv hint tail)
    (tagcase x
      (#:sym s (compile-reference x cenv))
      (#:pair p
        (let ((r (resolve-value cenv (array-ref p 0))))
          (tagcase r
            (#:some res
              (tagcase res
                (#:macro m (compile (expand cenv m x) cenv hint tail))
                (#:global g (tagcase (special-form (extract g #:name))
                            (#:some sp (begin (set form-tail tail) (sp x cenv hint)))
                            (#:none u (compile-application x cenv tail))))
                (else y (compile-application x cenv tail))))
            (#:none u (compile-application x cenv tail)))))
      (#:null u (begin (syntax-error "empty combination" x) (constant x)))
      (else y (constant x)))))
(hide (define compile0 (subr rf-eff (rf-value rf-cenv) rf-proc) (lambda (x cenv) (compile x cenv rf-false no-tail))))

"The loop with an invariant that a variable reference names, if any."
(hide (define loop-named (subr rf-st (rf-cenv resolution) tail-loop)
  (lambda (cenv r)
    (tagcase r
      (#:var v
        (let-fields v ((index #:index) (v-depth #:depth)) (iterate find rf-st ((frames rf-cenv cenv) (depth int v-depth)) tail-loop
          (cond ((null? frames) no-tail)
                (else (tagcase (car frames)
                        (#:sframe s (find (cdr frames) depth))
                        (#:vframe vf
                          (if (> depth 0) (find (cdr frames) (- depth 1))
                              (iterate at rf-st ((l (listof rf-loop-at acyclic) (get (extract vf #:loops)))) tail-loop
                                (cond ((null? l) no-tail)
                                      ((= (extract (car l) #:index) index) (sum #:some (extract (car l) #:loop)))
                                      (else (at (cdr l)))))))))))))
      (else y no-tail)))))
(hide (define some-loop? (subr rf-st (tail-loop) bool) (lambda (t) (tagcase t (#:some l #t) (#:none u #f)))))

(define abstraction (ref string @rf) (new ""))

(hide (define compile-reference (subr rf-eff (rf-value rf-cenv) rf-proc)
  (lambda (x cenv)
    (let ((r (resolve cenv (rf-sym-of x))))
      (begin
        (if-so (some-loop? (loop-named cenv r))
          (syntax-error "a loop with an invariant can only be called, in tail position" (strip x)))
        (tagcase r
          (#:var v
            (let-fields v ((v-depth #:depth) (index #:index)) (let ((depth v-depth) (i index))
              (lambda ((env rf-slots) (ctx rf-ctx))
                (let ((val (array-ref (frame-up env depth) i)))
                  (if (rf-unassigned? val)
                      (begin (fail! ctx 'error (string-append (datum->string x) ": used before it was assigned")) val)
                      val))))))
          (#:macro m (begin (syntax-error "a macro used as a variable" (strip x)) (constant x)))
          (#:global g
            (let-fields g ((name #:name) (genv #:genv)) (begin
              ;; A program that can mutate pairs has them merged as unions.
              (if-so (or (eq? name 'set-car!) (eq? name 'set-cdr!)) (set-pairs-mutable! #t))
              (let ((cell (global-cell-in name genv)))
                (lambda ((env rf-slots) (ctx rf-ctx))
                  (let ((val (array-ref cell 0)))
                    (if (rf-unbound? val)
                        (begin
                          ;; Larceny would not compile the playback program.
                          (if-so (string=? (get abstraction) "")
                            (set abstraction "the program refers to a variable it does not define"))
                          (fail! ctx 'error (string-append "undefined variable: " (datum->string x)))
                          val)
                        val)))))))))))))

(hide (define compile-application (subr rf-eff (rf-value rf-cenv tail-loop) rf-proc)
  (lambda (x cenv tail)
    (let* ((r (resolve-value cenv (rf-car x)))
           (loop (tagcase r (#:some res (loop-named cenv res)) (#:none u no-tail))))
      (tagcase loop
        (#:some l (if (tagcase tail (#:some t (eq? (extract t #:invariants) (extract l #:invariants))) (#:none u #f))
                    (compile-back-edge x cenv l)
                    (begin (syntax-error "a loop with an invariant can only be called, in tail position" (strip x)) (constant x))))
        (#:none u (compile-call x cenv)))))))

(hide (define compile-call (subr rf-eff (rf-value rf-cenv) rf-proc)
  (lambda (x cenv)
    ;; shakedown's (let ((f …) (args …) (located? …)) …): args first.
    (let* ((located? (not (string=? (source-location x) "")))
           (args (map (lambda ((a rf-value)) (compile0 a cenv)) (rf-elements (rf-cdr x))))
           (f (compile0 (rf-car x) cenv)))
      (lambda ((env rf-slots) (ctx rf-ctx))
        (let* ((fv (f env ctx))
               (vs (map (lambda ((a rf-proc)) (a env ctx)) args)))
          (begin
            (if-so located? (note-source! x))
            (apply-value ctx fv vs x))))))))

(hide (define at-source! (subr rf-st (rf-value) unit)
  (lambda (x) (unless (string=? (source-location x) "") (note-source! x)))))

(hide (define compile-sequence (subr rf-eff (rf-vals rf-cenv tail-loop) rf-proc)
  (lambda (forms cenv tail)
    (if (null? forms) (constant rf-unspecified)
        (let ((procs (iterate loop rf-eff ((forms rf-vals forms)) (listof rf-proc acyclic)
                       (if (null? (cdr forms))
                           (list (compile (car forms) cenv rf-false tail))
                           (let ((p (compile0 (car forms) cenv))) (cons p (loop (cdr forms))))))))
          (lambda ((env rf-slots) (ctx rf-ctx))
            (iterate loop rf-eff ((procs (listof rf-proc acyclic) procs)) rf-value
              (if (null? (cdr procs)) ((car procs) env ctx) (begin ((car procs) env ctx) (loop (cdr procs)))))))))))

"A definition found scanning a body: its name and expression."
(define-type def (productof (#:name symbol) (#:expr rf-value)))
(define-type defs (listof def acyclic))
(define-type scanned (productof (#:defs defs) (#:exprs rf-vals)))

"The definitions at the start of a body, spliced, with macro uses expanded;
macros it defines go in sf, variables in vf, as they are found."
(hide (define scan-body (subr rf-eff (rf-vals rf-cenv rf-sframe rf-vframe) scanned)
  (lambda (forms cenv sf vf)
    (let-fields vf ((vars #:vars)) (iterate loop rf-eff ((forms rf-vals forms) (defs defs nil)) scanned
      (if (null? forms) (product (#:defs (the defs (reverse defs))) (#:exprs nil))
          (let* ((form (car forms))
                 (r (if (rf-pair? form) (resolve-value cenv (rf-car form)) (sum #:none #u)))
                 (keyword (tagcase r (#:some res (tagcase res (#:global g (extract g #:name)) (else y '||))) (#:none u '||)))
                 (m (tagcase r (#:some res (tagcase res (#:macro m (the rf-maybe-macro (sum #:some m))) (else y (the rf-maybe-macro (sum #:none #u))))) (#:none u (sum #:none #u)))))
            (tagcase m
              (#:some mac (loop (cons (expand cenv mac form) (cdr forms)) defs))
              (#:none u
                (cond ((eq? keyword 'begin) (loop (vals-append (rf-elements (rf-cdr form)) (cdr forms)) defs))
                      ((or (eq? keyword 'include) (eq? keyword 'include-ci))
                       (loop (vals-append (included-forms form syntax-error) (cdr forms)) defs))
                      ((eq? keyword 'define-values)
                       (loop (vals-append (define-values->defines form) (cdr forms)) defs))
                      ((eq? keyword 'define)
                       (let ((d (normalize-define form)))
                         (begin (set vars (append (get vars) (list (extract d #:name))))
                                (loop (cdr forms) (cons d defs)))))
                      ((eq? keyword 'define-syntax)
                       (begin
                         (unless (and (rf-list? form) (= (rf-length form) 3) (rf-symbol? (rf-cadr form)))
                           (syntax-error "bad define-syntax" (strip form)))
                         (set sf (cons (product (#:name (rf-sym-of (rf-cadr form))) (#:macro (make-macro (rf-caddr form) cenv)))
                                       (get sf)))
                         (loop (cdr forms) defs)))
                      (else (product (#:defs (the defs (reverse defs))) (#:exprs forms)))))))))))))

(hide (define make-macro (subr rf-eff (rf-value rf-cenv) rf-macro)
  (lambda (spec cenv) (make-syntax-rules spec cenv (get globals) rf-false syntax-error))))

(hide (define normalize-define (subr rf-eff (rf-value) def)
  (lambda (form)
    (cond ((and (rf-pair? (rf-cdr form)) (rf-symbol? (rf-cadr form)))
           (product (#:name (rf-sym-of (rf-cadr form)))
                    (#:expr (if (rf-pair? (rf-cddr form)) (rf-caddr form) (L3 (q 'if) rf-false rf-false)))))
          ((and (rf-pair? (rf-cdr form)) (rf-pair? (rf-cadr form)))
           (let ((target (rf-cadr form)))
             ;; Curried define: (define ((f a) b) …).
             (normalize-define (L3 (q 'define) (rf-car target) (rf-cons (q 'lambda) (rf-cons (rf-cdr target) (rf-cddr form)))))))
          (else (begin (syntax-error "bad define" form) (product (#:name '||) (#:expr rf-false))))))))

"A body's frame size and code: its frame holds params and its internal
definitions, assigned in order, as letrec* does."
(define-type sized (productof (#:size int) (#:proc rf-proc)))
(hide (define compile-body (subr rf-eff (rf-vals rf-cenv symbols tail-loop) sized)
  (lambda (forms cenv params tail)
    (let* ((vf (the rf-vframe (product (#:vars (new params)) (#:loops (new nil)))))
           (sf (the rf-sframe (new nil)))
           (cenv (the rf-cenv (cons (sum #:sframe sf) (cons (sum #:vframe vf) cenv))))
           (s (scan-body forms cenv sf vf))
           (vars (get (extract vf #:vars)))
           (inits (map (lambda ((d def))
                         (let-fields d ((name #:name) (expr #:expr)) (let* ((i (tagcase (lookup cenv name) (#:some v (extract v #:index)) (#:none u 0)))
                                (code (compile expr cenv (rf-sym name) no-tail)))
                           (product (#:index i) (#:code code)))))
                       (extract s #:defs)))
           (body (compile-sequence (extract s #:exprs) cenv tail)))
      (product (#:size (list-length vars))
               (#:proc (if (null? inits) body
                         (lambda ((env rf-slots) (ctx rf-ctx))
                           (begin
                             (for-each (lambda ((init (productof (#:index int) (#:code rf-proc))))
                                         (let-fields init ((index #:index) (code #:code)) (let ((v (code env ctx))) (write! ctx env index v))))
                                       inits)
                             (body env ctx))))))))))

"Formals: the required names, and the rest's (|| if none)."
(define-type formals (productof (#:req symbols) (#:rest symbol)))
(hide (define parse-formals (subr rf-eff (rf-value) formals)
  (lambda (fs)
    (iterate loop rf-eff ((f rf-value fs) (req symbols nil)) formals
      (tagcase f
        (#:null u (product (#:req (reverse req)) (#:rest '||)))
        (#:sym s (product (#:req (reverse req)) (#:rest s)))
        (#:pair p (if (rf-symbol? (array-ref p 0)) (loop (array-ref p 1) (cons (rf-sym-of (array-ref p 0)) req))
                    (begin (syntax-error "bad formals" fs) (product (#:req nil) (#:rest '||)))))
        (else x (begin (syntax-error "bad formals" fs) (product (#:req nil) (#:rest '||)))))))))
(hide (define has-rest? (subr rf-st (formals) bool) (lambda (f) (not (eq? (extract f #:rest) '||)))))
(hide (define formals-names (subr rf-st (formals) symbols)
  (lambda (f) (let-fields f ((req #:req) (rest #:rest)) (if (has-rest? f) (append req (list rest)) req)))))

(hide (define compile-lambda (subr rf-eff (rf-value rf-cenv rf-value) rf-proc)
  (lambda (x cenv hint)
    (begin
      (unless (and (rf-pair? (rf-cdr x)) (rf-pair? (rf-cddr x))) (syntax-error "bad lambda" x))
      (let* ((f (parse-formals (rf-cadr x)))
             (b (compile-body (rf-elements (rf-cddr x)) cenv (formals-names f) no-tail))
             (code (the rf-code (product (#:name (strip-name (if (rf-symbol? hint) (rf-sym-of hint) 'lambda)))
                                         (#:required (list-length (extract f #:req))) (#:rest (has-rest? f))
                                         (#:size (extract b #:size)) (#:body (extract b #:proc))))))
        (lambda ((env rf-slots) (ctx rf-ctx)) (sum #:closure (product (#:code code) (#:env env)))))))))

"A frame of size+1 slots, its enclosing frame env, noted as allocated."
(hide (define new-frame (subr rf-st (int rf-slots) rf-slots)
  (lambda (size env)
    (let ((frame (note-allocation! (the rf-slots (make-array (+ size 1) rf-unassigned)))))
      (begin (array-set! frame 0 (sum #:frame env)) frame)))))

"(let ((v init) …) body …) without a name; bindings as (name init)."
(hide (define compile-let (subr rf-eff (rf-vals rf-vals rf-cenv tail-loop) rf-proc)
  (lambda (bindings body cenv tail)
    (let* ((vars (map (lambda ((b rf-value)) (rf-sym-of (rf-car b))) bindings))
           (inits (map (lambda ((b rf-value)) (compile (rf-cadr b) cenv (rf-car b) no-tail)) bindings))
           (sb (compile-body body cenv vars tail))
           (size (extract sb #:size)) (proc (extract sb #:proc)))
      (lambda ((env rf-slots) (ctx rf-ctx))
        (let ((frame (new-frame size env)))
          (letrec ((loop (subr rf-eff ((listof rf-proc acyclic) int) unit)
                     (lambda (inits i) (unless (null? inits) (array-set! frame i ((car inits) env ctx)) (loop (cdr inits) (+ i 1))))))
            (begin (loop inits 1) (proc frame ctx)))))))))

(hide (define check-bindings (subr rf-eff (rf-value rf-value) unit)
  (lambda (bindings x)
    (unless (and (rf-list? bindings)
                 (iterate ok rf-st ((bs rf-value bindings)) bool
                   (or (rf-null? bs)
                       (let ((b (rf-car bs)))
                         (and (rf-pair? b) (rf-symbol? (rf-car b)) (rf-list? b) (<= 1 (rf-length b)) (<= (rf-length b) 2)
                              (ok (rf-cdr bs)))))))
      (syntax-error "bad bindings" x)))))
(hide (define binding-init (subr rf-st (rf-value) rf-value)
  (lambda (b) (if (rf-pair? (rf-cdr b)) (rf-cadr b) (L3 (q 'if) rf-false rf-false)))))

;;; ------------------------------------------------------------ special forms

"Whether to note the branches of ifs being compiled: not the prelude's."
(hide (define tracing? (ref bool @rf) (new #t)))

"A variable for a rewrite, which no program can name; fresh for each."
(hide (define temp-count (ref int @rf) (new 0)))
(hide (define fresh-temp (subr rf-st () rf-value)
  (lambda () (begin (set temp-count (+ 1 (get temp-count)))
                    (rf-sym (string->symbol (string-append " temp" (int->string (get temp-count)))))))))
(hide (define temp? (subr rf-st (rf-value) bool)
  (lambda (x) (tagcase x (#:sym s (let ((n (symbol->string s))) (and (> (string-length n) 5) (string=? (substring n 0 5) " temp")))) (else y #f)))))
"The test of an if, for a trace, or #f for one of a rewrite's."
(hide (define traced-test (subr rf-eff (rf-value) rf-value)
  (lambda (test)
    (let ((t (strip test)))
      (if (iterate mentions? rf-st ((t rf-value t)) bool
            (or (temp? t) (and (rf-pair? t) (or (mentions? (rf-car t)) (mentions? (rf-cdr t))))))
          rf-false t)))))

(hide (define install-core-forms! (subr rf-st () unit)
  (lambda ()
    (begin
      (define-special! 'quote (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value)) (constant (strip (rf-cadr x)))))
      (define-special! 'if
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (begin
            (unless (and (<= 3 (rf-length x)) (<= (rf-length x) 4)) (syntax-error "bad if" x))
            (let* ((tail (get form-tail))
                   (src (if (get tracing?) (traced-test (rf-cadr x)) rf-false))
                   (test (compile0 (rf-cadr x) cenv))
                   (then (compile (rf-caddr x) cenv hint tail))
                   (otherwise (if (rf-pair? (rf-cdddr x)) (compile (rf-cadddr x) cenv hint tail) (constant rf-unspecified))))
              (lambda ((env rf-slots) (ctx rf-ctx))
                (let ((c (truth (test env ctx))))
                  (cond ((rf-true? c) (then env ctx))
                        ((rf-false? c) (otherwise env ctx))
                        (else
                         (begin
                           (unless (rf-false? src) (note-branch! ctx c src))
                           (join ctx (list (make-arm c (lambda ((ctx rf-ctx)) (then env ctx)))
                                           (make-arm (t-not c) (lambda ((ctx rf-ctx)) (otherwise env ctx))))
                                 #t))))))))))
      (define-special! 'lambda compile-lambda)
      (define-special! 'begin
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value)) (compile-sequence (rf-elements (rf-cdr x)) cenv (get form-tail))))
      (define-special! 'set!
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (begin
            (unless (and (= (rf-length x) 3) (rf-symbol? (rf-cadr x))) (syntax-error "bad set!" x))
            (let* ((value (compile (rf-caddr x) cenv (rf-cadr x) no-tail))
                   (r (resolve cenv (rf-sym-of (rf-cadr x)))))
              (tagcase r
                (#:var v (let-fields v ((v-depth #:depth) (index #:index)) (let ((depth v-depth) (i index))
                         (lambda ((env rf-slots) (ctx rf-ctx))
                           (let ((val (value env ctx))) (begin (write! ctx (frame-up env depth) i val) rf-unspecified))))))
                (#:macro m (begin (syntax-error "set! of a macro" (strip x)) (constant rf-unspecified)))
                (#:global g (let-fields g ((name #:name) (genv #:genv)) (let ((cell (global-cell-in name genv)))
                            (lambda ((env rf-slots) (ctx rf-ctx))
                              (let ((val (value env ctx))) (begin (write! ctx cell 0 val) rf-unspecified)))))))))))
      (define-special! 'define
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value)) (begin (syntax-error "define is not allowed here" (strip x)) (constant x))))
      (define-special! 'define-values
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value)) (begin (syntax-error "define-values is not allowed here" (strip x)) (constant x))))
      ;; (include file …), include-ci: the files' forms, read when compiling, as a begin.
      (define-special! 'include compile-include)
      (define-special! 'include-ci compile-include)
      ;; load, which reads at run time, only at the top level.
      (define-special! 'load
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (if (rf-unbound? (array-ref (global-cell 'load) 0))
              (begin (syntax-error "load is supported only at the top level, of a string" (strip x)) (constant x))
              (compile-application x cenv (get form-tail)))))
      (define-special! 'define-syntax
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value)) (begin (syntax-error "define-syntax is not allowed here" (strip x)) (constant x))))
      (define-special! 'let-syntax (compile-let-syntax #f))
      (define-special! 'letrec-syntax (compile-let-syntax #t))
      (define-special! 'let
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let ((tail (get form-tail)))
            (cond ((and (rf-pair? (rf-cdr x)) (rf-symbol? (rf-cadr x)))
                   ;; Named let.
                   (let ((name (rf-cadr x)) (bindings (rf-caddr x)) (body (rf-cdddr x)))
                     (begin
                       (check-bindings bindings x)
                       (if (pair? (extract (loop-clauses body) #:clauses))
                           (compile-loop x cenv)
                           (compile (rf-cons (L3 (q 'letrec) (L1 (L2 name (rf-cons (q 'lambda) (rf-cons (rf-list (map rf-car (rf-elements bindings))) body)))) name)
                                             (rf-list (map binding-init (rf-elements bindings))))
                                    cenv hint tail)))))
                  ((rf-pair? (rf-cdr x))
                   (begin
                     (check-bindings (rf-cadr x) x)
                     (compile-let (map (lambda ((b rf-value)) (L2 (rf-car b) (binding-init b))) (rf-elements (rf-cadr x)))
                                  (rf-elements (rf-cddr x)) cenv tail)))
                  (else (begin (syntax-error "bad let" x) (constant x)))))))
      (define-rewrite! 'let*
        (lambda ((x rf-value))
          (let ((bindings (rf-cadr x)) (body (rf-cddr x)))
            (begin
              (check-bindings bindings x)
              (if (or (rf-null? bindings) (rf-null? (rf-cdr bindings)))
                  (rf-cons (q 'let) (rf-cons bindings body))
                  (L3 (q 'let) (L1 (rf-car bindings)) (rf-cons (q 'let*) (rf-cons (rf-cdr bindings) body))))))))
      (define-special! 'letrec compile-letrec)
      (define-special! 'letrec* compile-letrec)
      (define-rewrite! 'and
        (lambda ((x rf-value))
          (cond ((rf-null? (rf-cdr x)) rf-true)
                ((rf-null? (rf-cddr x)) (rf-cadr x))
                (else (L4 (q 'if) (rf-cadr x) (rf-cons (q 'and) (rf-cddr x)) rf-false)))))
      (define-rewrite! 'or
        (lambda ((x rf-value))
          (cond ((rf-null? (rf-cdr x)) rf-false)
                ((rf-null? (rf-cddr x)) (rf-cadr x))
                (else (let ((temp (fresh-temp)))
                        (L3 (q 'let) (L1 (L2 temp (rf-cadr x))) (L4 (q 'if) temp temp (rf-cons (q 'or) (rf-cddr x)))))))))
      (define-rewrite! 'when (lambda ((x rf-value)) (L3 (q 'if) (rf-cadr x) (rf-cons (q 'begin) (rf-cddr x)))))
      (define-rewrite! 'unless
        (lambda ((x rf-value)) (L4 (q 'if) (rf-cadr x) (L3 (q 'if) rf-false rf-false) (rf-cons (q 'begin) (rf-cddr x)))))
      (define-rewrite! 'cond
        (lambda ((x rf-value))
          (iterate loop rf-eff ((clauses rf-value (rf-cdr x))) rf-value
            (if (rf-null? clauses) (L3 (q 'if) rf-false rf-false)
                (let ((clause (rf-car clauses)) (rest (rf-cdr clauses)))
                  (begin
                    (unless (rf-pair? clause) (syntax-error "bad cond clause" clause))
                    (cond ((keyword? (rf-car clause) 'else) (rf-cons (q 'begin) (rf-cdr clause)))
                          ((rf-null? (rf-cdr clause)) (let ((r (loop rest))) (L3 (q 'or) (rf-car clause) r)))
                          ((keyword? (rf-cadr clause) '=>)
                           (let* ((temp (fresh-temp)) (r (loop rest)))
                             (L3 (q 'let) (L1 (L2 temp (rf-car clause)))
                                 (L4 (q 'if) temp (L2 (rf-caddr clause) temp) r))))
                          (else (let ((r (loop rest))) (L4 (q 'if) (rf-car clause) (rf-cons (q 'begin) (rf-cdr clause)) r))))))))))
      (define-rewrite! 'case
        (lambda ((x rf-value))
          (let ((temp (fresh-temp)))
            (L3 (q 'let) (L1 (L2 temp (rf-cadr x)))
                (rf-cons (q 'cond)
                         (rf-list (map (lambda ((clause rf-value))
                                         (if (keyword? (rf-car clause) 'else) clause
                                             (rf-cons (rf-cons (q 'or) (rf-list (map (lambda ((d rf-value)) (L3 (q 'eqv?) temp (L2 (q 'quote) d))) (rf-elements (rf-car clause)))))
                                                      (rf-cdr clause))))
                                       (rf-elements (rf-cddr x)))))))))
      (define-rewrite! 'do
        (lambda ((x rf-value))
          (let* ((specs (rf-elements (rf-cadr x))) (test (rf-car (rf-caddr x))) (result (rf-cdr (rf-caddr x)))
                 (body (rf-cdddr x)) (loop (rf-sym (string->symbol " do-loop"))))
            (L4 (q 'let) loop (rf-list (map (lambda ((s rf-value)) (L2 (rf-car s) (rf-cadr s))) specs))
                (L4 (q 'if) test
                    (rf-cons (q 'begin) (if (rf-null? result) (L1 (L3 (q 'if) rf-false rf-false)) result))
                    (rf-cons (q 'begin) (rf-append2 body (L1 (rf-cons loop (rf-list (map (lambda ((s rf-value)) (if (rf-pair? (rf-cddr s)) (rf-caddr s) (rf-car s))) specs)))))))))))
      (define-rewrite! 'quasiquote
        (lambda ((x rf-value))
          (iterate qq rf-eff ((t rf-value (rf-cadr x)) (depth int 1)) rf-value
            (cond ((not (rf-pair? t))
                   (if (rf-vector? t)
                       (L2 (q 'list->vector) (qq (rf-list (slots-list (rf-slots-of t))) depth))
                       (L2 (q 'quote) t)))
                  ((keyword? (rf-car t) 'unquote)
                   (if (= depth 1) (rf-cadr t) (L3 (q 'list) (L2 (q 'quote) (q 'unquote)) (qq (rf-cadr t) (- depth 1)))))
                  ((keyword? (rf-car t) 'quasiquote)
                   (L3 (q 'list) (L2 (q 'quote) (q 'quasiquote)) (qq (rf-cadr t) (+ depth 1))))
                  ((and (rf-pair? (rf-car t)) (keyword? (rf-caar t) 'unquote-splicing) (= depth 1))
                   (L3 (q 'append) (rf-cadr (rf-car t)) (qq (rf-cdr t) depth)))
                  (else (L3 (q 'cons) (qq (rf-car t) depth) (qq (rf-cdr t) depth)))))))))))

(hide (define compile-include (subr rf-eff (rf-value rf-cenv rf-value) rf-proc)
  (lambda (x cenv hint)
    (let ((tail (get form-tail)))
      (compile (rf-cons (q 'begin) (rf-list (included-forms x syntax-error))) cenv hint tail)))))

"(let-syntax ((name spec) …) body …), and letrec-syntax."
(hide (define compile-let-syntax (subr rf-st (bool) special)
  (lambda (recursive?)
    (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
      (let ((tail (get form-tail)))
        (begin
          (unless (and (rf-list? x) (<= 3 (rf-length x)) (rf-list? (rf-cadr x))) (syntax-error "bad let-syntax" (strip x)))
          (let* ((sf (the rf-sframe (new nil)))
                 (inner (the rf-cenv (cons (sum #:sframe sf) cenv))))
            (begin
              (set sf (map (lambda ((b rf-value))
                             (begin
                               (unless (and (rf-list? b) (= (rf-length b) 2) (rf-symbol? (rf-car b))) (syntax-error "bad let-syntax binding" (strip b)))
                               (product (#:name (rf-sym-of (rf-car b))) (#:macro (make-macro (rf-cadr b) (if recursive? inner cenv))))))
                           (rf-elements (rf-cadr x))))
              (compile-let nil (rf-elements (rf-cddr x)) inner tail)))))))))

(hide (define compile-letrec (subr rf-eff (rf-value rf-cenv rf-value) rf-proc)
  (lambda (x cenv hint)
    (let ((tail (get form-tail)))
      (begin
        (check-bindings (rf-cadr x) x)
        (let* ((sb (compile-body (vals-append (map (lambda ((b rf-value)) (L3 (q 'define) (rf-car b) (binding-init b))) (rf-elements (rf-cadr x)))
                                              (rf-elements (rf-cddr x)))
                                 cenv nil tail))
               (size (extract sb #:size)) (proc (extract sb #:proc)))
          (lambda ((env rf-slots) (ctx rf-ctx)) (proc (new-frame size env) ctx))))))))

;;; ------------------------------------------------------------ exceptions, multiple values, parameters

"(k ctx vs) with the list of values v is: once for each member of a union
that has several values in some member."
(define spread (subr rf-eff (rf-ctx rf-value (subr rf-eff (rf-ctx rf-vals) rf-value)) rf-value)
  (lambda (ctx v k)
    (let ((values-of (lambda ((m rf-value)) (tagcase m (#:multiple vs vs) (else x (the rf-vals (list m)))))))
      (if (and (rf-union? v) (iterate any rf-st ((ms rf-members (union-members v))) bool
                               (and (pair? ms) (or (rf-multiple? (extract (car ms) #:v)) (any (cdr ms))))))
          (join-union ctx v (lambda ((ctx rf-ctx) (m rf-value)) (k ctx (values-of m))))
          (k ctx (values-of v))))))

"The values vs for formals f, in the order of their names: the required
ones, then the list of the rest."
(hide (define bind-values (subr rf-eff (rf-ctx formals rf-vals rf-value) rf-vals)
  (lambda (ctx f vs src)
    (let ((n (list-length (extract f #:req))))
      (begin
        (unless (if (has-rest? f) (>= (list-length vs) n) (= (list-length vs) n))
          (fail! ctx 'error (describe-call src (string-append "wrong number of values: " (int->string (list-length vs))))))
        (if (has-rest? f) (vals-append (vals-head vs n) (list (rf-list (vals-tail vs n)))) vs))))))

(hide (define define-values-count (ref int @rf) (new 0)))
"(define-values formals e), as definitions: of a variable no program can
name, holding the list of the values, and then of each formal."
(hide (define define-values->defines (subr rf-eff (rf-value) rf-vals)
  (lambda (x)
    (begin
      (unless (and (rf-list? x) (= (rf-length x) 3)) (syntax-error "bad define-values" (strip x)))
      (set define-values-count (+ 1 (get define-values-count)))
      (let* ((t (rf-sym (string->symbol (string-append " values " (int->string (get define-values-count))))))
             (names (formals-names (parse-formals (rf-cadr x)))))
        (cons (L3 (q 'define) t (L3 call-with-values-value (L3 (q 'lambda) rf-nil (rf-caddr x))
                                   (L3 (q 'lambda) (rf-cadr x) (rf-cons (primitive-named 'list) (rf-list (map rf-sym names))))))
              (iterate loop rf-st ((names symbols names) (i int 0)) rf-vals
                (if (null? names) nil
                    (cons (L3 (q 'define) (rf-sym (car names)) (L3 (primitive-named 'list-ref) t (rf-int i)))
                          (loop (cdr names) (+ i 1)))))))))))

"Parameters: a parameter is a primitive of no arguments that reads a cell
of its own. parameterize stores into the cell (logged, not watched), and
puts the old value back after the body, or when its path ends."
(define-type parameter (productof (#:prim rf-value) (#:cell rf-slots) (#:converter rf-value)))
(define parameters (ref (listof parameter acyclic) @rf) (new nil))
(hide (define parameter-of (subr rf-st (rf-value) (sumof (#:none unit) (#:some parameter)))
  (lambda (p)
    (iterate find rf-st ((l (listof parameter acyclic) (get parameters))) (sumof (#:none unit) (#:some parameter))
      (cond ((null? l) (sum #:none #u))
            ((rf-eqv? (extract (car l) #:prim) p) (sum #:some (car l)))
            (else (find (cdr l))))))))

(hide (define install-control-forms! (subr rf-st () unit)
  (lambda ()
    (begin
      ;; (guard (var clause …) body …): the clauses as cond's, with var bound
      ;; to what the body raised; if none applies, it is raised again.
      (define-special! 'guard
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (begin
            (unless (and (rf-list? x) (rf-pair? (rf-cdr x)) (rf-list? (rf-cadr x)) (rf-pair? (rf-cadr x)) (rf-symbol? (rf-car (rf-cadr x))))
              (syntax-error "bad guard" (strip x)))
            (let* ((var (rf-car (rf-cadr x)))
                   (body (compile-let nil (rf-elements (rf-cddr x)) cenv no-tail))
                   (handler (compile (L3 (q 'lambda) (L1 var) (rf-cons (q 'cond) (rf-append2 (rf-cdr (rf-cadr x)) (L1 (L2 (q 'else) (L2 reraise var))))))
                                     cenv hint no-tail)))
              (lambda ((env rf-slots) (ctx rf-ctx))
                (let ((h (handler env ctx)))
                  (catching ctx (lambda ((ctx rf-ctx)) (body env ctx)) (lambda ((ctx rf-ctx) (v rf-value)) (apply-value ctx h (list v) x)) (sum #:none #u))))))))
      (define-special! 'let-values
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let ((tail (get form-tail)))
            (begin
              (unless (and (rf-list? x) (<= 3 (rf-length x)) (rf-list? (rf-cadr x))
                           (iterate ok rf-st ((bs rf-value (rf-cadr x))) bool
                             (or (rf-null? bs) (and (rf-list? (rf-car bs)) (= (rf-length (rf-car bs)) 2) (ok (rf-cdr bs))))))
                (syntax-error "bad let-values" (strip x)))
              (let* ((fs (map (lambda ((b rf-value)) (parse-formals (rf-car b))) (rf-elements (rf-cadr x))))
                     (inits (map (lambda ((b rf-value)) (compile0 (rf-cadr b) cenv)) (rf-elements (rf-cadr x))))
                     (sb (compile-body (rf-elements (rf-cddr x)) cenv (apply append (map formals-names fs)) tail))
                     (size (extract sb #:size)) (proc (extract sb #:proc)))
                (lambda ((env rf-slots) (ctx rf-ctx))
                  (iterate next rf-eff ((inits (listof rf-proc acyclic) inits) (fs (listof formals acyclic) fs) (acc rf-vals nil) (ctx rf-ctx ctx)) rf-value
                    (if (null? inits)
                        (let ((frame (new-frame size env)))
                          (letrec ((fill (subr rf-eff (int rf-vals) unit)
                                     (lambda (i vs) (unless (null? vs) (array-set! frame i (car vs)) (fill (+ i 1) (cdr vs))))))
                            (begin (fill 1 (reverse acc)) (proc frame ctx))))
                        (spread ctx ((car inits) env ctx)
                                (lambda ((ctx rf-ctx) (vs rf-vals))
                                  (next (cdr inits) (cdr fs) (vals-append (reverse (bind-values ctx (car fs) vs x)) acc) ctx)))))))))))
      (define-rewrite! 'case-lambda
        (lambda ((x rf-value))
          (begin
            (unless (and (rf-list? x) (iterate ok rf-st ((cs rf-value (rf-cdr x))) bool
                                        (or (rf-null? cs) (and (rf-pair? (rf-car cs)) (rf-list? (rf-cdar cs)) (rf-pair? (rf-cdar cs)) (ok (rf-cdr cs))))))
              (syntax-error "bad case-lambda" (strip x)))
            (let ((args (rf-sym (string->symbol " case-lambda args")))
                  (n (rf-sym (string->symbol " case-lambda n"))))
              (L3 (q 'lambda) args
                  (L3 (q 'let) (L1 (L2 n (L2 (primitive-named 'length) args)))
                      (rf-cons (q 'cond)
                               (rf-append2
                                (rf-list (map (lambda ((c rf-value))
                                                (let ((f (parse-formals (rf-car c))))
                                                  (L2 (L3 (if (has-rest? f) (primitive-named '>=) (primitive-named '=)) n (rf-int (list-length (extract f #:req))))
                                                      (L3 apply-value* (rf-cons (q 'lambda) c) args))))
                                              (rf-elements (rf-cdr x))))
                                (L1 (L2 (q 'else) (L2 no-clause args)))))))))))
      (define-rewrite! 'let*-values
        (lambda ((x rf-value))
          (begin
            (unless (and (rf-list? x) (<= 3 (rf-length x)) (rf-list? (rf-cadr x))) (syntax-error "bad let*-values" (strip x)))
            (if (or (rf-null? (rf-cadr x)) (rf-null? (rf-cdr (rf-cadr x))))
                (rf-cons (q 'let-values) (rf-cdr x))
                (L3 (q 'let-values) (L1 (rf-car (rf-cadr x))) (rf-cons (q 'let*-values) (rf-cons (rf-cdr (rf-cadr x)) (rf-cddr x))))))))
      ;; SRFI 8's (receive formals expression body …).
      (define-rewrite! 'receive
        (lambda ((x rf-value))
          (begin
            (unless (and (rf-list? x) (<= 4 (rf-length x))) (syntax-error "bad receive" (strip x)))
            (rf-cons (q 'let-values) (rf-cons (L1 (L2 (rf-cadr x) (rf-caddr x))) (rf-cdddr x))))))
      (define-special! 'parameterize
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (begin
            (unless (and (rf-list? x) (<= 3 (rf-length x)) (rf-list? (rf-cadr x))
                         (iterate ok rf-st ((bs rf-value (rf-cadr x))) bool
                           (or (rf-null? bs) (and (rf-list? (rf-car bs)) (= (rf-length (rf-car bs)) 2) (ok (rf-cdr bs))))))
              (syntax-error "bad parameterize" (strip x)))
            ;; shakedown's (let ((ps …) (vs …) (body …)) …): body, vs, ps.
            (let* ((body (compile-let nil (rf-elements (rf-cddr x)) cenv no-tail))
                   (vs (map (lambda ((b rf-value)) (compile0 (rf-cadr b) cenv)) (rf-elements (rf-cadr x))))
                   (ps (map (lambda ((b rf-value)) (compile0 (rf-car b) cenv)) (rf-elements (rf-cadr x)))))
              (lambda ((env rf-slots) (ctx rf-ctx))
                (let* ((pvs (map2 (lambda ((p rf-proc) (v rf-proc)) (let* ((pv (p env ctx)) (vv (v env ctx))) (L2 pv vv))) ps vs))
                       (entries (map (lambda ((pv rf-value))
                                       (tagcase (parameter-of (rf-car pv))
                                         (#:some e e)
                                         (#:none u (begin (fail! ctx 'error (describe-call x "not a parameter")) (product (#:prim rf-false) (#:cell no-slots) (#:converter rf-false))))))
                                     pvs))
                       (news (map2 (lambda ((pv rf-value) (e parameter))
                                     (let-fields e ((converter #:converter)) (if (rf-false? converter) (rf-cadr pv) (apply-value ctx converter (list (rf-cadr pv)) x))))
                                   pvs entries))
                       (olds (map (lambda ((e parameter)) (array-ref (extract e #:cell) 0)) entries))
                       (restore! (lambda () (for-each2 (lambda ((e parameter) (old rf-value)) (store! (extract e #:cell) 0 old)) entries olds))))
                  (begin
                    (for-each2 (lambda ((e parameter) (new rf-value)) (store! (extract e #:cell) 0 new)) entries news)
                    (let ((r (rf-protect
                              (lambda ()
                                (iterate wind rf-eff ((es (listof parameter acyclic) entries) (olds rf-vals olds)) rf-value
                                  (if (null? es) (body env ctx)
                                      (rewinding (extract (car es) #:cell) 0 (car olds) (lambda () (wind (cdr es) (cdr olds)))))))
                              restore!)))
                      (begin (restore!) r)))))))))))))

(hide (define install-control-globals! (subr rf-st () unit)
  (lambda ()
    (begin
      ;; (call/cc f), escape-only.
      (let ((call/cc-value
             (make-primitive 'call/cc
                             (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                               (begin
                                 (unless (= (list-length args) 1) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                                 (let* ((tag (the (ref unit @rf) (new #u)))
                                        (k (make-primitive 'continuation
                                                           (lambda ((ctx rf-ctx) (vs rf-vals) (src rf-value))
                                                             (escape! ctx tag (if (and (pair? vs) (null? (cdr vs))) (car vs) (sum #:multiple vs)))))))
                                   (catching ctx (lambda ((ctx rf-ctx)) (apply-value ctx (car args) (list k) src))
                                             (lambda ((ctx rf-ctx) (v rf-value)) v) (sum #:some tag))))))))
        (begin (define-global! 'call/cc call/cc-value)
               (define-global! 'call-with-current-continuation call/cc-value)))
      (define-global! 'with-exception-handler
        (make-primitive 'with-exception-handler
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (begin
                            (unless (= (list-length args) 2) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                            (with-handler (car args) (lambda () (apply-value ctx (car (cdr args)) nil src)))))))
      (define-global! 'call-with-values call-with-values-value)
      (define-global! 'make-parameter
        (make-primitive 'make-parameter
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (begin
                            (unless (and (<= 1 (list-length args)) (<= (list-length args) 2)) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                            (let* ((converter (if (pair? (cdr args)) (car (cdr args)) rf-false))
                                   (cell (new-cell (if (rf-false? converter) (car args) (apply-value ctx converter (list (car args)) src))))
                                   ;; Called with a value, as Larceny lets it be, it takes the value.
                                   (p (make-primitive 'parameter
                                                      (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                                                        (cond ((null? args) (array-ref cell 0))
                                                              ((null? (cdr args))
                                                               (begin (store! cell 0 (if (rf-false? converter) (car args) (apply-value ctx converter args src)))
                                                                      rf-unspecified))
                                                              (else (begin (fail! ctx 'error (describe-call src "wrong number of arguments")) rf-unspecified)))))))
                              (begin (set parameters (cons (product (#:prim p) (#:cell cell) (#:converter converter)) (get parameters)))
                                     p))))))))))

;;; ------------------------------------------------------------ loops with invariants

(hide (define loop-clause-names symbols (list 'invariant 'decreases 'modifies 'shape)))
"The clauses a named let's body starts with, and the body after them."
(define-type loop-split (productof (#:clauses rf-vals) (#:body rf-vals)))
(hide (define loop-clauses (subr rf-eff (rf-value) loop-split)
  (lambda (body)
    (iterate loop rf-eff ((forms rf-value body) (clauses rf-vals nil)) loop-split
      (if (and (rf-pair? forms) (rf-pair? (rf-car forms)) (rf-symbol? (rf-caar forms))
               (symbols-member? (strip-name (rf-sym-of (rf-caar forms))) loop-clause-names))
          (loop (rf-cdr forms) (cons (rf-car forms) clauses))
          (product (#:clauses (reverse clauses)) (#:body (rf-elements forms))))))))

"A modifies clause: its label, its target (a global's cell, a closure of
the formals, or code of a frame), its shape (or #f), its description, and
the part of the target it names."
(define-type mod-target (sumof (#:cell rf-slots) (#:closure rf-value) (#:code rf-proc)))
(define-type mod-part (sumof (#:none unit) (#:field symbol) (#:slot mod-target)))
(define-type modifies-clause (productof (#:label string) (#:target mod-target) (#:shape rf-value) (#:description string) (#:part mod-part)))
(define-type shape-of (productof (#:var symbol) (#:shape rf-value)))

(hide (define compile-loop (subr rf-eff (rf-value rf-cenv) rf-proc)
  (lambda (x cenv)
    (let* ((name (rf-cadr x))
           (bindings (map (lambda ((b rf-value)) (L2 (rf-car b) (binding-init b))) (rf-elements (rf-caddr x))))
           (vars (map (lambda ((b rf-value)) (rf-sym-of (rf-car b))) bindings))
           (n (list-length vars))
           (split (loop-clauses (rf-cdddr x)))
           (clauses (extract split #:clauses))
           (of (lambda ((what symbol)) (filter (lambda ((c rf-value)) (eq? (strip-name (rf-sym-of (rf-car c))) what)) clauses)))
           (lname (symbol->string (strip-name (rf-sym-of name))))
           (lp (the rf-loop (product (#:name lname) (#:arity n) (#:invariants (new nil)) (#:decreases (new (sum #:none #u))) (#:state (new (sum #:none #u))))))
           (outer (the rf-vframe (product (#:vars (new (list (rf-sym-of name)))) (#:loops (new nil)))))
           (cenv-loop (the rf-cenv (cons (sum #:vframe outer) cenv)))
           (cenv-vars (the rf-cenv (cons (sum #:vframe (product (#:vars (new vars)) (#:loops (new nil)))) cenv-loop)))
           (expr (lambda ((e rf-value)) (compile0 e cenv-vars)))
           (inits (map (lambda ((b rf-value)) (compile (rf-cadr b) cenv (rf-car b) no-tail)) bindings)))
      (let-fields lp ((invariants #:invariants) (lp-decreases #:decreases)) (begin
        (if-so (null? (of 'invariant))
          (syntax-error "a loop with (decreases ...), (modifies ...) or (shape ...) needs (invariant ...)" (strip x)))
        (set (extract outer #:loops) (list (product (#:index 1) (#:loop lp))))
        (set invariants
             (map (lambda ((e rf-value)) (product (#:expr e) (#:code (expr e))))
                  (the rf-vals (apply append (map (lambda ((c rf-value)) (rf-elements (rf-cdr c))) (of 'invariant))))))
        (let ((d (of 'decreases)))
          (if-so (pair? d)
            (unless (and (null? (cdr d)) (= (rf-length (car d)) 2))
              (syntax-error "bad decreases (expected one (decreases e))" (strip (car d))))
            (set lp-decreases (sum #:some (product (#:expr (rf-cadr (car d))) (#:code (expr (rf-cadr (car d)))))))))
        ;; shakedown's (let ((shapes …) (modifies …)) …): modifies first.
        (let* ((modifies (map (lambda ((c rf-value))
                                (begin
                                  (unless (and (<= 2 (rf-length c)) (<= (rf-length c) 3) (or (rf-null? (rf-cddr c)) (shape? (strip (rf-caddr c)))))
                                    (syntax-error "bad modifies (expected (modifies e [shape]))" (strip c)))
                                  (let* ((e (rf-cadr c))
                                         (part (modifies-part e (lambda ((i rf-value)) (sum #:code (expr i))))))
                                    (product (#:label (string-append "(modifies " (datum->string e) ") of " lname))
                                             (#:target (cond ((and (rf-pair? e) (keyword? (rf-car e) 'global)) (the mod-target (sum #:cell (global-cell (strip-name (rf-sym-of (rf-cadr e)))))))
                                                           ((tagcase part (#:none u #f) (else y #t)) (the mod-target (sum #:code (expr (rf-cadr e)))))
                                                           (else (the mod-target (sum #:code (expr e))))))
                                             (#:shape (if (rf-pair? (rf-cddr c)) (strip (rf-caddr c)) rf-false))
                                             (#:description (datum->string e))
                                             (#:part part)))))
                              (of 'modifies)))
               (shapes (map (lambda ((c rf-value))
                              (begin
                                (unless (and (= (rf-length c) 3) (memq-val? (rf-cadr c) (map rf-sym vars)) (shape? (strip (rf-caddr c))))
                                  (syntax-error "bad shape (expected (shape variable shape))" (strip c)))
                                (product (#:var (rf-sym-of (rf-cadr c))) (#:shape (strip (rf-caddr c))))))
                            (of 'shape)))
               (sb (compile-body (extract split #:body) cenv-loop vars (sum #:some lp))))
          (let-fields sb ((size #:size) (proc #:proc)) (lambda ((env rf-slots) (ctx rf-ctx))
            (let* ((frame (note-allocation! (let ((f (the rf-slots (make-array 2 rf-unassigned)))) (begin (array-set! f 0 (sum #:frame env)) f))))
                   (vals (map (lambda ((i rf-proc)) (i env ctx)) inits)))
              (run-loop ctx lp frame vars vals shapes modifies size proc)))))))))))

(hide (define shape-assq (subr rf-st (symbol (listof shape-of acyclic)) rf-value)
  (lambda (v l) (tagcase (find (lambda ((s shape-of)) (eq? (extract s #:var) v)) l) (#:some s (extract s #:shape)) (#:none u rf-false)))))

(define run-loop (subr rf-eff (rf-ctx rf-loop rf-slots symbols rf-vals (listof shape-of acyclic) (listof modifies-clause acyclic) int rf-proc) rf-value)
  (lambda (ctx lp frame vars vals shapes modifies size body)
    (let-fields lp ((invariants #:invariants) (state #:state) (decreases #:decreases) (lp-name #:name)) (let* ((name lp-name)
           (vars-frame (lambda ((vs rf-vals)) (the rf-slots (list->array (the rf-vals (cons (the rf-value (sum #:frame frame)) vs)))))))
      (begin
        (set abstraction "the proof uses a loop invariant")
        (for-each (lambda ((inv rf-expr-code))
                    (let-fields inv ((expr #:expr) (code #:code)) (check! ctx 'loop (string-append "invariant of " name " on entry: " (datum->string expr))
                            (truth (code (vars-frame vals) ctx)))))
                  (get invariants))
        (let* ((targets (footprints ctx modifies (lambda ((t mod-target)) (tagcase t (#:code c (c (vars-frame vals) ctx)) (#:cell c rf-false) (#:closure c rf-false)))))
               (head (map2 (lambda ((var symbol) (v rf-value))
                             (let ((shape (let ((s (shape-assq var shapes)))
                                            (cond ((not (rf-false? s)) s)
                                                  ((int-like? v) (q 'integer))
                                                  ((bool-like? v) (q 'boolean))
                                                  (else (begin (fail! ctx 'unsupported (string-append name ": give (shape " (datum->string (rf-sym var)) " shape) for its variable"))
                                                               rf-false))))))
                               (generate ctx shape (string-append (datum->string (rf-sym var)) " in " name))))
                           vars vals)))
          (begin
            (havoc! ctx targets (string-append " in " name) " has no shape, so the loop cannot be checked")
            (for-each (lambda ((inv rf-expr-code)) (assume! ctx (truth ((extract inv #:code) (vars-frame head) ctx))))
                      (get invariants))
            (let* ((m (tagcase (get decreases)
                        (#:none u rf-false)
                        (#:some d (let-fields d ((expr #:expr) (code #:code)) (let* ((label (string-append "(decreases " (datum->string expr) ") of " name))
                                       (m (measure ctx label (code (vars-frame head) ctx))))
                                  (begin (check! ctx 'loop (string-append label " is not negative") (t-<= (rf-int 0) m))
                                         m))))))
                   (outer (get state)))
              (begin
                (set state (sum #:some (product (#:measure m) (#:frame frame))))
                (let ((r (rf-protect
                          (lambda ()
                            (watching-writes 'loop
                                             (string-append name (if (null? targets) " writes to something it did not allocate"
                                                                     " writes to something it did not allocate or name in (modifies ...)"))
                                             (targets-allowed targets)
                                             (lambda ()
                                               (let ((f (note-allocation! (the rf-slots (make-array (+ size 1) rf-unassigned)))))
                                                 (begin
                                                   (array-set! f 0 (sum #:frame frame))
                                                   (iterate fill rf-st ((i int 1) (vs rf-vals head)) unit
                                                     (unless (null? vs) (array-set! f i (car vs)) (fill (+ i 1) (cdr vs))))
                                                   (body f ctx))))))
                          (lambda () (set state outer)))))
                  (begin (set state outer) r)))))))))))

"(loop e …) in tail position of the loop's body: check the invariant and the
measure, and end the path, which the head covers."
(hide (define compile-back-edge (subr rf-eff (rf-value rf-cenv rf-loop) rf-proc)
  (lambda (x cenv lp)
    (let-fields lp ((arity #:arity) (invariants #:invariants) (decreases #:decreases) (lp-state #:state) (lp-name #:name)) (let ((args (map (lambda ((a rf-value)) (compile0 a cenv)) (rf-elements (rf-cdr x)))))
      (lambda ((env rf-slots) (ctx rf-ctx))
        (let* ((vals (map (lambda ((a rf-proc)) (a env ctx)) args))
               (state (tagcase (get lp-state) (#:some s s) (#:none u (product (#:measure rf-false) (#:frame no-slots)))))
               (frame (the rf-slots (list->array (the rf-vals (cons (the rf-value (sum #:frame (extract state #:frame))) vals)))))
               (name lp-name))
          (begin
            (unless (= (list-length vals) arity) (fail! ctx 'error (describe-call x "wrong number of arguments")))
            (for-each (lambda ((inv rf-expr-code))
                        (let-fields inv ((expr #:expr) (code #:code)) (check! ctx 'loop (string-append "invariant of " name " at " (datum->string x) ": " (datum->string expr))
                                (truth (code frame ctx)))))
                      (get invariants))
            (tagcase (get decreases)
              (#:some d (let-fields d ((code #:code) (expr #:expr)) (let ((label (string-append "(decreases " (datum->string expr) ") of " name)))
                        (check! ctx 'loop (string-append label " at " (datum->string x))
                                (t-< (measure ctx label (code frame ctx)) (extract state #:measure))))))
              (#:none u #u))
            (assume! ctx rf-false)
            rf-unspecified))))))))

;;; ------------------------------------------------------------ checks and symbolic values

(hide (define check-label (subr rf-eff (rf-value) string)
  (lambda (x) (if (and (rf-pair? (rf-cddr x)) (rf-string? (rf-caddr x))) (rf-str-of (rf-caddr x)) (datum->string x)))))

"One of the values: a fresh index picks it."
(hide (define choose (subr rf-eff (rf-ctx rf-vals string) rf-value)
  (lambda (ctx values description)
    (let ((k (fresh-index! ctx (list-length values) (string-append "index of " description))))
      (choice ctx k values)))))
"The element of values that index k picks: merged, or, in a proof that
splits, a join."
(define choice (subr rf-eff (rf-ctx rf-value rf-vals) rf-value)
  (lambda (ctx k values)
    (if (splitting-now?)
        (join ctx (iterate loop rf-eff ((j int 0) (vs rf-vals values)) arms
                    (if (null? vs) nil
                        (let ((v (car vs)))
                          (let ((g (t-= k (rf-int j)))) (cons (make-arm g (lambda ((ctx rf-ctx)) v)) (loop (+ j 1) (cdr vs)))))))
              #f)
        (iterate loop rf-eff ((j int (- (list-length values) 2)) (acc rf-value (vals-ref values (- (list-length values) 1)))) rf-value
          (if (< j 0) acc (loop (- j 1) (let ((g (t-= k (rf-int j)))) (merge g (vals-ref values j) acc))))))))
"A list of the first len of elements, for a fresh len."
(hide (define bounded-list (subr rf-eff (rf-ctx rf-vals string) rf-value)
  (lambda (ctx elements description)
    (let* ((n (list-length elements))
           (len (fresh-index! ctx (+ n 1) (string-append "length of " description))))
      (choice ctx len (iterate loop rf-st ((i int n) (acc rf-vals nil)) rf-vals
                        (if (< i 0) acc (loop (- i 1) (cons (rf-list (vals-head elements i)) acc)))))))))

"Shapes: integer, boolean, error, (one-of datum …), (list-of n shape),
(pair shape shape), (or shape …)."
(hide (define shape? (subr rf-st (rf-value) bool)
  (lambda (s)
    (cond ((memq-val? s (list (q 'integer) (q 'boolean) (q 'error))) #t)
          ((and (rf-pair? s) (rf-list? s))
           (let ((h (rf-car s)))
             (cond ((rf-eqv? h (q 'one-of)) (rf-pair? (rf-cdr s)))
                   ((rf-eqv? h (q 'list-of)) (and (= (rf-length s) 3) (rf-exact-integer? (rf-cadr s)) (>= (rf-int-of (rf-cadr s)) 0) (shape? (rf-caddr s))))
                   ((rf-eqv? h (q 'pair)) (and (= (rf-length s) 3) (shape? (rf-cadr s)) (shape? (rf-caddr s))))
                   ((rf-eqv? h (q 'or)) (and (rf-pair? (rf-cdr s)) (all-shapes? (rf-cdr s))))
                   (else #f))))
          (else #f)))))
(hide (define all-shapes? (subr rf-st (rf-value) bool)
  (lambda (l) (or (rf-null? l) (and (shape? (rf-car l)) (all-shapes? (rf-cdr l)))))))

"A symbolic value of a shape; parts in order, left to right, as playback
makes them."
(define generate (subr rf-eff (rf-ctx rf-value string) rf-value)
  (lambda (ctx shape description)
    (letrec ((in-order (subr rf-eff (rf-vals string) rf-vals)
               (lambda (shapes name)
                 (iterate loop rf-eff ((shapes rf-vals shapes) (i int 0)) rf-vals
                   (if (null? shapes) nil
                       (let ((v (generate ctx (car shapes)
                                          (if (string=? name "") description
                                              (string-append name " " (int->string i) " of " description)))))
                         (cons v (loop (cdr shapes) (+ i 1)))))))))
      (cond ((rf-eqv? shape (q 'integer)) (fresh-constant! ctx sort-int description))
            ((rf-eqv? shape (q 'boolean)) (fresh-constant! ctx sort-bool description))
            ((rf-eqv? shape (q 'error)) (make-error-value (rf-str description) rf-nil (rf-str description)))
            (else
             (let ((h (rf-car shape)))
               (cond ((rf-eqv? h (q 'one-of)) (choose ctx (rf-elements (rf-cdr shape)) description))
                     ((rf-eqv? h (q 'list-of))
                      (bounded-list ctx (in-order (iterate mk rf-st ((i int (rf-int-of (rf-cadr shape)))) rf-vals
                                                    (if (<= i 0) nil (cons (rf-caddr shape) (mk (- i 1)))))
                                                  "element")
                                    description))
                     ((rf-eqv? h (q 'pair)) (let ((parts (in-order (rf-elements (rf-cdr shape)) "part"))) (rf-cons (car parts) (car (cdr parts)))))
                     (else (choose ctx (in-order (rf-elements (rf-cdr shape)) "") description)))))))))

(define fits (subr rf-eff (rf-value rf-value) rf-value)
  (lambda (shape v)
    (cond ((rf-union? v) (t-or* (map (lambda ((m rf-member)) (let-fields m ((g #:g) (v #:v)) (let ((x (fits shape v))) (t-and g x)))) (union-members v))))
          ((rf-eqv? shape (q 'integer)) (rf-bool (int-like? v)))
          ((rf-eqv? shape (q 'boolean)) (rf-bool (bool-like? v)))
          ((rf-eqv? shape (q 'error)) (rf-bool (error-value? v)))
          (else
           (let ((h (rf-car shape)))
             (cond ((rf-eqv? h (q 'one-of)) (t-or* (map (lambda ((d rf-value)) (equal-value v d)) (rf-elements (rf-cdr shape)))))
                   ((rf-eqv? h (q 'list-of))
                    (iterate loop rf-eff ((v rf-value v) (k int 0)) rf-value
                      (cond ((rf-union? v) (t-or* (map (lambda ((m rf-member)) (let-fields m ((g #:g) (v #:v)) (let ((x (loop v k))) (t-and g x)))) (union-members v))))
                            ((rf-null? v) rf-true)
                            ((rf-pair? v) (if (< k (rf-int-of (rf-cadr shape)))
                                              (let* ((a (fits (rf-caddr shape) (rf-car v))) (d (loop (rf-cdr v) (+ k 1)))) (t-and a d))
                                              rf-false))
                            (else rf-false))))
                   ((rf-eqv? h (q 'pair)) (if (rf-pair? v) (let* ((a (fits (rf-cadr shape) (rf-car v))) (d (fits (rf-caddr shape) (rf-cdr v)))) (t-and a d)) rf-false))
                   (else (t-or* (map (lambda ((s rf-value)) (fits s v)) (rf-elements (rf-cdr shape)))))))))))

(hide (define define-any! (subr rf-st (symbol int) unit)
  (lambda (name sort)
    (begin
      (define-special! name
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let ((description (if (rf-false? hint) (datum->string x) (string-append (datum->string hint) " = " (datum->string x)))))
            (lambda ((env rf-slots) (ctx rf-ctx)) (fresh-constant! ctx sort description)))))
      (define-global! name (make-primitive name (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value)) (fresh-constant! ctx sort (datum->string src)))))))))

(hide (define install-check-forms! (subr rf-st () unit)
  (lambda ()
    (begin
      (define-special! 'assert
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let* ((label (check-label x)) (test (compile0 (rf-cadr x) cenv)))
            (lambda ((env rf-slots) (ctx rf-ctx))
              (let ((ok (truth (test env ctx))))
                (begin (at-source! x) (check! ctx 'assert label ok) rf-unspecified))))))
      (define-special! 'assume
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let ((test (compile0 (rf-cadr x) cenv)))
            (lambda ((env rf-slots) (ctx rf-ctx))
              (let ((ok (truth (test env ctx))))
                (begin (at-source! x) (assume! ctx ok) rf-unspecified))))))
      (define-special! 'cover
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let* ((label (check-label x)) (test (compile0 (rf-cadr x) cenv)))
            (lambda ((env rf-slots) (ctx rf-ctx))
              (let ((ok (truth (test env ctx))))
                (begin (at-source! x) (cover! ctx label ok) rf-unspecified))))))
      (define-any! 'any-integer sort-int)
      (define-any! 'any-boolean sort-bool)
      (define-global! 'any-of
        (make-primitive 'any-of
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (if (null? args) (begin (fail! ctx 'error (describe-call src "no values to choose from")) rf-unspecified)
                              (choose ctx args (datum->string src))))))
      (define-global! 'any-list
        (make-primitive 'any-list
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (begin
                            (unless (and (= (list-length args) 2) (rf-exact-integer? (car args)))
                              (fail! ctx 'error (describe-call src "expected a concrete length and a procedure")))
                            (let ((n (rf-int-of (car args))) (make (car (cdr args))))
                              (bounded-list ctx
                                            (iterate loop rf-eff ((i int 0)) rf-vals
                                              (if (= i n) nil (let ((x (apply-value ctx make nil src))) (cons x (loop (+ i 1))))))
                                            (datum->string src)))))))
      (define-global! 'arbitrary
        (make-primitive 'arbitrary
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (begin
                            (unless (and (= (list-length args) 1) (shape? (car args))) (fail! ctx 'error (describe-call src "expected a shape")))
                            (generate ctx (car args) (datum->string src))))))
      (define-global! 'fits?
        (make-primitive 'fits?
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (begin
                            (unless (and (= (list-length args) 2) (shape? (car args))) (fail! ctx 'error (describe-call src "expected a shape and a value")))
                            (fits (car args) (car (cdr args)))))))
      (define-global! 'apply
        (make-primitive 'apply
                        (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                          (if (null? args) (begin (fail! ctx 'error (describe-call src "wrong number of arguments")) rf-unspecified)
                              (iterate loop rf-eff ((rest rf-vals (cdr args)) (before rf-vals nil)) rf-value
                                (if (null? (cdr rest))
                                    (spine ctx src (car rest) (lambda ((ctx rf-ctx) (xs rf-vals)) (apply-value ctx (car args) (vals-append (reverse before) xs) src)))
                                    (loop (cdr rest) (cons (car rest) before))))))))))))

;;; ------------------------------------------------------------ applying procedures

(define apply-value (subr rf-eff (rf-ctx rf-value rf-vals rf-value) rf-value)
  (lambda (ctx f args src)
    (tagcase f
      (#:closure c (if (splittable? args)
                     (split-args ctx args (lambda ((ctx rf-ctx) (args rf-vals)) (apply-closure ctx c args src)))
                     (apply-closure ctx c args src)))
      (#:prim p ((extract p #:proc) ctx args src))
      (#:union ms (join-union ctx f (lambda ((ctx rf-ctx) (f rf-value)) (apply-value ctx f args src))))
      (else x (begin (fail! ctx 'error (describe-call src "not a procedure")) rf-unspecified)))))

"A closure applied to unions runs once for each choice of their members
(if there are not too many)."
(hide (define max-call-split int 32))
(hide (define splittable? (subr rf-st (rf-vals) bool)
  (lambda (args)
    (iterate loop rf-st ((args rf-vals args) (n int 1) (any? bool #f)) bool
      (cond ((null? args) (and any? (<= n max-call-split)))
            ((rf-union? (car args)) (loop (cdr args) (* n (list-length (union-members (car args)))) #t))
            (else (loop (cdr args) n any?)))))))
(hide (define split-args (subr rf-eff (rf-ctx rf-vals (subr rf-eff (rf-ctx rf-vals) rf-value)) rf-value)
  (lambda (ctx args k)
    (iterate loop rf-eff ((before rf-vals nil) (after rf-vals args) (ctx rf-ctx ctx)) rf-value
      (cond ((null? after) (k ctx (reverse before)))
            ((rf-union? (car after)) (join-union ctx (car after) (lambda ((ctx rf-ctx) (v rf-value)) (loop (cons v before) (cdr after) ctx))))
            (else (loop (cons (car after) before) (cdr after) ctx)))))))

(hide (define apply-closure (subr rf-eff (rf-ctx rf-closure rf-vals rf-value) rf-value)
  (lambda (ctx f args src)
    (let-fields f ((env #:env) (f-code #:code)) (let* ((code f-code)
           (required (extract code #:required))
           (n (list-length args)))
      (let-fields code ((rest #:rest) (body #:body) (size #:size)) (begin
        (unless (if rest (>= n required) (= n required))
          (fail! ctx 'error (describe-call src "wrong number of arguments")))
        (let ((frame (new-frame size env)))
          (begin
            (iterate loop rf-st ((i int 1) (args rf-vals args)) unit
              (cond ((<= i required) (begin (array-set! frame i (car args)) (loop (+ i 1) (cdr args))))
                    (rest (array-set! frame i (rf-list args)))
                    (else #u)))
            (count-call! ctx)
            (body frame (unwind ctx f src)))))))))))

"The context for an activation of closure f: the unwinding alist maps
closures to (depth . count)."
(define unwind (subr rf-eff (rf-ctx rf-closure rf-value) rf-ctx)
  (lambda (ctx f src)
    (let* ((alist (ctx-unwind ctx))
           (entry (iterate find rf-st ((l rf-unwinds alist)) (sumof (#:none unit) (#:some rf-unwind))
                    (cond ((null? l) (sum #:none #u)) ((eq? (extract (car l) #:f) f) (sum #:some (car l))) (else (find (cdr l))))))
           (depth (ctx-depth ctx)))
      (tagcase entry
        (#:none u (make-ctx (ctx-pc ctx) depth (cons (product (#:f f) (#:depth depth) (#:count 0)) alist)))
        (#:some e
          (let-fields e ((e-depth #:depth) (e-count #:count)) (if (> depth e-depth)
              (let ((count (+ e-count 1))
                    (bound (session-unwind-bound)))
                (begin
                  (if-so (> count bound)
                    (fail! ctx 'unwind (string-append "unwinding " (symbol->string (extract (extract f #:code) #:name))
                                                      " more than " (int->string bound) " times")))
                  (make-ctx (ctx-pc ctx) depth (cons (product (#:f f) (#:depth depth) (#:count count)) alist))))
              ctx)))))))

(define reraise rf-value
  (make-primitive 'raise (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value)) (raise! ctx (car args) #f rf-true))))

(hide (define call-with-values-value rf-value
  (make-primitive 'call-with-values
                  (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                    (begin
                      (unless (= (list-length args) 2) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                      (spread ctx (apply-value ctx (car args) nil src)
                              (lambda ((ctx rf-ctx) (vs rf-vals)) (apply-value ctx (car (cdr args)) vs src))))))))

(hide (define apply-value* rf-value
  (make-primitive 'apply (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value)) (apply-value ctx (car args) (rf-elements (car (cdr args))) src)))))
(define no-clause rf-value
  (make-primitive 'case-lambda (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                                 (begin (fail! ctx 'error (describe-call src "no clause of case-lambda takes this many arguments")) rf-unspecified))))


;;; ------------------------------------------------------------ libraries

(define-type export-binding (productof (#:name symbol) (#:cell (sumof (#:none unit) (#:some rf-slots))) (#:macro (sumof (#:none unit) (#:some rf-macro)))))
(define-type library
  (productof (#:name rf-value) (#:genv rf-genv) (#:exports (listof export-binding acyclic)) (#:form rf-value) (#:defined symbols)))
(define libraries (ref (listof library acyclic) @rf) (new nil))
"The library being loaded (#f: none)."
(hide (define current-library (ref rf-value @rf) (new rf-false)))

"For playback: the libraries loaded, in order: name, form, defined."
(define-type loaded-library (productof (#:name rf-value) (#:form rf-value) (#:defined symbols)))
(define loaded-libraries (subr rf-st () (listof loaded-library acyclic))
  (lambda () (map (lambda ((l library)) (let-fields l ((name #:name) (form #:form) (defined #:defined)) (product (#:name name) (#:form form) (#:defined defined))))
                  (the (listof library acyclic) (reverse (get libraries))))))

(hide (define find-library (subr rf-st (rf-value) (sumof (#:none unit) (#:some library)))
  (lambda (name)
    (iterate loop rf-st ((ls (listof library acyclic) (get libraries))) (sumof (#:none unit) (#:some library))
      (cond ((null? ls) (sum #:none #u)) ((equal-datum? (extract (car ls) #:name) name) (sum #:some (car ls))) (else (loop (cdr ls))))))))
(hide (define known-library? (subr rf-eff (rf-value) bool)
  (lambda (name) (or (builtin-library? name) (tagcase (find-library name) (#:some l #t) (#:none u #f)) (not (string=? (find-library-file name) ""))))))

"Library name, loaded from its file if need be."
(hide (define get-library (subr rf-eff (rf-value rf-ctx) library)
  (lambda (name ctx)
    (tagcase (find-library name)
      (#:some l l)
      (#:none u
        (let ((file (find-library-file name)))
          (begin
            (if-so (string=? file "") (syntax-error "library not found (see --library-path)" name))
            (for-each (lambda ((form rf-value))
                        (if (and (rf-pair? form) (keyword? (rf-car form) 'define-library))
                            (define-library! form (directory-of file) ctx)
                            (syntax-error (string-append "expected define-library in " file) form)))
                      (read-forms file))
            (tagcase (find-library name)
              (#:some l l)
              (#:none u (begin (syntax-error (string-append file " does not define library") name)
                             (product (#:name name) (#:genv (get globals)) (#:exports nil) (#:form rf-nil) (#:defined nil))))))))))))

(hide (define import! (subr rf-eff (rf-value rf-ctx) unit)
  (lambda (set ctx)
    (let ((name (import-set-library set syntax-error)))
      (unless (builtin-library? name)
        (let* ((lib (get-library name ctx))
               (exports (extract lib #:exports)))
          (for-each (lambda ((b binding-name))
                      (let-fields b ((local #:local) (name #:name)) (let ((binding (iterate find rf-st ((l (listof export-binding acyclic) exports)) export-binding
                                       (if (eq? (extract (car l) #:name) name) (car l) (find (cdr l))))))
                        (let-fields binding ((macro #:macro) (cell #:cell)) (tagcase cell
                          (#:some c (begin (table-set! (extract (get globals) #:macros) local (sum #:none #u))
                                         (table-set! (extract (get globals) #:cells) local c)))
                          (#:none u (table-set! (extract (get globals) #:macros) local macro)))))))
                    (import-set-names set (map (lambda ((e export-binding)) (extract e #:name)) exports) syntax-error))))))))

"(define-library name declaration …), with includes relative to dir."
(hide (define define-library! (subr rf-eff (rf-value string rf-ctx) unit)
  (lambda (x dir ctx)
    (begin
      (unless (and (rf-list? x) (rf-pair? (rf-cdr x)) (rf-list? (rf-cadr x))) (syntax-error "bad define-library" (strip x)))
      (let* ((name (strip (rf-cadr x)))
             (decls (expand-declarations (rf-elements (rf-cddr x)) dir known-library? syntax-error))
             (bodies (the rf-vals (apply append (map (lambda ((d rf-value)) (if (keyword? (rf-car d) 'begin) (rf-elements (rf-cdr d)) nil)) decls))))
             (defined (defined-names bodies syntax-error))
             (genv (new-genv (sum #:some (get builtin-genv))))
             (outer-genv (get globals))
             (outer-library (get current-library)))
        (let-fields defined ((vars #:vars)) (begin
          (tagcase (find-library name) (#:some l (syntax-error "library defined twice" name)) (#:none u #u))
          (set globals genv)
          (set current-library name)
          ;; Its own definitions shadow what it inherits, from the start.
          (for-each (lambda ((v symbol)) (begin (own-cell! v genv) #u)) vars)
          (let ((exports (the (ref (listof export-binding acyclic) @rf) (new nil))))
            (begin
              (rf-protect
               (lambda ()
                 (begin
                   (for-each (lambda ((d rf-value))
                               (let ((h (strip-name (rf-sym-of (rf-car d)))))
                                 (cond ((eq? h 'import) (for-each (lambda ((set rf-value)) (import! set ctx)) (rf-elements (rf-cdr d))))
                                       ((eq? h 'begin) (load-program! (rf-elements (rf-cdr d)) ctx))
                                       (else #u))))
                             decls)
                   (set exports
                        (map (lambda ((e binding-name))
                               (let-fields e ((local #:local) (name #:name)) (tagcase (global-macro name genv)
                                 (#:some m (the export-binding (product (#:name local) (#:cell (sum #:none #u)) (#:macro (sum #:some m)))))
                                 (#:none u (the export-binding (product (#:name local) (#:cell (sum #:some (global-cell-in name genv))) (#:macro (sum #:none #u))))))))
                             (parse-exports (apply append (map (lambda ((d rf-value)) (if (keyword? (rf-car d) 'export) (rf-elements (rf-cdr d)) nil)) decls))
                                            syntax-error)))
                   rf-unspecified))
               (lambda () (begin (set globals outer-genv) (set current-library outer-library))))
              (set globals outer-genv)
              (set current-library outer-library)
              (set libraries (cons (product (#:name name) (#:genv genv) (#:exports (get exports))
                                            (#:form (rf-cons (q 'define-library) (rf-cons name (rf-list decls))))
                                            (#:defined vars))
                                   (get libraries))))))))))))

;;; ------------------------------------------------------------ proofs

"(define-proof (name option …) body …), an option (unwind n), (split),
(stub f …) or (for-contract f)."
(hide (define define-proof! (subr rf-eff (rf-value) unit)
  (lambda (x)
    (begin
      (unless (and (rf-pair? (rf-cdr x)) (rf-pair? (rf-cadr x)) (rf-symbol? (rf-car (rf-cadr x))) (rf-pair? (rf-cddr x)))
        (syntax-error "bad define-proof" x))
      (let ((name (strip-name (rf-sym-of (rf-car (rf-cadr x)))))
            (unwind (the (ref int @rf) (new -1)))
            (split (the (ref bool @rf) (new #f)))
            (stubs (the (ref symbols @rf) (new nil)))
            (for-contract (the (ref (sumof (#:none unit) (#:some symbol)) @rf) (new (sum #:none #u)))))
        (begin
          (for-each (lambda ((option rf-value))
                      (cond ((and (head-is? option 'unwind) (rf-pair? (rf-cdr option)) (rf-exact-integer? (rf-cadr option)))
                             (set unwind (rf-int-of (rf-cadr option))))
                            ((and (head-is? option 'split) (rf-null? (rf-cdr option))) (set split #t))
                            ((and (head-is? option 'stub) (rf-list? option) (iterate all rf-st ((l rf-value (rf-cdr option))) bool
                                                                              (or (rf-null? l) (and (rf-symbol? (rf-car l)) (all (rf-cdr l))))))
                             (set stubs (append (get stubs) (map rf-sym-of (rf-elements (rf-cdr option))))))
                            ((and (head-is? option 'for-contract) (rf-pair? (rf-cdr option)) (rf-symbol? (rf-cadr option)) (rf-null? (rf-cddr option)))
                             (set for-contract (sum #:some (rf-sym-of (rf-cadr option)))))
                            (else (syntax-error "bad define-proof option" option))))
                    (rf-elements (strip (rf-cdr (rf-cadr x)))))
          (let ((body ((compile (rf-cons (q 'lambda) (rf-cons rf-nil (rf-cddr x))) nil (rf-sym name) no-tail) no-slots (make-ctx rf-true 0 nil))))
            (set the-proofs (cons (product (#:name name) (#:unwind (get unwind)) (#:split (get split)) (#:stubs (get stubs)) (#:for-contract (get for-contract))
                                           (#:body body) (#:source x) (#:library (get current-library)))
                                  (get the-proofs))))))))))

;;; ------------------------------------------------------------ contracts

(define-type labelled (productof (#:label string) (#:closure rf-value)))
(define-type pin (productof (#:kind symbol) (#:object rf-value) (#:index rf-value) (#:value rf-value)))
(define-type contract
  (productof (#:name symbol) (#:requires (listof labelled acyclic)) (#:ensures (listof labelled acyclic)) (#:olds rf-vals)
             (#:modifies (listof modifies-clause acyclic)) (#:shape rf-value) (#:decreases (sumof (#:none unit) (#:some labelled)))
             (#:raises rf-value) (#:signals (listof labelled acyclic)) (#:body rf-value) (#:pins (listof pin acyclic))))
(define contracts (ref (listof contract acyclic) @rf) (new nil))
"Contracts whose shape is their result's type's (returns-typed)."
(hide (define typed-returns (ref symbols @rf) (new nil)))
(define contract-defined? (subr rf-st (symbol) bool)
  (lambda (name) (iterate f rf-st ((l (listof contract acyclic) (get contracts))) bool
                   (and (pair? l) (or (eq? (extract (car l) #:name) name) (f (cdr l)))))))
"The measure of the call of mode-for-contract being checked, or #f."
(hide (define contract-measure (ref rf-value @rf) (new rf-false)))
(define measure (subr rf-eff (rf-ctx string rf-value) rf-value)
  (lambda (ctx label v) (if (int-like? v) v (begin (fail! ctx 'error (string-append label ": not an integer")) v))))

"The proof being checked, for how calls of contracts work."
(hide (define mode-stubs (ref symbols @rf) (new nil)))
(hide (define mode-for-contract (ref (sumof (#:none unit) (#:some symbol)) @rf) (new (sum #:none #u))))
(hide (define contract-calls (ref int @rf) (new 0)))
(define begin-proof-mode! (subr rf-st ((sumof (#:none unit) (#:some proof))) unit)
  (lambda (p)
    (begin
      (set mode-stubs (tagcase p (#:some pr (extract pr #:stubs)) (#:none u nil)))
      (set mode-for-contract (tagcase p (#:some pr (extract pr #:for-contract)) (#:none u (sum #:none #u))))
      (set abstraction (if (get fx26?) "the program is FX-26's, which playback does not run yet" ""))
      (set contract-measure rf-false)
      (set contract-calls 0))))
(define proof-abstraction (subr rf-st () string) (lambda () (get abstraction)))
(define proof-contract-calls (subr rf-st () int) (lambda () (get contract-calls)))
(hide (define for-contract-is? (subr rf-st (symbol) bool)
  (lambda (name) (tagcase (get mode-for-contract) (#:some n (eq? n name)) (#:none u #f)))))

"Record accessors by their record type and field index, for pins."
(define-type accessor-field (productof (#:prim rf-value) (#:rtd rf-rtd) (#:index int)))
(hide (define accessor-fields (ref (listof accessor-field acyclic) @rf) (new nil)))

(hide (define list-head-vals (subr rf-st (rf-vals int) rf-vals) (lambda (l k) (vals-head l k))))

"(define/contract (f . formals) clause … body …), or with existing the
closure f already is, (contract (f . formals) clause …) in contracts-for."
(hide (define define-contract! (subr rf-eff (rf-value rf-ctx rf-value) unit)
  (lambda (x ctx existing)
    (begin
      (unless (and (rf-list? x) (rf-pair? (rf-cdr x)) (rf-pair? (rf-cadr x)) (rf-symbol? (rf-car (rf-cadr x))))
        (syntax-error (if (rf-false? existing) "bad define/contract" "bad contract") x))
      (let* ((name (strip-name (rf-sym-of (rf-car (rf-cadr x)))))
             (formals (rf-cdr (rf-cadr x)))
             (closure (lambda ((formals rf-value) (e rf-value))
                        ((compile (L3 (q 'lambda) formals e) nil (rf-sym name) no-tail) no-slots ctx)))
             (label (lambda ((what string) (e rf-value)) (string-append what " of " (symbol->string name) ": " (datum->string e))))
             (requires (the (ref (listof labelled acyclic) @rf) (new nil)))
             ;; ensures and signals as (variable . e), modifies as (e . shape-list).
             (ensures (the (ref rf-vals @rf) (new nil)))
             (signals (the (ref rf-vals @rf) (new nil)))
             (modifies (the (ref rf-vals @rf) (new nil)))
             (shape (the (ref rf-value @rf) (new rf-false)))
             (decreases (the (ref (sumof (#:none unit) (#:some labelled)) @rf) (new (sum #:none #u))))
             (raises (the (ref rf-value @rf) (new rf-false))))
        (iterate loop rf-eff ((forms rf-value (rf-cddr x))) unit
          (let ((clause (if (and (rf-pair? forms) (rf-pair? (rf-car forms)) (rf-symbol? (rf-caar forms))) (strip-name (rf-sym-of (rf-caar forms))) '||)))
            (cond ((eq? clause 'requires)
                   (begin (set requires (append (get requires) (map (lambda ((e rf-value)) (product (#:label (label "precondition" e)) (#:closure (closure formals e))))
                                                                   (rf-elements (rf-cdar forms)))))
                          (loop (rf-cdr forms))))
                  ((eq? clause 'ensures)
                   (let ((c (rf-car forms)))
                     (begin
                       (unless (and (rf-pair? (rf-cdr c)) (rf-pair? (rf-cadr c)) (rf-symbol? (rf-car (rf-cadr c))) (rf-null? (rf-cdr (rf-cadr c))))
                         (syntax-error "bad ensures (expected (ensures (result) e ...))" c))
                       (set ensures (vals-append (get ensures) (map (lambda ((e rf-value)) (rf-cons (rf-car (rf-cadr c)) e)) (rf-elements (rf-cddr c)))))
                       (loop (rf-cdr forms)))))
                  ((eq? clause 'signals)
                   (let ((c (rf-car forms)))
                     (begin
                       (unless (and (rf-pair? (rf-cdr c)) (rf-pair? (rf-cadr c)) (rf-symbol? (rf-car (rf-cadr c))) (rf-null? (rf-cdr (rf-cadr c))))
                         (syntax-error "bad signals (expected (signals (e) e ...))" c))
                       (set signals (vals-append (get signals) (map (lambda ((e rf-value)) (rf-cons (rf-car (rf-cadr c)) e)) (rf-elements (rf-cddr c)))))
                       (loop (rf-cdr forms)))))
                  ((eq? clause 'raises)
                   (begin
                     (unless (and (= (rf-length (rf-car forms)) 2) (shape? (strip (rf-cadr (rf-car forms)))))
                       (syntax-error "bad raises (expected a shape)" (rf-car forms)))
                     (set raises (strip (rf-cadr (rf-car forms))))
                     (loop (rf-cdr forms))))
                  ((eq? clause 'modifies)
                   (let ((c (rf-car forms)))
                     (begin
                       (unless (and (<= 2 (rf-length c)) (<= (rf-length c) 3) (or (rf-null? (rf-cddr c)) (shape? (strip (rf-caddr c)))))
                         (syntax-error "bad modifies (expected (modifies e [shape]))" c))
                       (set modifies (vals-append (get modifies) (list (rf-cons (rf-cadr c) (strip (rf-cddr c))))))
                       (loop (rf-cdr forms)))))
                  ;; (returns-typed shape), fx26.fx's: the shape a stub
                  ;; gives, from the result's type, which the type
                  ;; system answers for; so the result is not checked
                  ;; against it.
                  ((eq? clause 'returns-typed)
                   (begin
                     (set shape (strip (rf-cadr (rf-car forms))))
                     (set typed-returns (cons name (get typed-returns)))
                     (loop (rf-cdr forms))))
                  ((eq? clause 'returns)
                   (begin
                     (unless (and (= (rf-length (rf-car forms)) 2) (shape? (rf-cadr (rf-car forms))))
                       (syntax-error "bad returns (expected a shape)" (rf-car forms)))
                     (set shape (strip (rf-cadr (rf-car forms))))
                     (loop (rf-cdr forms))))
                  ((eq? clause 'decreases)
                   (begin
                     (unless (= (rf-length (rf-car forms)) 2) (syntax-error "bad decreases (expected (decreases e))" (rf-car forms)))
                     (set decreases (sum #:some (product (#:label (string-append "(decreases " (datum->string (rf-cadr (rf-car forms))) ") of " (symbol->string name)))
                                                       (#:closure (closure formals (rf-cadr (rf-car forms)))))))
                     (loop (rf-cdr forms))))
                  (else
                   (begin
                     (if-so (and (rf-null? forms) (rf-false? existing)) (syntax-error "define/contract without a body" x))
                     (if-so (and (rf-pair? forms) (not (rf-false? existing))) (syntax-error "contract with a body" x))
                     (if-so (and (pair? (get signals)) (rf-false? (get raises))) (syntax-error "signals without (raises shape)" x))
                     (let* ((ex (extract-olds (map rf-cdr (vals-append (get ensures) (get signals)))))
                            (es (extract ex #:exprs)) (olds (extract ex #:olds))
                            (old-vars (rf-list (map (lambda ((o old-entry)) (rf-sym (extract o #:var))) olds)))
                            (n-ensures (list-length (get ensures)))
                            (conditions (lambda ((what string) (ps rf-vals) (es rf-vals))
                                          (map2 (lambda ((p rf-value) (e rf-value))
                                                    (product (#:label (label what (rf-cdr p)))
                                                             (#:closure (closure (rf-cons (rf-car p) (rf-append2 old-vars formals)) e))))
                                                  ps es)))
                            (pins (pins-of (get ensures) (list-head-vals es n-ensures)
                                           (lambda ((p rf-value) (e rf-value)) (closure (rf-cons (rf-car p) (rf-append2 old-vars formals)) e))))
                            (ens (conditions "postcondition" (get ensures) (list-head-vals es n-ensures)))
                            (sigs (conditions "raise condition" (get signals) (vals-tail es n-ensures)))
                            (mods (map (lambda ((m rf-value)) (modifies-target name formals closure m)) (get modifies)))
                            (old-closures (map (lambda ((o old-entry)) (closure formals (extract o #:expr))) olds))
                            (body (if (rf-false? existing)
                                      ((compile (rf-cons (q 'lambda) (rf-cons formals forms)) nil (rf-sym name) no-tail) no-slots ctx)
                                      existing))
                            (c (the contract (product (#:name name) (#:requires (get requires)) (#:ensures ens) (#:olds old-closures) (#:modifies mods)
                                                      (#:shape (get shape)) (#:decreases (get decreases)) (#:raises (get raises)) (#:signals sigs)
                                                      (#:body body) (#:pins pins)))))
                       (begin
                         (set contracts (cons c (get contracts)))
                         (define-global! name (make-primitive name (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value)) (call-contracted ctx c args src))))))))))))))))

"A stub writes what its postconditions say a place it modifies holds. A pin
is a postcondition (= place e) (or eq?, eqv?, equal?, either way round),
place (vector-ref v i) or (accessor x)."
(hide (define pins-of (subr rf-eff (rf-vals rf-vals (subr rf-eff (rf-value rf-value) rf-value)) (listof pin acyclic))
  (lambda (ps es closure)
    (letrec ((expand-head (subr rf-eff (rf-value) rf-value)
               (lambda (x)
                 (tagcase (if (rf-pair? x) (resolve-value nil (rf-car x)) (sum #:none #u))
                   (#:some r (tagcase r (#:macro m (expand-head (expand nil m x))) (else y x)))
                   (#:none u x))))
             (place (subr rf-eff (rf-value rf-value) (sumof (#:none unit) (#:some pin)))
               (lambda (p x)
                 (let ((x (expand-head x)))
                   (if (and (rf-pair? x) (rf-list? x))
                       (cond ((and (= (rf-length x) 3) (eq? (head-keyword nil (rf-car x)) 'vector-ref))
                              ;; shakedown's (vector 'vector o i): Twobit makes i first.
                              (let* ((i (closure p (rf-caddr x))) (o (closure p (rf-cadr x))))
                                (sum #:some (product (#:kind 'vector) (#:object o) (#:index i) (#:value rf-false)))))
                             ((and (= (rf-length x) 2) (rf-symbol? (rf-car x)))
                              (let* ((i (closure p (rf-car x))) (o (closure p (rf-cadr x))))
                                (sum #:some (product (#:kind 'field) (#:object o) (#:index i) (#:value rf-false)))))
                             (else (sum #:none #u)))
                       (sum #:none #u)))))
             (loop (subr rf-eff (rf-vals rf-vals (listof pin acyclic)) (listof pin acyclic))
               (lambda (ps es acc)
                 (if (null? ps) (the (listof pin acyclic) (reverse acc))
                     (let* ((e (expand-head (car es)))
                            (p (car ps))
                            (pin (the (sumof (#:none unit) (#:some pin)) (if (and (rf-pair? e) (rf-list? e) (= (rf-length e) 3)
                                          (symbols-member? (head-keyword nil (rf-car e)) (list '= 'eq? 'eqv? 'equal?)))
                                     ;; shakedown's (let ((a …) (b …)) …): b first.
                                     (let* ((b (place p (rf-caddr e))) (a (place p (rf-cadr e))))
                                       (tagcase a
                                         (#:some pa (let-fields pa ((kind #:kind) (object #:object) (index #:index)) (the (sumof (#:none unit) (#:some pin)) (sum #:some (product (#:kind kind) (#:object object) (#:index index) (#:value (closure p (rf-caddr e))))))))
                                         (#:none u (tagcase b
                                                   (#:some pb (let-fields pb ((kind #:kind) (object #:object) (index #:index)) (the (sumof (#:none unit) (#:some pin)) (sum #:some (product (#:kind kind) (#:object object) (#:index index) (#:value (closure p (rf-cadr e))))))))
                                                   (#:none u (sum #:none #u))))))
                                     (sum #:none #u)))))
                       (loop (cdr ps) (cdr es) (tagcase pin (#:some x (cons x acc)) (#:none u acc))))))))
      (loop ps es nil)))))

"Write the pins of c after a stub has havocked its targets and assumed its
postconditions."
(define-type place-write (productof (#:vec rf-slots) (#:i int) (#:value rf-value)))
(hide (define write-pins! (subr rf-eff (rf-ctx contract (listof footprint-of acyclic) rf-vals rf-value) unit)
  (lambda (ctx c targets env src)
    (let ((places (map (lambda ((pin pin))
                         ;; shakedown's (let ((object …) (index …) (value …)) …): value first.
                         (let-fields pin ((kind #:kind) (pin-value #:value) (pin-index #:index) (pin-object #:object)) (let* ((value (apply-value ctx pin-value env src))
                                (index (apply-value ctx pin-index env src))
                                (object (apply-value ctx pin-object env src)))
                           (if (eq? kind 'vector)
                               (if (and (rf-vector? object) (rf-exact-integer? index) (< -1 (rf-int-of index)) (< (rf-int-of index) (array-length (rf-slots-of object))))
                                   (the (sumof (#:none unit) (#:some place-write)) (sum #:some (product (#:vec (rf-slots-of object)) (#:i (rf-int-of index)) (#:value value))))
                                   (sum #:none #u))
                               (tagcase (accessor-field-of index)
                                 (#:some f (let-fields f ((rtd #:rtd) (index #:index)) (if (and (rf-inst? object) (same-rtd? (instance-rtd object) rtd))
                                             (the (sumof (#:none unit) (#:some place-write)) (sum #:some (product (#:vec (instance-fields object)) (#:i index) (#:value value))))
                                             (sum #:none #u))))
                                 (#:none u (sum #:none #u)))))))
                       (extract c #:pins))))
      (for-each (lambda ((p (sumof (#:none unit) (#:some place-write))))
                  (tagcase p
                    (#:some w (let-fields w ((value #:value) (w-vec #:vec) (w-i #:i)) (let* ((vec w-vec) (i w-i)
                                   (g (t-or* (map (lambda ((gx allowed-target))
                                                    (let-fields gx ((t #:t) (g #:g)) (if (tagcase t
                                                          (#:field f (and (eq? (extract f #:object) vec) (= (extract f #:index) i)))
                                                          (#:whole v (eq? v vec)))
                                                        g rf-false)))
                                                  (targets-allowed targets)))))
                              (unless (rf-false? g)
                                (write! ctx vec i (merge g value (array-ref vec i)))))))
                    (#:none u #u)))
                places)))))
(hide (define accessor-field-of (subr rf-st (rf-value) (sumof (#:none unit) (#:some accessor-field)))
  (lambda (p)
    (iterate find rf-st ((l (listof accessor-field acyclic) (get accessor-fields))) (sumof (#:none unit) (#:some accessor-field))
      (cond ((null? l) (sum #:none #u)) ((rf-eqv? (extract (car l) #:prim) p) (sum #:some (car l))) (else (find (cdr l))))))))

"(contracts-for library-name form …): contracts for procedures the library
defines, given outside it, in its namespace."
(hide (define contracts-for! (subr rf-eff (rf-value rf-ctx) unit)
  (lambda (x ctx)
    (begin
      (unless (and (rf-list? x) (rf-pair? (rf-cdr x)) (rf-list? (strip (rf-cadr x)))) (syntax-error "bad contracts-for" (strip x)))
      (let* ((lib (get-library (strip (rf-cadr x)) ctx))
             (outer-genv (get globals))
             (outer-library (get current-library))
             (restore! (lambda () (begin (set globals outer-genv) (set current-library outer-library)))))
        (let-fields lib ((genv #:genv) (lib-name #:name)) (begin
          (set globals genv)
          (set current-library lib-name)
          (rf-protect
           (lambda ()
             (begin
               (for-each
                (lambda ((form rf-value))
                  (if (and (rf-pair? form) (keyword? (rf-car form) 'contract))
                      (let* ((f (if (and (rf-pair? (rf-cdr form)) (rf-pair? (rf-cadr form))) (rf-cadr form) rf-false))
                             (name (if (and (rf-pair? f) (rf-symbol? (rf-car f))) (strip-name (rf-sym-of (rf-car f))) '||))
                             (v (if (and (not (eq? name '||)) (table-has? (extract (get globals) #:cells) name))
                                    (array-ref (table-ref (extract (get globals) #:cells) name no-slots) 0)
                                    rf-false)))
                        (begin
                          (unless (rf-closure? v)
                            (syntax-error "contract for what the library does not define as a procedure" (strip form)))
                          (define-contract! form ctx v)))
                      (load-program! (list form) ctx)))
                (rf-elements (rf-cddr x)))
               rf-unspecified))
           restore!)
          (restore!))))))))

"(modifies e [shape]): e is (global name), or an expression of the formals
giving a vector, a record or a list of them; m is (e . shape-list)."
(hide (define modifies-target (subr rf-eff (symbol rf-value (subr rf-eff (rf-value rf-value) rf-value) rf-value) modifies-clause)
  (lambda (name formals closure m)
    (let* ((e (rf-car m))
           (part (modifies-part e (lambda ((i rf-value)) (sum #:closure (closure formals i))))))
      (product (#:label (string-append "(modifies " (datum->string e) ") of " (symbol->string name)))
               (#:target (cond ((and (rf-pair? e) (keyword? (rf-car e) 'global))
                              (begin
                                (unless (and (= (rf-length e) 2) (rf-symbol? (rf-cadr e))) (syntax-error "bad modifies (expected (global name))" e))
                                (the mod-target (sum #:cell (global-cell (strip-name (rf-sym-of (rf-cadr e))))))))
                             ((tagcase part (#:none u #f) (else y #t)) (the mod-target (sum #:closure (closure formals (rf-cadr e)))))
                             (else (the mod-target (sum #:closure (closure formals e))))))
               (#:shape (if (rf-pair? (rf-cdr m)) (rf-cadr m) rf-false))
               (#:description (datum->string e))
               (#:part part))))))

"For (field e name), the field; for (slot e i), the index's code; else none."
(hide (define modifies-part (subr rf-eff (rf-value (subr rf-eff (rf-value) mod-target)) mod-part)
  (lambda (e compile)
    (cond ((and (rf-pair? e) (keyword? (rf-car e) 'field))
           (begin
             (unless (and (rf-list? e) (= (rf-length e) 3) (rf-symbol? (strip (rf-caddr e)))) (syntax-error "bad modifies (expected (field e name))" (strip e)))
             (sum #:field (strip-name (rf-sym-of (rf-caddr e))))))
          ((and (rf-pair? e) (keyword? (rf-car e) 'slot))
           (begin
             (unless (and (rf-list? e) (= (rf-length e) 3)) (syntax-error "bad modifies (expected (slot e i))" (strip e)))
             (sum #:slot (compile (rf-caddr e)))))
          (else (sum #:none #u))))))

"The slots-vectors a modifies clause names, on entry: the clause, and
(guard . target)s."
(define-type footprint-of (productof (#:clause modifies-clause) (#:targets (listof allowed-target acyclic))))
(hide (define targets-allowed (subr rf-st ((listof footprint-of acyclic)) (listof allowed-target acyclic))
  (lambda (ts) (if (null? ts) nil (append (extract (car ts) #:targets) (targets-allowed (cdr ts)))))))
(define-type maybe-target (productof (#:g rf-value) (#:t (sumof (#:none unit) (#:some target)))))
(hide (define some-whole (subr rf-st (rf-slots) (sumof (#:none unit) (#:some target))) (lambda (v) (sum #:some (sum #:whole v)))))
(hide (define some-field (subr rf-st (rf-slots int) (sumof (#:none unit) (#:some target))) (lambda (v i) (sum #:some (sum #:field (product (#:object v) (#:index i)))))))
(hide (define no-target (sumof (#:none unit) (#:some target)) (sum #:none #u)))

(hide (define modifies-footprints (subr rf-eff (rf-ctx contract rf-vals rf-value) (listof footprint-of acyclic))
  (lambda (ctx c args src)
    (footprints ctx (extract c #:modifies)
                (lambda ((t mod-target)) (tagcase t (#:closure f (apply-value ctx f args src)) (#:cell c rf-false) (#:code p rf-false)))))))

(define footprints (subr rf-eff (rf-ctx (listof modifies-clause acyclic) (subr rf-eff (mod-target) rf-value)) (listof footprint-of acyclic))
  (lambda (ctx ms value-of)
    (map (lambda ((m modifies-clause))
           (let-fields m ((label #:label) (m-target #:target) (m-part #:part) (description #:description)) (let* ((target m-target)
                  (part m-part)
                  (fp (tagcase target
                        (#:cell c (the (listof maybe-target acyclic) (list (product (#:g rf-true) (#:t (some-whole c))))))
                        (else y
                          (tagcase part
                            (#:field f (field-footprint rf-true (value-of target) f))
                            (#:slot s (slot-footprint ctx rf-true (value-of target) (value-of s) description))
                            (#:none u (map (lambda ((e footprint-entry))
                                             (let-fields e ((g #:g) (obj #:obj)) (product (#:g g) (#:t (tagcase obj (#:some o (some-whole o)) (#:none u no-target))))))
                                           (footprint rf-true (value-of target)))))))))
             (begin
               (for-each (lambda ((g+vec maybe-target))
                           (let-fields g+vec ((g #:g) (t #:t)) (tagcase t
                             (#:some x #u)
                             (#:none u (check! ctx 'contract-frame
                                             (string-append label
                                                            (tagcase part
                                                              (#:field f (string-append " is a record with a field " (symbol->string f) ", or a list of them"))
                                                              (#:slot s " is a vector with the slot, or a list of them")
                                                              (#:none u " is a vector, a record or a list of them")))
                                             (t-not g))))))
                         fp)
               (product (#:clause m)
                        (#:targets (the (listof allowed-target acyclic) (apply append (map (lambda ((x maybe-target)) (let-fields x ((g #:g) (x-t #:t)) (tagcase x-t (#:some t (the (listof allowed-target acyclic) (list (product (#:g g) (#:t t))))) (#:none u (the (listof allowed-target acyclic) nil))))) fp)))))))))
         ms)))

"As field-footprint, for slot i of vectors (i a concrete integer)."
(hide (define slot-footprint (subr rf-eff (rf-ctx rf-value rf-value rf-value string) (listof maybe-target acyclic))
  (lambda (ctx g v i description)
    (begin
      (unless (rf-exact-integer? i) (fail! ctx 'unsupported (string-append "(modifies " description "): a symbolic slot")))
      (iterate loop rf-eff ((ms rf-members (guarded-members g v))) (listof maybe-target acyclic)
        (if (null? ms) nil
            (let ((g (extract (car ms) #:g)) (x (extract (car ms) #:v)))
              (append (cond ((and (rf-vector? x) (< -1 (rf-int-of i)) (< (rf-int-of i) (array-length (rf-slots-of x))))
                             (list (product (#:g g) (#:t (some-field (rf-slots-of x) (rf-int-of i))))))
                            ((rf-pair? x) (let* ((a (slot-footprint ctx g (rf-car x) i description)) (d (slot-footprint ctx g (rf-cdr x) i description))) (append a d)))
                            ((rf-null? x) nil)
                            (else (list (product (#:g g) (#:t no-target)))))
                      (loop (cdr ms))))))))))

"As footprint does, for the field of records v names."
(hide (define field-footprint (subr rf-eff (rf-value rf-value symbol) (listof maybe-target acyclic))
  (lambda (g v field)
    (iterate loop rf-eff ((ms rf-members (guarded-members g v))) (listof maybe-target acyclic)
      (if (null? ms) nil
          (let ((g (extract (car ms) #:g)) (x (extract (car ms) #:v)))
            (append (cond ((and (rf-inst? x) (symbols-member? field (extract (instance-rtd x) #:fields)))
                           (let ((fs (extract (instance-rtd x) #:fields)))
                             (list (product (#:g g) (#:t (some-field (instance-fields x) (- (list-length fs) (list-length (symbols-from field fs)))))))))
                          ((rf-pair? x) (let* ((a (field-footprint g (rf-car x) field)) (d (field-footprint g (rf-cdr x) field))) (append a d)))
                          ((rf-null? x) nil)
                          (else (list (product (#:g g) (#:t no-target)))))
                    (loop (cdr ms)))))))))
(hide (define symbols-from (subr rf-st (symbol symbols) symbols)
  (lambda (s l) (cond ((null? l) nil) ((eq? (car l) s) l) (else (symbols-from s (cdr l)))))))

(hide (define old-values (subr rf-eff (rf-ctx contract rf-vals rf-value) rf-vals)
  (lambda (ctx c args src) (map (lambda ((o rf-value)) (apply-value ctx o args src)) (extract c #:olds)))))

(hide (define call-contracted (subr rf-eff (rf-ctx contract rf-vals rf-value) rf-value)
  (lambda (ctx c args src)
    (let-fields c ((requires #:requires) (shape #:shape) (decreases #:decreases) (c-name #:name) (c-body #:body)) (let* ((name c-name)
           (body c-body)
           (inside? (tagcase body
                      (#:closure b (letrec ((f (subr rf-st (rf-unwinds) bool) (lambda (l) (and (pair? l) (or (eq? (extract (car l) #:f) b) (f (cdr l)))))))
                                   (f (ctx-unwind ctx))))
                      (else x #f))))
      (cond ((or (symbols-member? name (get mode-stubs)) (and inside? (for-contract-is? name)))
             (call-stub ctx c args src))
            ((for-contract-is? name)
             (begin
               (set contract-calls (+ 1 (get contract-calls)))
               (for-each (lambda ((p labelled)) (assume! ctx (truth (apply-value ctx (extract p #:closure) args src)))) requires)
               (let* ((outer-measure (get contract-measure))
                      (m (tagcase decreases
                           (#:some d (let-fields d ((label #:label) (closure #:closure)) (measure ctx label (apply-value ctx closure args src))))
                           (#:none u rf-false)))
                      (checked (unless (rf-false? m)
                                 (check! ctx 'contract (string-append (tagcase decreases (#:some d (extract d #:label)) (#:none u "")) " is not negative")
                                         (t-<= (rf-int 0) m))
                                 (set contract-measure m)))
                      (olds (old-values ctx c args src))
                      (targets (modifies-footprints ctx c args src))
                      (r (watching-writes 'contract-frame
                                          (string-append (symbol->string name) (if (null? targets) " writes to something it did not allocate"
                                                                                  " writes to something it did not allocate or name in (modifies ...)"))
                                          (targets-allowed targets)
                                          (lambda () (call-body ctx c args src olds (sum #:some (lambda ((ctx rf-ctx)) (check-leaves ctx c targets))))))))
                 (begin
                   (set contract-measure outer-measure)
                   (check-postconditions ctx c olds args r src)
                   (unless (or (rf-false? shape) (symbols-member? name (get typed-returns)))
                     (check! ctx 'contract-frame
                             (string-append "the result of " (symbol->string name) " fits " (datum->string (L2 (q 'returns) shape)))
                             (fits shape r)))
                   (check-leaves ctx c targets)
                   r))))
            (else
             (begin
               (check-preconditions ctx c args src)
               (let* ((olds (old-values ctx c args src))
                      (r (call-body ctx c args src olds (sum #:none #u))))
                 (begin (check-postconditions ctx c olds args r src) r))))))))))

"What the stub would havoc, the body must leave in the shape."
(hide (define check-leaves (subr rf-eff (rf-ctx contract (listof footprint-of acyclic)) unit)
  (lambda (ctx c targets)
    (for-each
     (lambda ((t footprint-of))
       (let-fields t ((clause #:clause) (targets #:targets)) (let ((shape (extract clause #:shape)))
         (unless (rf-false? shape)
           (check! ctx 'contract-frame
                   (string-append "what " (symbol->string (extract c #:name)) " leaves in " (extract clause #:description) " fits " (datum->string shape))
                   (t-and* (map (lambda ((g+vec allowed-target))
                                  (let-fields g+vec ((g #:g) (g+vec-t #:t)) (t-implies g (t-and* (map (lambda ((v rf-value)) (fits shape v)) (target-values g+vec-t))))))
                                targets)))))))
     targets))))
(hide (define target-values (subr rf-st (target) rf-vals)
  (lambda (x) (tagcase x (#:field f (let-fields f ((object #:object) (index #:index)) (list (array-ref object index)))) (#:whole v (slots-list v))))))

"A contract's procedure may raise to its caller only what its raises clause
allows, meeting its signals conditions."
(hide (define call-body (subr rf-eff (rf-ctx contract rf-vals rf-value rf-vals (sumof (#:none unit) (#:some (subr rf-eff (rf-ctx) unit)))) rf-value)
  (lambda (ctx c args src olds on-raise)
    (let-fields c ((body #:body) (signals #:signals) (c-name #:name) (raises #:raises)) (let ((name c-name) (shape raises))
      (if (rf-false? shape)
          (barrier (raise-label name shape) (lambda () (apply-value ctx body args src)))
          (catching ctx
                    (lambda ((ctx rf-ctx)) (apply-value ctx body args src))
                    (lambda ((ctx rf-ctx) (v rf-value))
                      (begin
                        ;; What does not fit fails, as at a barrier.
                        (barrier (raise-label name shape)
                                 (lambda ()
                                   (begin
                                     (for-each (lambda ((m rf-member))
                                                 (let-fields m ((v #:v) (g #:g)) (begin (raise! ctx v #f (let ((nf (t-not (fits shape v)))) (t-and g nf))) #u)))
                                               (guarded-members rf-true v))
                                     rf-unspecified)))
                        (for-each (lambda ((p labelled))
                                    (let-fields p ((label #:label) (closure #:closure)) (let ((ok (truth (apply-value ctx closure (cons v (vals-append olds args)) src))))
                                      (begin (at-source! src) (check! ctx 'contract label ok)))))
                                  signals)
                        (tagcase on-raise (#:some f (f ctx)) (#:none u #u))
                        (raise! ctx v #f rf-true)))
                    (sum #:none #u))))))))

(hide (define raise-label (subr rf-eff (symbol rf-value) string)
  (lambda (name shape)
    (if (rf-false? shape)
        (string-append (symbol->string name) " raised an exception, which its contract does not allow")
        (string-append (symbol->string name) " raised what its " (datum->string (L2 (q 'raises) shape)) " does not allow")))))

(hide (define call-stub (subr rf-eff (rf-ctx contract rf-vals rf-value) rf-value)
  (lambda (ctx c args src)
    (let-fields c ((name #:name) (decreases #:decreases) (shape #:shape) (raises #:raises) (signals #:signals) (ensures #:ensures)) (begin
      (set abstraction "the proof uses a contract as a stub")
      (check-preconditions ctx c args src)
      (tagcase decreases
        (#:some d (let-fields d ((label #:label) (closure #:closure)) (if-so (and (not (rf-false? (get contract-measure))) (for-contract-is? name))
                  (check! ctx 'contract (string-append label " at " (datum->string src))
                          (t-< (measure ctx label (apply-value ctx closure args src)) (get contract-measure))))))
        (#:none u #u))
      (if-so (rf-false? shape)
        (fail! ctx 'contract-frame (string-append (symbol->string name) " has no (returns shape), so it cannot be used as a stub")))
      (let* ((olds (old-values ctx c args src))
             (targets (modifies-footprints ctx c args src))
             (r (generate ctx shape (string-append "result of " (datum->string src)))))
        (begin
          (havoc! ctx targets (string-append " after " (datum->string src)) " has no shape, so it cannot be used as a stub")
          (let ((returns (lambda ((ctx rf-ctx))
                           (begin
                             (for-each (lambda ((p labelled)) (assume! ctx (truth (apply-value ctx (extract p #:closure) (cons r (vals-append olds args)) src))))
                                       ensures)
                             (write-pins! ctx c targets (cons r (vals-append olds args)) src)
                             r))))
            (if (rf-false? raises)
                (returns ctx)
                ;; It raises, or not, by a fresh boolean.
                (let ((raises? (fresh-constant! ctx sort-bool (string-append "whether " (datum->string src) " raises"))))
                  (join ctx
                        (list (make-arm raises?
                                        (lambda ((ctx rf-ctx))
                                          (let ((e (generate ctx raises (string-append "what " (datum->string src) " raises"))))
                                            (begin
                                              (for-each (lambda ((p labelled)) (assume! ctx (truth (apply-value ctx (extract p #:closure) (cons e (vals-append olds args)) src))))
                                                        signals)
                                              (raise! ctx e #f rf-true)))))
                              (make-arm (t-not raises?) returns))
                        #f)))))))))))

"Havoc what modifies clauses name: each slot gets a new value of the shape
(under the target's guard)."
(hide (define havoc! (subr rf-eff (rf-ctx (listof footprint-of acyclic) string string) unit)
  (lambda (ctx targets when no-shape)
    (for-each
     (lambda ((t footprint-of))
       (let-fields t ((clause #:clause) (targets #:targets)) (let ((shape (extract clause #:shape)))
         (begin
           (if-so (rf-false? shape) (fail! ctx 'contract-frame (string-append (extract clause #:label) no-shape)))
           (for-each
            (lambda ((g+vec allowed-target))
              (let-fields g+vec ((g+vec-t #:t) (g #:g)) (let* ((x g+vec-t)
                     (vec (tagcase x (#:field f (extract f #:object)) (#:whole v v)))
                     (havoc-slot! (lambda ((i int) (description string))
                                    (let ((v (generate ctx shape (string-append description when))))
                                      (write! ctx vec i (merge g v (array-ref vec i)))))))
                (tagcase x
                  (#:field f (havoc-slot! (extract f #:index) (extract clause #:description)))
                  (#:whole v (iterate loop rf-eff ((i int 0)) unit
                             (unless (>= i (array-length vec))
                               (havoc-slot! i (string-append "slot " (int->string i) " of " (extract clause #:description)))
                               (loop (+ i 1)))))))))
            targets)))))
     targets))))

"A contract's checks are placed at the call."
(hide (define check-preconditions (subr rf-eff (rf-ctx contract rf-vals rf-value) unit)
  (lambda (ctx c args src)
    (for-each (lambda ((p labelled))
                (let-fields p ((label #:label) (closure #:closure)) (let ((ok (truth (apply-value ctx closure args src))))
                  (begin (at-source! src) (check! ctx 'contract label ok)))))
              (extract c #:requires)))))
(hide (define check-postconditions (subr rf-eff (rf-ctx contract rf-vals rf-vals rf-value rf-value) unit)
  (lambda (ctx c olds args r src)
    (for-each (lambda ((p labelled))
                (let-fields p ((label #:label) (closure #:closure)) (let ((ok (truth (apply-value ctx closure (cons r (vals-append olds args)) src))))
                  (begin (at-source! src) (check! ctx 'contract label ok)))))
              (extract c #:ensures)))))

;;; ------------------------------------------------------------ records

"(define-record-type name (constructor field …) predicate (field accessor
[modifier]) …)"
(hide (define define-record-type! (subr rf-eff (rf-value) unit)
  (lambda (x)
    (begin
      (unless (and (<= 3 (rf-length x)) (rf-list? x)) (syntax-error "bad define-record-type" x))
      (let* ((type-name (if (rf-pair? (rf-cadr x)) (rf-car (rf-cadr x)) (rf-cadr x)))
             (ctor (rf-caddr x))
             (pred (rf-cadddr x))
             (specs (map (lambda ((s rf-value)) (if (rf-symbol? s) (L1 s) s)) (rf-elements (rf-cddddr x))))
             (fields (map (lambda ((s rf-value)) (rf-sym-of (rf-car s))) specs))
             (rt (make-record-type (rf-sym-of type-name) fields))
             (index (lambda ((field rf-value))
                      (letrec ((loop (subr rf-eff (symbols int) int)
                                 (lambda (fs i) (cond ((null? fs) (begin (syntax-error "not a field" field) 0))
                                                      ((eq? (car fs) (rf-sym-of field)) i)
                                                      (else (loop (cdr fs) (+ i 1)))))))
                        (loop fields 0)))))
        (begin
          (unless (rf-false? ctor)
            (let* ((ctor-name (rf-sym-of (if (rf-pair? ctor) (rf-car ctor) ctor)))
                   (ctor-fields (if (rf-pair? ctor) (rf-elements (rf-cdr ctor)) (map rf-sym fields)))
                   (indexes (map index ctor-fields))
                   (n (list-length fields)))
              (define-global! ctor-name
                (make-primitive ctor-name
                                (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                                  (begin
                                    (unless (= (list-length args) (list-length indexes)) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                                    (let ((v (note-allocation! (the rf-slots (make-array n rf-unspecified)))))
                                      (begin (for-each2 (lambda ((i int) (a rf-value)) (array-set! v i a)) indexes args)
                                             (make-instance rt v)))))))))
          (define-global! (rf-sym-of pred)
            (make-primitive (rf-sym-of pred)
                            (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                              (begin
                                (unless (= (list-length args) 1) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                                (merge-members (map (lambda ((m rf-member)) (let-fields m ((g #:g) (v #:v)) (member g (rf-bool (and (rf-inst? v) (same-rtd? (instance-rtd v) rt))))))
                                                    (guarded-members rf-true (car args))))))))
          (for-each
           (lambda ((spec rf-value))
             (let* ((i (index (rf-car spec)))
                    (instance-arg (lambda ((ctx rf-ctx) (src rf-value) (v rf-value))
                                    (unless (and (rf-inst? v) (same-rtd? (instance-rtd v) rt))
                                      (fail! ctx 'error (describe-call src (string-append "argument is not a " (datum->string type-name))))))))
               (begin
                 (if-so (rf-pair? (rf-cdr spec))
                   (let ((accessor (make-primitive (rf-sym-of (rf-cadr spec))
                                                   (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                                                     (begin
                                                       (unless (= (list-length args) 1) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                                                       (lift ctx args (lambda ((ctx rf-ctx) (args rf-vals))
                                                                        (begin (instance-arg ctx src (car args))
                                                                               (array-ref (instance-fields (car args)) i)))))))))
                     (begin (set accessor-fields (cons (product (#:prim accessor) (#:rtd rt) (#:index i)) (get accessor-fields)))
                            (define-global! (rf-sym-of (rf-cadr spec)) accessor))))
                 (if-so (and (rf-pair? (rf-cdr spec)) (rf-pair? (rf-cddr spec)))
                   (define-global! (rf-sym-of (rf-caddr spec))
                     (make-primitive (rf-sym-of (rf-caddr spec))
                                     (lambda ((ctx rf-ctx) (args rf-vals) (src rf-value))
                                       (begin
                                         (unless (= (list-length args) 2) (fail! ctx 'error (describe-call src "wrong number of arguments")))
                                         (lift ctx (list (car args))
                                               (lambda ((ctx rf-ctx) (r rf-vals))
                                                 (begin (instance-arg ctx src (car r))
                                                        (write! ctx (instance-fields (car r)) i (car (cdr args)))
                                                        rf-unspecified)))))))))))
           specs)))))))

;;; ------------------------------------------------------------ FX-26's forms
;;;
;;; An FX-26 program is checked as its types erased (fx26.fx turns its
;;; top-level forms into definitions; these are its expressions'):
;;;   - (lambda ((x T) …) …), (vlambda (x T) …), (rlambda r (…) …): the
;;;     types dropped; letrec's (name T e) as (name e);
;;;   - (the T e), (proj e d …), (convention c e): e; (plambda binders …),
;;;     (letregion r …) and its kin, (with m …): their bodies;
;;;   - a product is an alist of its labels, (label . value), in the
;;;     order written; (extract e label) its value there;
;;;   - a sum (sum label e) is a pair (label . e), and a datatype's value
;;;     (made by fx26.fx's constructors) a sum whose payload is a product of
;;;     labels 1, 2, …; tagcase dispatches on the label, an arm's names
;;;     taking the payload's members in order.

"A parameter's name: x, or (x T)."
(hide (define param-name (subr rf-st (rf-value) rf-value) (lambda (p) (if (rf-pair? p) (rf-car p) p))))
(hide (define strip-params (subr rf-st (rf-value) rf-value)
  (lambda (ps) (if (rf-pair? ps) (rf-cons (param-name (rf-car ps)) (strip-params (rf-cdr ps))) ps))))
(hide (define body-of-form (subr rf-st (rf-value) rf-value) (lambda (forms) (rf-cons (q 'begin) forms))))

"A proof's inputs (fx26.fx's proofs name them, (fx26-inputs-begin), then
(fx26-inputs-end (name type) …) where they are bound): each one's name,
its value as made (pairs and vectors copied, as the program may write
them) and type, and the constants made for them; a report shows the
inputs, in their language (input-renderer), for those constants."
(define-type proof-input (productof (#:name rf-value) (#:value rf-value) (#:type rf-value)))
(define proof-inputs (ref (listof proof-input acyclic) @rf) (new nil))
(define input-constants (ref rf-vals @rf) (new nil))
(hide (define inputs-start (ref int @rf) (new 0)))
(define reset-proof-inputs! (subr rf-st () unit)
  (lambda () (begin (set proof-inputs nil) (set input-constants nil) (set inputs-start 0))))
(define input-renderer (ref (subr rf-eff (rf-value rf-value) string) @rf)
  (new (lambda ((v rf-value) (t rf-value)) (datum->string v))))
(define set-input-renderer! (subr rf-st ((subr rf-eff (rf-value rf-value) string)) unit) (lambda (f) (set input-renderer f)))
(define snapshot (subr rf-st (rf-value) rf-value)
  (lambda (v)
    (tagcase v
      (#:pair s (rf-cons (snapshot (rf-car v)) (snapshot (rf-cdr v))))
      (#:vec s (sum #:vec (list->array (map snapshot (slots-list s)))))
      (#:union ms (sum #:union (map (lambda ((m rf-member)) (let-fields m ((g #:g) (v #:v)) (member g (snapshot v)))) ms)))
      (else x v))))

(hide (define install-fx26-forms! (subr rf-st () unit)
  (lambda ()
    (begin
      (define-fx26-form! 'fx26-inputs-begin
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (lambda ((env rf-slots) (ctx rf-ctx)) (begin (set inputs-start (list-length (session-constants))) rf-unspecified))))
      (define-fx26-form! 'fx26-inputs-end
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (let* ((bindings (rf-elements (rf-cdr x)))
                 (procs (map (lambda ((b rf-value)) (compile0 (rf-car b) cenv)) bindings)))
            (lambda ((env rf-slots) (ctx rf-ctx))
              (begin
                (set input-constants (vals-tail (session-constants) (get inputs-start)))
                (set proof-inputs (map2 (lambda ((b rf-value) (p rf-proc)) (product (#:name (rf-car b)) (#:value (snapshot (p env ctx))) (#:type (rf-cadr b))))
                                        bindings procs))
                rf-unspecified)))))
      (define-fx26-form! 'lambda
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (compile-lambda (rf-cons (q 'lambda) (rf-cons (strip-params (rf-cadr x)) (rf-cddr x))) cenv hint)))
      (define-fx26-rewrite! 'vlambda (lambda ((x rf-value)) (rf-cons (q 'lambda) (rf-cons (param-name (rf-cadr x)) (rf-cddr x)))))
      (define-fx26-rewrite! 'rlambda (lambda ((x rf-value)) (rf-cons (q 'lambda) (rf-cons (strip-params (rf-caddr x)) (rf-cdddr x)))))
      (define-fx26-form! 'letrec
        (lambda ((x rf-value) (cenv rf-cenv) (hint rf-value))
          (compile-letrec (rf-cons (q 'letrec)
                                   (rf-cons (rf-list (map (lambda ((b rf-value)) (if (= (rf-length b) 3) (L2 (rf-car b) (rf-caddr b)) b)) (rf-elements (rf-cadr x))))
                                            (rf-cddr x)))
                          cenv hint)))
      (define-fx26-rewrite! 'the (lambda ((x rf-value)) (rf-caddr x)))
      (define-fx26-rewrite! 'proj (lambda ((x rf-value)) (rf-cadr x)))
      (define-fx26-rewrite! 'convention (lambda ((x rf-value)) (rf-caddr x)))
      (define-fx26-rewrite! 'plambda (lambda ((x rf-value)) (body-of-form (rf-cddr x))))
      (for-each (lambda ((name symbol)) (define-fx26-rewrite! name (lambda ((x rf-value)) (body-of-form (rf-cddr x)))))
                (list 'letregion 'letfreeze 'letrena 'letreap 'with))
      (define-fx26-rewrite! 'product
        (lambda ((x rf-value))
          (rf-cons (primitive-named 'list)
                   (rf-list (map (lambda ((f rf-value)) (L3 (primitive-named 'cons) (L2 (q 'quote) (rf-car f)) (rf-cadr f)))
                                 (rf-elements (rf-cdr x)))))))
      (define-fx26-rewrite! 'extract
        (lambda ((x rf-value)) (L2 (primitive-named 'cdr) (L3 (q 'assq) (L2 (q 'quote) (rf-caddr x)) (rf-cadr x)))))
      (define-fx26-rewrite! 'sum
        (lambda ((x rf-value)) (L3 (primitive-named 'cons) (L2 (q 'quote) (rf-cadr x)) (rf-caddr x))))
      ;; (tagcase e (label x body …) … [(else y body …)])
      (define-fx26-rewrite! 'tagcase
        (lambda ((x rf-value))
          (let* ((t (fresh-temp)) (p (fresh-temp)))
            (L3 (q 'let) (L1 (L2 t (rf-cadr x)))
                (L3 (q 'let) (L1 (L2 p (L2 (primitive-named 'cdr) t)))
                    (rf-cons (q 'cond)
                             (rf-list (map (lambda ((arm rf-value))
                                             (let ((label (rf-car arm)) (binder (rf-cadr arm)) (body (rf-cddr arm)))
                                               (if (keyword? label 'else)
                                                   (L2 (q 'else) (rf-cons (q 'let) (rf-cons (L1 (L2 binder t)) body)))
                                                   (L2 (L3 (primitive-named 'eqv?) (L2 (primitive-named 'car) t) (L2 (q 'quote) label))
                                                       (rf-cons (q 'let)
                                                                (rf-cons (if (rf-symbol? binder) (L1 (L2 binder p))
                                                                             (iterate loop rf-st ((ns rf-value binder) (i int 0)) rf-value
                                                                               (if (rf-pair? ns)
                                                                                   (rf-cons (L2 (rf-car ns) (L2 (primitive-named 'cdr) (L3 (primitive-named 'list-ref) p (rf-int i))))
                                                                                            (loop (rf-cdr ns) (+ i 1)))
                                                                                   rf-nil)))
                                                                         body))))))
                                           (rf-elements (rf-cddr x))))))))))))))

;;; ------------------------------------------------------------ top-level forms

(hide (define extras (ref prim-entries @rf) (new nil)))

"Evaluate a program's top-level forms in order, under ctx."
(define load-program! (subr rf-eff (rf-vals rf-ctx) unit)
  (lambda (forms ctx) (for-each (lambda ((form rf-value)) (top-level-form! form ctx)) forms)))

"Names a macro defines at top level are the names themselves, not renamed."
(hide (define top-level-form! (subr rf-eff (rf-value rf-ctx) unit)
  (lambda (x ctx)
    (let* ((r (if (rf-pair? x) (resolve-value nil (rf-car x)) (sum #:none #u)))
           (m (tagcase r (#:some res (tagcase res (#:macro m (the rf-maybe-macro (sum #:some m))) (else y (the rf-maybe-macro (sum #:none #u))))) (#:none u (sum #:none #u))))
           (keyword (tagcase r (#:some res (tagcase res (#:global g (extract g #:name)) (else y '||))) (#:none u '||))))
      (tagcase m
        (#:some mac (top-level-form! (expand nil mac x) ctx))
        (#:none u
          (cond ((eq? keyword 'begin) (load-program! (rf-elements (rf-cdr x)) ctx))
                ((or (eq? keyword 'include) (eq? keyword 'include-ci) (eq? keyword 'load)) (load-program! (included-forms x syntax-error) ctx))
                ((eq? keyword 'import) (for-each (lambda ((set rf-value)) (import! set ctx)) (rf-elements (rf-cdr x))))
                ((eq? keyword 'define-library) (define-library! x (car (library-path)) ctx))
                ((eq? keyword 'cond-expand)
                 (load-program! (apply append (map (lambda ((d rf-value)) (rf-elements (rf-cdr d)))
                                                        (expand-declarations (list x) "." known-library? syntax-error)))
                                ctx))
                ((eq? keyword 'define)
                 (let ((d (normalize-define x)))
                   (let-fields d ((name #:name) (expr #:expr)) (define-global! (strip-name name)
                                   ((compile expr nil (rf-sym name) no-tail) no-slots ctx)))))
                ((eq? keyword 'define-values) (load-program! (define-values->defines x) ctx))
                ((eq? keyword 'define-syntax)
                 (begin
                   (unless (and (rf-list? x) (= (rf-length x) 3) (rf-symbol? (rf-cadr x))) (syntax-error "bad define-syntax" (strip x)))
                   (define-global-macro! (strip-name (rf-sym-of (rf-cadr x))) (make-macro (rf-caddr x) nil))))
                ((eq? keyword 'define-record-type) (define-record-type! (strip x)))
                ((eq? keyword 'define-proof) (define-proof! x))
                ((eq? keyword 'define/contract) (define-contract! x ctx rf-false))
                ((eq? keyword 'contracts-for) (contracts-for! x ctx))
                (else (begin ((compile0 x nil) no-slots ctx) #u)))))))))

"Set up the special forms and the globals of this file, once."
(define installed? (ref bool @rf) (new #f))
(hide (define install! (subr rf-st () unit)
  (lambda ()
    (unless (get installed?)
      (set installed? #t)
      (install-primitives!)
      (install-core-forms!)
      (install-control-forms!)
      (install-control-globals!)
      (install-check-forms!)
      (install-fx26-forms!)
      (set-raise-hooks! apply-value show)
      ;; The globals defined in this file, kept when the globals are reset.
      (set extras (map (lambda ((name symbol)) (product (#:name name) (#:value (array-ref (global-cell name) 0))))
                       (list 'any-integer 'any-boolean 'any-of 'any-list 'arbitrary 'fits? 'apply
                             'with-exception-handler 'call-with-values 'make-parameter 'call/cc
                             'call-with-current-continuation)))))))

(define reset-globals! (subr rf-eff () unit)
  (lambda ()
    (begin
      (install!)
      (set globals (new-genv (sum #:none #u)))
      (set builtin-genv (get globals))
      (set libraries nil)
      (set current-library rf-false)
      (set the-proofs nil)
      (set contracts nil)
      (begin-proof-mode! (sum #:none #u))
      (for-each (lambda ((e prim-entry)) (let-fields e ((name #:name) (value #:value)) (define-global! name value)))
                (append (primitives) (get extras) (hashtable-primitives apply-value) (port-primitives apply-value)))
      (begin-session! 0 #f)
      (set tracing? #f)
      (set-pairs-mutable! #f)
      (load-program! (prelude-forms) (make-ctx rf-true 0 nil))
      (set tracing? #t))))
