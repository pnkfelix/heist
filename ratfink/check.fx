;;; check.fx: checking the proofs of a program, and reporting: shakedown's
;;; `(shakedown check)`.
;;;
;;; Each proof is evaluated symbolically (a session of its own), and then
;;; each of its checks is put to the solver, in the order they were made.
;;; The assumptions only grow, so they are asserted once each, and each
;;; check is a push, its condition, check-sat and a pop.
;;;
;;; A check's status, as in Kani: SUCCESS, FAILURE (the solver's model is a
;;; counterexample), UNREACHABLE, UNDETERMINED, and for (cover e) SATISFIED
;;; or UNSATISFIABLE. A proof passes if it has no FAILURE and no
;;; UNDETERMINED.
;;;
;;; A proof's body runs under a prompt of rf-split-tag (rf-delimit), up to
;;; which a split captures the rest of the proof (machine.fx).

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
                    (m-library (load-moduleof "library.fx" m-core m-print m-syntax m-numbers m-reader) #:unqualified)
                    (m-smt (load-moduleof "smt.fx" m-core m-term m-print m-numbers m-reader) #:unqualified)
                    (m-eval (load-moduleof "eval.fx" m-core m-term m-value m-print m-syntax m-numbers m-reader m-machine m-prims m-hashtables m-ports m-prelude m-library) #:unqualified)
                    (m-playback (load-moduleof "playback.fx" m-core m-term m-value m-print m-syntax m-numbers m-reader m-machine m-prims m-hashtables m-ports m-prelude m-library m-eval) #:unqualified)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only iterate when let-fields)))

(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists map map2 for-each filter filter-map))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-pad-right))

"The options of check-forms, with shakedown's defaults: unwind 10,
timeout 10 (-1: none), playback \"\" (none), library-path (\".\"), proofs
none (all), split #f, max-calls 10000000, solver z3."
(define-type check-options
  (productof (#:unwind int) (#:timeout int) (#:verbose bool) (#:playback string) (#:library-path strings)
             (#:proofs (sumof (#:none unit) (#:some symbols))) (#:split bool) (#:max-calls int) (#:solver symbol)))
(define default-options check-options
  (product (#:unwind 10) (#:timeout 10) (#:verbose #f) (#:playback "") (#:library-path (list ".")) (#:proofs (sum #:none #u))
           (#:split #f) (#:max-calls 10000000) (#:solver 'z3)))

"What a report is written to."
(define-type writer (subr rf-eff (string) unit))

"A solver of the kind named: z3 (a process) or combo (in this process;
given by whoever links solver-combo.fx in, as ratfink.fx does)."
(hide (define combo-solver-maker (ref (sumof (#:none unit) (#:some (subr rf-eff (int) solver))) @rf) (new (sum #:none #u))))
(define set-combo-solver-maker! (subr rf-st ((subr rf-eff (int) solver)) unit) (lambda (f) (set combo-solver-maker (sum #:some f))))
(hide (define start-solver (subr rf-eff (int symbol) solver)
  (lambda (timeout name)
    (if (eq? name 'z3) (start-z3 timeout)
        (tagcase (get combo-solver-maker)
          (#:some f (f timeout))
          (#:none u (begin (rf-error "ratfink: no in-process solver linked in" nil) (start-z3 timeout))))))))

"A check's outcome: the obligation, its status, the model of its constants,
the values for playback, and the trace (each branch's source and value)."
(define-type model-entry (productof (#:k rf-value) (#:v rf-value)))
(define-type model (listof model-entry acyclic))
(define-type trace-entry (productof (#:source rf-value) (#:value rf-value)))
"An input of a proof, as its value in a model is written."
(define-type input-text (productof (#:name rf-value) (#:text string)))
(define-type result
  (productof (#:ob obligation) (#:status symbol) (#:model model) (#:values rf-vals) (#:trace (listof trace-entry acyclic)) (#:has-trace bool)
             (#:inputs (listof input-text acyclic))))

"Check the proofs in a program's forms, writing a report with out. The
number of proofs that did not pass, or -1 if there were none."
(define check-forms (subr rf-eff (rf-vals writer check-options) int)
  (lambda (forms out options)
    (let-fields options ((library-path #:library-path) (max-calls #:max-calls) (playback #:playback)) (begin
      (set-library-path! library-path)
      (set-max-calls! max-calls)
      (if (string=? playback "") #u (make-directory playback))
      (check-program forms options out)))))

(hide (define make-directory (subr rf-eff (string) unit)
  (lambda (dir)
    (tagcase (process-start (list "mkdir" "-p" dir) "")
      (#:started id (iterate wait rf-eff () unit
                    (tagcase (process-status id) (#:running u (begin (process-output id) (sleep-until (i64+ (clock) (int->i64 1000000))) (wait))) (else x #u))))
      (#:failed e #u)))))

(define selected (subr rf-eff (check-options) proofs)
  (lambda (options)
    (tagcase (extract options #:proofs)
      (#:none u (all-proofs))
      (#:some only
        (let ((ps (filter (lambda ((p proof)) (symbols-member? (extract p #:name) only)) (all-proofs))))
          (begin
            (for-each (lambda ((name symbol))
                        (if (symbols-member? name (map (lambda ((p proof)) (extract p #:name)) ps)) #u
                            (rf-error "ratfink: no such proof" (list (rf-sym name)))))
                      only)
            ps))))))

(hide (define check-program (subr rf-eff (rf-vals check-options writer) int)
  (lambda (forms options out)
    (let-fields options ((unwind #:unwind) (timeout #:timeout) (options-solver #:solver) (verbose #:verbose)) (begin
      (reset-globals!)
      (begin-session! unwind #f)
      (rf-catch (lambda () (begin (load-program! forms (make-ctx rf-true 0 nil)) rf-unspecified))
                (lambda ((s rf-signal)) (if (rf-abort? s) rf-unspecified (rf-signal! s))))
      (let* ((top-level (session-obligations))
             (top-constants (session-constants))
             (solver (start-solver timeout options-solver))
             (failed (+ (if (null? top-level) 0
                            (report-proof "(top level)" (check-all solver top-level top-constants) verbose (sum #:none #u) out))
                        (iterate loop rf-eff ((ps proofs (selected options)) (failed int 0)) int
                          (if (null? ps) failed
                              (loop (cdr ps) (+ failed (run-proof solver (car ps) top-constants options forms out))))))))
        (begin
          ((extract solver #:stop!))
          (let ((n (+ (list-length (selected options)) (if (null? top-level) 0 1))))
            (if (= n 0)
                (begin (out "No proofs to check.\n") -1)
                (begin (out (string-append (int->string n) (if (= n 1) " proof, " " proofs, ") (int->string failed) " failed.\n"))
                       failed))))))))))

"1 if the proof failed, else 0."
(hide (define run-proof (subr rf-eff (solver proof rf-vals check-options rf-vals writer) int)
  (lambda (solver p top-constants options forms out)
    (let-fields options ((options-unwind #:unwind) (options-split #:split) (verbose #:verbose) (playback #:playback)) (let-fields p ((unwind #:unwind) (split #:split) (body #:body) (name #:name) (library #:library)) (begin
      (begin-session! (if (>= unwind 0) unwind options-unwind) (or options-split split))
      (begin-proof-mode! (sum #:some p))
      (reset-proof-inputs!)
      (rf-delimit
       (lambda ()
         (rf-catch (lambda () (begin (apply-value (make-ctx rf-true 0 nil) body nil (rf-sym name)) rf-unspecified))
                   (lambda ((s rf-signal)) (if (rf-abort? s) rf-unspecified (rf-signal! s))))))
      (finish-splits!)
      (check-contract-use! p)
      ((extract solver #:reset!))
      (report-proof (symbol->string name)
                    (check-all solver (session-obligations) (vals-append top-constants (session-constants)))
                    verbose
                    (if (string=? playback "") (sum #:none #u)
                        (sum #:some (product (#:dir playback) (#:forms forms) (#:proof name)
                                           (#:abstraction (proof-abstraction)) (#:libraries (loaded-libraries)) (#:library library))))
                    out)))))))

"Failures in how a proof uses contracts."
(hide (define check-contract-use! (subr rf-eff (proof) unit)
  (lambda (p)
    (let-fields p ((stubs #:stubs) (for-contract #:for-contract)) (let ((checked (the symbols (apply append (map (lambda ((q proof)) (tagcase (extract q #:for-contract) (#:some n (the symbols (list n))) (#:none u (the symbols nil)))) (all-proofs))))))
      (begin
        (for-each (lambda ((name symbol))
                    (cond ((not (contract-defined? name))
                           (record-failure! 'contract-frame (string-append (symbol->string name) " is used as a stub, but has no contract")))
                          ((not (symbols-member? name checked))
                           (record-failure! 'contract-frame (string-append (symbol->string name) " is used as a stub, but no proof"
                                                                           " checks its contract (for-contract " (symbol->string name) ")")))
                          (else #u)))
                  stubs)
        (tagcase for-contract
          (#:some target
            (cond ((not (contract-defined? target)) (record-failure! 'contract-frame (string-append (symbol->string target) " has no contract")))
                  ((= 0 (proof-contract-calls)) (record-failure! 'contract-frame (string-append "the proof never calls " (symbol->string target))))
                  (else #u)))
          (#:none u #u))))))))

"Each obligation with its status, model and the rest; constants are all
the constants made, in order."
(hide (define check-all (subr rf-eff (solver obligations rf-vals) (listof result acyclic))
  (lambda (s obligations constants)
    (let-fields s ((declare! #:declare!) (assert! #:assert!)) (begin
      (for-each (lambda ((k rf-value)) (declare! k)) constants)
      (iterate loop rf-eff ((obs obligations obligations) (asserted rf-vals nil) (acc (listof result acyclic) nil) (reached (table int symbol @rf) (new-reached))) (listof result acyclic)
        (if (null? obs) (the (listof result acyclic) (reverse acc))
            (let* ((ob (car obs))
                   (assumptions (extract ob #:assumptions))
                   ;; Whether a path condition can hold is remembered
                   ;; while the assumptions are the same.
                   (reached (if (eq? assumptions asserted) reached (new-reached))))
              (begin
                ;; Assert the assumptions made since the last check.
                (iterate add rf-eff ((as rf-vals assumptions)) unit
                  (if (or (eq? as asserted) (null? as)) #u
                      (begin (add (cdr as)) (assert! (car as)))))
                (let ((r (check-one s ob constants reached)))
                  (loop (cdr obs) assumptions (cons r acc) reached)))))))))))
(hide (define new-reached (subr rf-st () (table int symbol @rf)) (lambda () (the (table int symbol @rf) (make-table id-hash id-same?)))))

"Whether pc can hold, with the assumptions asserted, remembered."
(hide (define reachable? (subr rf-eff (solver rf-value (table int symbol @rf)) symbol)
  (lambda (s pc reached)
    (let ((key (if (rf-term? pc) (tid pc) (if (rf-true? pc) -1 -2))))
      (if (table-has? reached key) (table-ref reached key 'unknown)
          (let ((a (extract (satisfiable s pc nil) #:answer)))
            (begin (table-set! reached key a) a)))))))

(define-type sat-answer (productof (#:answer symbol) (#:model model)))
"Whether formula can hold, with the assumptions asserted; and if so, the
values of the constants."
(define satisfiable (subr rf-eff (solver rf-value rf-vals) sat-answer)
  (lambda (s formula constants)
    (let-fields s ((push! #:push!) (assert! #:assert!) (pop! #:pop!) (check #:check) (values #:values)) (if (rf-false? formula) (product (#:answer 'unsat) (#:model nil))
        (begin
          (push!)
          (assert! formula)
          (let* ((answer (check))
                 (m (if (eq? answer 'sat)
                        (map2 (lambda ((k rf-value) (v rf-value)) (product (#:k k) (#:v v))) constants (values constants))
                        nil)))
            (begin (pop!) (product (#:answer answer) (#:model m)))))))))

(hide (define no-result-model model nil))
(hide (define check-one (subr rf-eff (solver obligation rf-vals (table int symbol @rf)) result)
  (lambda (s ob constants reached)
    (let-fields ob ((pc #:pc) (ob-kind #:kind) (ob-condition #:condition) (assumptions #:assumptions)) (let* ((kind ob-kind) (condition ob-condition)
           (sa (satisfiable s condition constants))
           (answer (extract sa #:answer)) (m (extract sa #:model))
           (plain (lambda ((status symbol)) (the result (product (#:ob ob) (#:status status) (#:model nil) (#:values nil) (#:trace nil) (#:has-trace #f) (#:inputs nil)))))
           (with-model (lambda ((status symbol))
                         (let ((relevant (term-constants (cons condition assumptions))))
                           (the result (product (#:ob ob) (#:status status)
                                    (#:model (filter (lambda ((e model-entry)) (memq-val? (extract e #:k) relevant)) m))
                                    (#:values (playback-values constants m))
                                    (#:trace (trace ob m))
                                    (#:has-trace #t)
                                    (#:inputs (input-texts m))))))))
      (cond ((eq? kind 'cover)
             (if (eq? answer 'sat) (with-model 'satisfied) (plain (if (eq? answer 'unsat) 'unsatisfiable 'undetermined))))
            ((eq? answer 'sat) (with-model 'failure))
            ((eq? answer 'unknown) (plain 'undetermined))
            ((and (eq? kind 'assert) (eq? 'unsat (reachable? s pc reached))) (plain 'unreachable))
            (else (plain 'success))))))))

"The proof's inputs, their values in a model written."
(hide (define input-texts (subr rf-eff (model) (listof input-text acyclic))
  (lambda (m)
    (let ((value-of (model-value m)))
      (map (lambda ((i proof-input)) (let-fields i ((name #:name) (value #:value) (i-type #:type)) (product (#:name name) (#:text ((get input-renderer) (concrete value value-of) i-type)))))
           (get proof-inputs))))))
"A value as it is in a model."
(define concrete (subr rf-st (rf-value (subr rf-st (rf-value) rf-value)) rf-value)
  (lambda (v value-of)
    (tagcase v
      (#:term t (term-value v value-of (new-term-memo)))
      (#:choice t (term->symbol (term-value (sum #:term t) value-of (new-term-memo))))
      (#:union ms (iterate find rf-st ((l rf-members ms)) rf-value
                  (cond ((null? l) rf-unspecified)
                        ((rf-true? (term-value (extract (car l) #:g) value-of (new-term-memo))) (concrete (extract (car l) #:v) value-of))
                        (else (find (cdr l))))))
      (#:pair s (rf-cons (concrete (rf-car v) value-of) (concrete (rf-cdr v) value-of)))
      (#:vec s (sum #:vec (list->array (map (lambda ((e rf-value)) (concrete e value-of)) (slots-list s)))))
      (else x v))))

"A constant's value in a model (another is any value)."
(hide (define model-value (subr rf-st (model) (subr rf-st (rf-value) rf-value))
  (lambda (m)
    (lambda ((k rf-value))
      (iterate find rf-st ((l model m)) rf-value
        (cond ((null? l) (if (bool-term? k) rf-false (rf-int 0)))
              ((rf-eqv? (extract (car l) #:k) k) (extract (car l) #:v))
              (else (find (cdr l)))))))))

"The branches on the model's path to ob, in order."
(define trace (subr rf-eff (obligation model) (listof trace-entry acyclic))
  (lambda (ob m)
    (let ((value-of (model-value m)))
      (iterate loop rf-eff ((bs branches (extract ob #:branches)) (acc (listof trace-entry acyclic) nil)) (listof trace-entry acyclic)
        (cond ((null? bs) acc)
              ((rf-true? (term-value (extract (car bs) #:pc) value-of (new-term-memo)))
               (loop (cdr bs) (cons (product (#:source (extract (car bs) #:source)) (#:value (term-value (extract (car bs) #:condition) value-of (new-term-memo)))) acc)))
              (else (loop (cdr bs) acc)))))))

"The values a concrete run asks for, in order."
(hide (define playback-values (subr rf-eff (rf-vals model) rf-vals)
  (lambda (constants m)
    (let ((value-of (model-value m)))
      (filter-map (lambda ((k rf-value)) (the (sumof (#:none unit) (#:some rf-value)) (if (rf-true? (term-value (constant-pc k) value-of (new-term-memo))) (sum #:some (value-of k)) (sum #:none #u)))) constants)))))

(hide (define status-name (subr rf-st (symbol) string)
  (lambda (s)
    (cond ((eq? s 'success) "SUCCESS") ((eq? s 'failure) "FAILURE") ((eq? s 'unreachable) "UNREACHABLE")
          ((eq? s 'undetermined) "UNDETERMINED") ((eq? s 'satisfied) "SATISFIED") (else "UNSATISFIABLE")))))
(hide (define kind-prefix (subr rf-st (symbol) string)
  (lambda (k)
    (cond ((or (eq? k 'assert) (eq? k 'cover)) "") ((eq? k 'error) "error: ") ((eq? k 'unwind) "unwinding: ")
          ((eq? k 'loop) "loop: ") ((eq? k 'unsupported) "unsupported: ") (else "contract: ")))))
(hide (define show-value (subr rf-eff (rf-value) string)
  (lambda (v) (cond ((rf-true? v) "#t") ((rf-false? v) "#f") (else (datum->string v))))))

"A kind and label, as reports key checks."
(define-type check-key (productof (#:status symbol) (#:kind symbol) (#:label string)))
(hide (define key-member? (subr rf-st (symbol symbol string (listof check-key acyclic)) bool)
  (lambda (st kind label l)
    (and (pair? l) (or (and (eq? (extract (car l) #:status) st) (eq? (extract (car l) #:kind) kind) (string=? (extract (car l) #:label) label))
                       (key-member? st kind label (cdr l)))))))

"Where to play back failures: the directory, the program, the proof, why
a playback is not available (\"\" if it is), the libraries, the proof's
library."
(define-type playback-info
  (productof (#:dir string) (#:forms rf-vals) (#:proof symbol) (#:abstraction string)
             (#:libraries (listof loaded-library acyclic)) (#:library rf-value)))

"1 if the proof failed, else 0."
(hide (define report-proof (subr rf-eff (string (listof result acyclic) bool (sumof (#:none unit) (#:some playback-info)) writer) int)
  (lambda (name results verbose? playback out)
    (begin
      (out (string-append "proof " name ":\n"))
      ;; Checks that passed are reported once for each kind and label. A
      ;; check is unreachable, and a cover unsatisfiable, only if each check
      ;; of its kind and label is.
      (let ((failed (the (ref int @rf) (new 0))) (quiet (the (ref int @rf) (new 0))) (played (the (ref int @rf) (new 0)))
            (shown (the (ref (listof check-key acyclic) @rf) (new nil)))
            (reached (filter (lambda ((r result)) (let-fields r ((status #:status)) (not (or (eq? status 'unreachable) (eq? status 'unsatisfiable))))) results)))
        (begin
          (for-each
           (lambda ((r result))
             (let-fields r ((inputs #:inputs) (model #:model) (has-trace #:has-trace) (trace #:trace) (values #:values) (r-ob #:ob) (r-status #:status)) (let* ((ob r-ob) (status r-status) (kind (extract ob #:kind)) (label (extract ob #:label))
                    (once? (or (eq? status 'success) (eq? status 'unreachable) (eq? status 'unsatisfiable))))
               (begin
                 (when (or (eq? status 'failure) (eq? status 'undetermined)) (set failed (+ 1 (get failed))))
                 (if (and (or verbose? (eq? kind 'assert) (eq? kind 'cover) (eq? kind 'contract) (not (eq? status 'success)))
                          (not (and once? (key-member? status kind label (get shown))))
                          (not (and (or (eq? status 'unreachable) (eq? status 'unsatisfiable))
                                    (iterate any rf-st ((l (listof result acyclic) reached)) bool
                                      (and (pair? l) (or (and (eq? (extract (extract (car l) #:ob) #:kind) kind)
                                                              (string=? (extract (extract (car l) #:ob) #:label) label))
                                                         (any (cdr l))))))))
                     (begin
                       (when once? (set shown (cons (product (#:status status) (#:kind kind) (#:label label)) (get shown))))
                       (out (string-append "  " (string-pad-right (status-name status) 14 #\space) (kind-prefix kind) label "\n"))
                       (let ((at (if (eq? status 'success) "" (source-location (extract ob #:source)))))
                         (if (string=? at "") #u (out (string-append "      at " at "\n"))))
                       ;; A proof's inputs, as they are; then what else the
                       ;; model says, of constants not made for them.
                       (for-each (lambda ((i input-text)) (let-fields i ((name #:name) (text #:text)) (out (string-append "      " (datum->string name) " = " text "\n"))))
                                 inputs)
                       (for-each (lambda ((e model-entry))
                                   (let-fields e ((k #:k) (v #:v)) (out (string-append "      " (let ((d (constant-description k))) (if (has-description? k) d "?"))
                                                       "  ->  " (show-value v) "\n"))))
                                 (if (null? inputs) model
                                     (filter (lambda ((e model-entry)) (not (memq-val? (extract e #:k) (get input-constants)))) model)))
                       (when has-trace (write-trace trace out))
                       (tagcase playback
                         (#:some pb (when (and (eq? status 'failure) (or (eq? kind 'assert) (eq? kind 'error) (eq? kind 'contract)))
                                    (set played (+ 1 (get played)))
                                    (play-back pb (get played) ob model values out)))
                         (#:none u #u)))
                     (set quiet (+ 1 (get quiet))))))))
           results)
          (when (> (get quiet) 0)
            (out (string-append "  (" (int->string (get quiet)) (if (= (get quiet) 1) " other check" " other checks") " passed)\n")))
          (out (if (= 0 (get failed)) "  VERIFICATION SUCCESSFUL\n"
                   (string-append "  VERIFICATION FAILED (" (int->string (get failed)) (if (= (get failed) 1) " check" " checks") " failed)\n")))
          (if (= 0 (get failed)) 0 1)))))))

"The branches to a failure: the last few, if there are many."
(hide (define max-trace int 12))
(hide (define write-trace (subr rf-eff ((listof trace-entry acyclic) writer) unit)
  (lambda (branches out)
    (if (null? branches) #u
        (let ((n (list-length branches)))
          (begin
            (out "      path:\n")
            (when (> n max-trace) (out (string-append "        (" (int->string (- n max-trace)) " branches before)\n")))
            (for-each (lambda ((b trace-entry)) (let-fields b ((source #:source) (value #:value)) (out (string-append "        " (datum->string source) "  ->  " (show-value value) "\n"))))
                      (drop-trace branches (max 0 (- n max-trace))))))))))
(hide (define drop-trace (subr rf-st ((listof trace-entry acyclic) int) (listof trace-entry acyclic))
  (lambda (l k) (if (or (null? l) (<= k 0)) l (drop-trace (cdr l) (- k 1))))))

"Write and run the playback program for the nth failure reported in a
proof, and report whether the failure happened."
(hide (define play-back (subr rf-eff (playback-info int obligation model rf-vals writer) unit)
  (lambda (pb n ob m values out)
    (let-fields ob ((kind #:kind) (label #:label)) (let-fields pb ((abstraction #:abstraction) (forms #:forms) (libraries #:libraries) (proof #:proof) (library #:library) (dir #:dir)) (let ((path (string-append dir "/" (symbol->string proof) "-" (int->string n) ".scm")))
      (if (not (string=? abstraction ""))
          (out (string-append "      playback: not available: " abstraction "\n"))
          (begin
            (write-playback! path forms libraries proof library
                             (append (list (string-append "proof: " (symbol->string proof))
                                           (string-append "check: " (kind-prefix kind) label)
                                           "counterexample:")
                                     (map (lambda ((e model-entry))
                                            (let-fields e ((k #:k) (v #:v)) (string-append "  " (if (has-description? k) (constant-description k) "?")
                                                           "  ->  " (show-value v))))
                                          m))
                             values)
            (let* ((line (run-playback path))
                   (expected (string-append "playback: FAILED " label)))
              (out (string-append "      playback: " path ": "
                                  (cond ((string=? line "") "did not finish (see the program's output)")
                                        ((string=? line expected) "the failure happens")
                                        ((and (eq? kind 'error) (string-prefix? "playback: FAILED error: " line)) "the failure happens")
                                        (else (string-append "NOT REPRODUCED -- " line)))
                                  "\n")))))))))))
(define string-prefix? (subr rf-st (string string) bool)
  (lambda (prefix s) (and (>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix))))
