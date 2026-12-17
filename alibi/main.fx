;;; main.fx: alibi's command line (ratso's main.rs): what it writes is laid
;;; out as clingo and ratso lay it out, its atoms in alibi's notation.
;;;
;;;   alibi [N] [-n N] [-c NAME=VALUE] [--project] FILE...
;;;       N answer sets (0: all; 1 unless said) of the files' program.
;;;       With something to minimize: each answer costs less than the one
;;;       before, to the least (unless N says to stop sooner).
;;;       --project: answers are told apart only by the atoms of `#project`
;;;       (if there is none: by those shown).
;;;       With `(include incmode)` (clingo's incremental mode): the parts
;;;       base, then step(t) and check(t) for t = 1, 2, ..., with the
;;;       external query(t) so at t alone, solved after each, until one has
;;;       an answer (the constants imin, imax and istop are clingo's).
;;;       --text: the ground program is written, and nothing is solved
;;;       (the made-up atoms' names begin `#`; `(<=> atom aggregate)` says
;;;       what one of them stands for).
;;;       --as-clingo: the answers' atoms as clingo writes them, `at(ann,1)`.
;;;       --compile, --no-compile: rules' bodies are made FX-26 code and
;;;       compiled (ground.fx, "bodies as code") always, or never. Unless
;;;       said: when a rule is about to be much work (and never in
;;;       incremental mode).
;;;   alibi --from-clingo [-c NAME ...] FILE
;;;       FILE, a program in clingo's notation, written in alibi's. A name
;;;       FILE gives a value (`#const`) is written bare; any other, `#:name`
;;;       (which a constant of another file still gives its value). -c NAME
;;;       has NAME written bare too.
;;;   --version, --help
;;;
;;; Exit status, as clingo's: 10 an answer set was found (30: and there
;;; are no more, or it is the least), 20 there is none, 65 the program was
;;; not understood or is not taken, 2 the command line was not.

(module-parameters ((m-sym (load-moduleof "symbol.fx") #:unqualified)
                    (m-read (load-moduleof "read.fx") #:unqualified)
                    (m-ground (load-moduleof "ground.fx" m-sym m-read) #:unqualified)
                    (m-solve (load-moduleof "solve.fx" m-sym m-read m-ground) #:unqualified)
                    (m-control (load-moduleof "control.fx" m-sym m-read m-ground m-solve) #:unqualified)))

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop do-each map-each)))

(define-effect main-eff (maxeff solve-eff stage (io stdout) (io stderr) (io fs-read) (io args) (alloc @a) (read @a)))

;; Whether atoms are written as clingo writes them (--as-clingo).
(hide (define as-clingo (ref bool @al) (new #f)))
(hide (define* say (subr (io stdout) (string) unit) (lambda (s) (tagcase (write-out (string-append s "\n")) (#:done u #u) (#:failed e #u)))))
(hide (define* complain (subr (io stderr) (string) unit)
  (lambda (s) (tagcase (write-err (string-append "*** ERROR: (alibi): " s "\n")) (#:done u #u) (#:failed e #u)))))

(hide (define* digits? (subr spin (string) bool)
  (lambda (s)
    (and (> (string-length s) 0)
         (loop go spin ((i int 0)) bool
           (cond ((>= i (string-length s)) #t) ((and (char>=? (string-ref s i) #\0) (char<=? (string-ref s i) #\9)) (go (+ i 1))) (else #f)))))))
(hide (define* number (subr spin (string) int)
  (lambda (s) (loop go spin ((i int 0) (v int 0)) int (if (>= i (string-length s)) v (go (+ i 1) (+ (* v 10) (- (char->integer (string-ref s i)) 48))))))))

;; Milliseconds as seconds, to three places.
(hide (define* seconds (subr pure (int) string)
  (lambda (ms)
    (let ((f (remainder ms 1000)))
      (string-append (int->string (quotient ms 1000)) "." (if (< f 100) "0" "") (if (< f 10) "0" "") (int->string f) "s")))))

(hide (define* joined (subr spin (strings string) string)
  (lambda (l sep)
    (apply string-append (loop go spin ((l strings l) (first bool #t)) strings (if (null? l) nil (cons (if first "" sep) (cons (car l) (go (cdr l) #f)))))))))

;; A file's statements, with those of the files it includes (named from where it is) in their places.
(hide (define* load-file (subr (maxeff spin (io fs-read) (read @al) (write @al) (alloc @al)) (string int) nodes)
  (lambda (path depth)
    (let ((text (tagcase (read-file path)
                  (#:data d (tagcase (bytes->utf8 d) (#:text u (list (utf8->string u))) (else y (the strings nil))))
                  (#:failed e (the strings nil)))))
      (cond ((null? text) (list (mk "error" (string-append "cannot read " path) 0 nil)))
            ((> depth 20) (list (mk "error" (string-append path ": (include ...) goes too deep") 0 nil)))
            (else
             (let ((dir (loop find spin ((i int (- (string-length path) 1))) string
                          (cond ((< i 0) "") ((char=? (string-ref path i) #\/) (substring path 0 (+ i 1))) (else (find (- i 1)))))))
               (loop each (maxeff spin (io fs-read) (read @al) (write @al) (alloc @al)) ((l nodes (read-program (car text)))) nodes
                 (cond ((null? l) nil)
                       ((kind? (car l) "include")
                        (let ((name (extract (car l) #:s)))
                          (append (load-file (if (and (> (string-length name) 0) (char=? (string-ref name 0) #\/)) name (string-append dir name)) (+ depth 1))
                                  (each (cdr l)))))
                       ((kind? (car l) "error")
                        ;; (its number is a character of the text: the line that is in)
                        (list (mk "error" (string-append path ":"
                                                         (int->string (loop count spin ((i int 0) (line int 1)) int
                                                                        (cond ((or (>= i (extract (car l) #:n)) (>= i (string-length (car text)))) line)
                                                                              ((char=? (string-ref (car text) i) #\newline) (count (+ i 1) (+ line 1)))
                                                                              (else (count (+ i 1) line)))))
                                                         ": " (extract (car l) #:s))
                                  0 nil)))
                       (else (cons (car l) (each (cdr l))))))))))))) 

;; An answer as it is written: the atoms shown that are so (`trues`), and the terms shown whose conditions hold, in order.
(hide (define* answer-text (subr main-eff (ints) string)
  (lambda (trues) (joined (answer-texts trues (get as-clingo)) " "))))

;; A ground body literal as it is written.
(hide (define* literal-text (subr (maxeff spin (read @al)) (int) string)
  (lambda (b)
    (let ((a (sym-atom-text (atom-symbol (quotient b 3)))))
      (cond ((= (remainder b 3) 1) (string-append "(not " a ")")) ((= (remainder b 3) 2) (string-append "(not (not " a "))")) (else a))))))
(hide (define* literals-text (subr (maxeff spin (read @al)) (ints string) string)
  (lambda (b sep)
    (joined (map-each (maxeff spin (read @al)) (l ints b) strings (literal-text (car l))) sep))))

;; The ground program, written in alibi's notation: what each made-up atom of an aggregate stands for, then each
;; rule, what costs, and the terms shown.
(hide (define* say-ground (subr main-eff () unit)
  (lambda ()
    (begin
      (loop each main-eff ((l (listof gagg acyclic) (ground-aggs))) unit
        (if (null? l) #u
            (let* ((g (car l))
                   (agg (string-append "(" (extract g #:fun)
                                       (joined (map-each main-eff (e gelems (extract g #:elems)) strings
                                                 (if (null? (extract (car e) #:cond)) (string-append " " (sym-text (extract (car e) #:tuple)))
                                                               (string-append " (for " (sym-text (extract (car e) #:tuple)) " " (literals-text (extract (car e) #:cond) " ") ")")))
                                               "")
                                       ")")))
              (begin
                (say (string-append "(<=> " (sym-atom-text (atom-symbol (extract g #:head)))
                                    (joined (map-each main-eff (gd gguards (extract g #:guards)) strings
                                              (string-append " (" (extract (car gd) #:rel) " " agg " " (sym-text (extract (car gd) #:bound)) ")"))
                                            "")
                                    ")"))
                (each (cdr l))))))
      (loop each main-eff ((l grules (ground-rules))) unit
        (if (null? l) #u
            (let* ((r (car l))
                   (hs (joined (map-each main-eff (h ints (extract r #:heads)) strings (sym-atom-text (atom-symbol (car h)))) " "))
                   (head (cond ((extract r #:choice) (string-append "(choose " hs ")"))
                               ((and (pair? (extract r #:heads)) (pair? (cdr (extract r #:heads)))) (string-append "(or " hs ")"))
                               (else hs)))
                   (body (literals-text (extract r #:body) " ")))
              (begin
                (say (cond ((null? (extract r #:heads)) (string-append "(never" (if (string=? body "") "" " ") body ")"))
                           ((string=? body "") head)
                           (else (string-append "(:- " head " " body ")"))))
                (each (cdr l))))))
      (loop each main-eff ((l (listof gmin acyclic) (ground-minimize))) unit
        (if (null? l) #u
            (let ((m (car l)))
              (begin
                (say (string-append "(minimize (for [(@ " (int->string (extract m #:weight)) " " (int->string (extract m #:prio)) ")"
                                    (joined (map-each main-eff (t ints (sym-args (extract m #:tuple))) strings (string-append " " (sym-text (car t)))) "")
                                    "]" (if (null? (extract m #:cond)) "" " ") (literals-text (extract m #:cond) " ") "))"))
                (each (cdr l))))))
      (do-each main-eff (l (listof gshow acyclic) (ground-shows))
        (say (string-append "(show-term " (sym-text (extract (car l) #:sym)) (if (null? (extract (car l) #:cond)) "" " ") (literals-text (extract (car l) #:cond) " ") ")")))))))

;; clingo's incremental mode (ratso's run_incmode, which is libclingo's incmode.cc): see the head of this file.
;; A client of control.fx: each step adds its parts to the ground program, and what they made to the solver
;; (if a step changes what was made before, the solver is made anew of the whole: solve.fx, `solve-keep!`).
(hide (define* run-incmode (subr main-eff (nodes strings int int) int)
  (lambda (program given models start)
    (let ((prog (append program (read-program "(program check t) (external (query t))")))
          (per-call (if (>= models 0) models 1))
          (imax (the (ref int @al) (new 1000000000)))
          (imin (the (ref int @al) (new 0)))
          (until-unsat (the (ref bool @al) (new #f))))
      ;; (A step's parts are small: compiling their rules, at each step, would cost more than it saves.)
      (ground-compile! 0)
      (control-reset! given)
      (control-add-statements! prog)
      (loop step main-eff ((k int 0) (answers int 0) (sat bool #f) (exhausted bool #t)) int
        (if (or (>= k (get imax)) (and (> k 0) (>= k (get imin)) (if (get until-unsat) (not sat) sat)))
            (let ((end (i64->int (clock))))
              (begin
                (say (if sat "SATISFIABLE" "UNSATISFIABLE"))
                (say "")
                (say (string-append "Models       : " (int->string answers) (if exhausted "" "+")))
                (say (string-append "Calls        : " (int->string k)))
                (say (string-append "Time         : " (seconds (quotient (- end start) 1000000))))
                (cond ((not sat) 20) (exhausted 30) (else 10))))
            (begin
              ;; This step's parts are added to what is ground (control.fx): base and check(0) at the
              ;; first, then step(k) and check(k). (What goes wrong is `control-solve!`'s to say.)
              (let* ((first (if (= k 0) (control-ground! "base" nil) (control-ground! "step" (list (term-number k)))))
                     (check (control-ground! "check" (list (term-number k)))))
                #u)
              (let ((c (ground-const "imax"))) (if (and (>= c 0) (sym-num? c)) (set imax (sym-num-value c)) #u))
              (let ((c (ground-const "imin"))) (if (and (>= c 0) (sym-num? c)) (set imin (sym-num-value c)) #u))
              (let ((c (ground-const "istop"))) (if (and (>= c 0) (string=? (sym-name c) "UNSAT")) (set until-unsat #t) #u))
              ;; query(k) alone is so: the step before's is external no more.
              (if (> k 0) (control-release-external! (term-apply "query" (list (term-number (- k 1))))) #u)
              (control-assign-external! (term-apply "query" (list (term-number k))) (sum #:so #u))
              (let ((refused (tagcase (control-solve!) (#:done u "") (#:refused why why))))
                (cond ((not (string=? refused "")) (begin (complain refused) 65))
                      ((>= k (get imax)) (step k answers sat exhausted))
                      (else
                       (begin
                         (say "Solving...")
                         (let ((found (loop go main-eff ((n int 0)) int
                                        (if (and (> per-call 0) (>= n per-call)) n
                                            (tagcase (control-next!)
                                              (#:none u n)
                                              (#:answer a
                                                (begin
                                                  (say (string-append "Answer: " (int->string (+ (+ answers n) 1))))
                                                  (say (joined (answer-shown a (get as-clingo)) " "))
                                                  (go (+ n 1)))))))))
                           (step (+ k 1) (+ answers found) (> found 0) (not (control-more?)))))))))))))))

(define* main (subr main-eff () int)
  (lambda ()
    (let* ((as (the (listof string @a) (args)))
           (files (the (ref strings @al) (new (the strings nil))))
           (consts (the (ref strings @al) (new (the strings nil))))
           (models (the (ref int @al) (new -1)))
           (project (the (ref bool @al) (new #f)))
           (text (the (ref bool @al) (new #f)))
           (bad (the (ref string @al) (new "")))
           (special (the (ref string @al) (new ""))))
      (begin
        (loop go main-eff ((l (listof string @a) as)) unit
          (if (null? l) #u
              (let ((a (car l)))
                (cond ((or (string=? a "--version") (string=? a "--help") (string=? a "-h")) (begin (set special a) (go (cdr l))))
                      ((or (string=? a "-n") (string=? a "--models"))
                       (if (and (pair? (cdr l)) (digits? (car (cdr l)))) (begin (set models (number (car (cdr l)))) (go (cdr (cdr l))))
                           (set bad "-n needs a number")))
                      ((or (string=? a "-c") (string=? a "--const"))
                       (if (pair? (cdr l)) (begin (set consts (cons (string-append (car (cdr l)) "") (get consts))) (go (cdr (cdr l))))
                           (set bad "-c needs name=value")))
                      ((string=? a "--project") (begin (set project #t) (go (cdr l))))
                      ((string=? a "--text") (begin (set text #t) (go (cdr l))))
                      ((string=? a "--as-clingo") (begin (set as-clingo #t) (go (cdr l))))
                      ((string=? a "--no-compile") (begin (ground-compile! 0) (go (cdr l))))
                      ((string=? a "--compile") (begin (ground-compile! 2) (go (cdr l))))
                      ((string=? a "--from-clingo") (begin (set special a) (go (cdr l))))
                      ((digits? a) (begin (set models (number a)) (go (cdr l))))
                      ((and (> (string-length a) 0) (char=? (string-ref a 0) #\-)) (set bad (string-append "unknown option: " a)))
                      (else (begin (set files (cons (string-append a "") (get files))) (go (cdr l))))))))
        (cond ((not (string=? (get bad) "")) (begin (complain (get bad)) 2))
              ((string=? (get special) "--version") (begin (say "alibi version 0.1.0 (ratso 89fda00e81, in FX-26)") 0))
              ((string=? (get special) "--from-clingo")
               (loop go main-eff ((l strings (reverse (get files)))) int
                 (if (null? l) 0
                     (let ((text (tagcase (read-file (car l))
                                   (#:data d (tagcase (bytes->utf8 d) (#:text u (list (utf8->string u))) (else y (the strings nil))))
                                   (#:failed e (the strings nil)))))
                       (if (null? text) (begin (complain (string-append "cannot read " (car l))) 65)
                           (let ((r (clingo-as-alibi (car text)
                                                     ;; (-c name, or name=value: a constant another file gives)
                                                     (loop cs spin ((c strings (get consts))) strings
                                                       (if (null? c) nil
                                                           (let ((at (string-search (car c) "=" 0))) (cons (if (< at 0) (car c) (substring (car c) 0 at)) (cs (cdr c)))))))))
                             (if (string=? (extract r #:wrong) "")
                                 (begin (tagcase (write-out (extract r #:text)) (#:done u #u) (#:failed e #u)) (go (cdr l)))
                                 (begin (complain (string-append (car l) ": " (extract r #:wrong))) 65))))))))
              ((or (not (string=? (get special) "")) (null? (get files)))
               (begin (say "alibi [N] [-n N] [-c NAME=VALUE] [--project] [--text] [--as-clingo] FILE...    N answer sets (0: all; 1 unless said) of the files' program\nalibi --from-clingo FILE    a program in clingo's notation, in alibi's") 0))
              (else
               (let* ((start (i64->int (clock)))
                      (names (reverse (get files)))
                      (program (begin
                                 (say "alibi version 0.1.0")
                                 (say (string-append "Reading from " (joined names " ")))
                                 (loop go main-eff ((l strings names)) nodes (if (null? l) nil (append (load-file (car l) 0) (go (cdr l)))))))
                      (wrong (loop find spin ((l nodes program)) string
                               (cond ((null? l) "") ((kind? (car l) "error") (extract (car l) #:s)) (else (find (cdr l)))))))
                 (begin
                 ;; A variable that is in a statement once is likely a constant without its `#:`: said, not refused.
                 (let ((known (append (loop cs spin ((l strings (get consts))) strings
                                        (if (null? l) nil (let ((at (string-search (car l) "=" 0))) (cons (if (< at 0) (car l) (substring (car l) 0 at)) (cs (cdr l))))))
                                      (loop ks spin ((l nodes program)) strings
                                        (cond ((null? l) nil)
                                              ((kind? (car l) "const") (cons (extract (car l) #:s) (ks (cdr l))))
                                              ((kind? (car l) "program")
                                               (append (loop ps spin ((k nodes (extract (car l) #:kids))) strings
                                                         (cond ((null? k) nil) ((kind? (car k) "var") (cons (extract (car k) #:s) (ps (cdr k)))) (else (ps (cdr k)))))
                                                       (ks (cdr l))))
                                              (else (ks (cdr l))))))))
                   (do-each main-eff (l nodes program)
                     (do-each main-eff (v strings (if (or (kind? (car l) "program") (kind? (car l) "const")) nil (once-only (car l) known)))
                             (tagcase (write-err (string-append "*** warning: (alibi): `" (car v) "` is in " (in-alibi (car l) 5)
                                                                      " once: a variable (a constant is #:" (car v) "; `_` if any value will do)\n"))
                                     (#:done u #u) (#:failed e #u)))))
                 (cond ((not (string=? wrong "")) (begin (complain wrong) 65))
                       ((loop find spin ((l nodes program)) bool
                          (cond ((null? l) #f) ((and (kind? (car l) "sysinclude") (string=? (extract (car l) #:s) "incmode")) #t) (else (find (cdr l)))))
                        (run-incmode program (reverse (get consts)) (get models) start))
                       (else
                     (begin
                       (ground! program (reverse (get consts)))
                       (cond ((not (string=? (ground-trouble) "")) (begin (complain (ground-trouble)) 65))
                             ((get text) (begin (say-ground) 0))
                             (else
                           (let* ((grounded (i64->int (clock))) (refused (prepare!)))
                             (if (not (string=? refused "")) (begin (complain refused) 65)
                                 (begin
                                   (say "Solving...")
                                   (if (get project)
                                       (project-on! (loop each main-eff ((a int (- (ground-atoms) 1)) (acc ints nil)) ints
                                                      (if (< a 0) acc
                                                          (each (- a 1) (if (if (null? (project-sigs)) (shown? a) (of-sigs? a (project-sigs))) (cons a acc) acc)))))
                                       #u)
                                   (let* ((opt (optimizing?))
                                          (want (cond ((>= (get models) 0) (get models)) (opt 0) (else 1)))
                                          (best (the (ref ints @al) (new (the ints nil))))
                                          (found (loop go main-eff ((n int 0)) int
                                                   (if (and (> want 0) (>= n want)) n
                                                       (let ((m (next-answer!)))
                                                         (if (null? m) n
                                                             (begin
                                                               (say (string-append "Answer: " (int->string (+ n 1))))
                                                               (say (answer-text (car m)))
                                                               (if opt
                                                                   (begin
                                                                     (set best (map-each spin (c ints (last-cost)) ints (car c)))
                                                                     (say (string-append "Optimization: " (joined (map-each spin (c ints (get best)) strings (int->string (car c))) " "))))
                                                                   #u)
                                                               (go (+ n 1))))))))
                                          (end (i64->int (clock)))
                                          (optimum (and opt (> found 0) (not (more?)))))
                                     (begin
                                       (say (cond (optimum "OPTIMUM FOUND") ((> found 0) "SATISFIABLE") (else "UNSATISFIABLE")))
                                       (say "")
                                       (say (string-append "Models       : " (int->string found) (if (more?) "+" "")))
                                       (if (and opt (> found 0))
                                           (begin
                                             (say (string-append "  Optimum    : " (if optimum "yes" "unknown")))
                                             (say (string-append "Optimization : " (joined (map-each spin (c ints (get best)) strings (int->string (car c))) " "))))
                                           #u)
                                       (say "Calls        : 1")
                                       (say (string-append "Time         : " (seconds (quotient (- end start) 1000000))
                                                           " (Grounding: " (seconds (quotient (- grounded start) 1000000)) ")"))
                                       (cond ((= found 0) 20) ((more?) 10) (else 30))))))))))))))))))))
