;;; eval.fx: FX-26 run inside the editor, as Emacs's `eval-expression`
;;; runs Lisp (docs/fx26-for-yank.md, R4), by Fixpt's `stage` and sessions
;;; (fixpt/docs/fx26.md, "Staging code" and "Sessions").
;;;
;;;   M-:, M-x eval-expression   a form read in the minibuffer and run;
;;;                              what it gives in the echo area
;;;
;;; Every form runs in one session (`eval-session`), so a definition stays
;;; for the forms after it. A form sees the standard names and those of
;;; `eval-api` alone, nothing else of the editor.
;;;
;;; User code runs in a frame's turn, at `turn-eff`: it reads and
;;; allocates but writes nothing, so a fault in it (`car` of nil, `error`)
;;; is a failing turn, said in the echo area, and the editor goes on. What
;;; it wants done it gives back as an `ed-action`, which the editor does:
;;; a message, text inserted, a command or a key defined. A command it
;;; defines is a procedure giving an action, run in a turn in the same way.
;;;
;;; Checking makes code (the `stage` effect), so it runs in a command after
;;; the turn that read the form. A form's type must be given to check it:
;;; it is checked as an `ed-action`, then as a `unit`, `string`, `int`,
;;; `bool` and `char`, until one is accepted, and its value shown as that.
;;; A form of another type is run for what it does, and its type shown. A
;;; definition's initializer is run once in a turn before it is committed,
;;; so that a fault in it is a turn's; but for a `lambda`, which runs
;;; nothing. Not yet: stopping a form that does not end (C-g is read
;;; between turns), and anything of the editor's state for user code to
;;; read.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)))
(hide (import m-lower m-base m-buffer m-keymap m-docs))
(hide (import m-mid m-sexp m-view m-frame))
(hide (import m-keymap define-key! define-buffer-key!))
(hide (import m-docs define-doc!))
(hide (import m-base tell tell! actor-state reply-with rope-length rope-ref rope-substring
              rope-line-start rope-line-of eager-start-fx26 eager-feed-string eager-feed
              eager-status eager-state-message eager-state-data (type actor msg reply cmds rope)
              (effect reader-eff turn-eff cmd-eff)))
(hide (import m-buffer insert-string notify now-running! (type buffer)))
(hide (import m-view live-lay-out view-api (type lay-out-type)))
(hide (import m-frame with-echo selected-window draw echo in-buffer read-string define-command!
 (type windows frame frame-action)))
(hide (import-with-syntax m-mid::m-frame (only define-frame-command frame-lambda)))
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings written-string))

"What user code may do: what a turn may (`turn-eff`, core.fx), written
out, as `session-check` takes it."
(define-effect user-eff (maxeff spin nondet (read @globals) (read @ed) (alloc @ed)))

"What user code asks the editor to do."
(define-type ed-action
  (sumof (#:nothing unit)
         (#:message string)
         (#:insert string)
         (#:seq (listof ed-action acyclic))
         (#:command (productof (#:name string) (#:body (subr user-eff () ed-action))))
         (#:key (productof (#:keys string) (#:command string)))))

"What user code sees, beside the standard names."
(define-type eval-api-type
  (moduleof (val nothing ed-action)
            (val message (subr pure (string) ed-action))
            (val insert (subr pure (string) ed-action))
            (val then (subr pure (ed-action ed-action) ed-action))
            (val define-command (subr pure (string (subr user-eff () ed-action)) ed-action))
            (val define-key (subr pure (string string) ed-action))))
(hide (define eval-api eval-api-type
  (module
    (define nothing ed-action (sum #:nothing #u))
    ;; `s` in the echo area.
    (define message (subr pure (string) ed-action) (lambda ((s string)) (sum #:message s)))
    ;; `s` inserted at point, in the selected window's buffer.
    (define insert (subr pure (string) ed-action) (lambda ((s string)) (sum #:insert s)))
    ;; `a`, then `b`.
    (define then (subr pure (ed-action ed-action) ed-action)
      (lambda ((a ed-action) (b ed-action)) (sum #:seq (the (listof ed-action acyclic) (list a b)))))
    ;; A command `name`, for M-x and keys, doing what `body` gives.
    (define define-command (subr pure (string (subr user-eff () ed-action)) ed-action)
      (lambda ((name string) (body (subr user-eff () ed-action))) (sum #:command (product (#:name name) (#:body body)))))
    ;; Keys `ks` (as `kbd` reads them) bound to the command `name`.
    (define define-key (subr pure (string string) ed-action)
      (lambda ((ks string) (name string)) (sum #:key (product (#:keys ks) (#:command name))))))))

(hide (define eval-session (sessionof eval-api-type @ed) (make-session eval-api)))

;;; ------------------------------------------------------------ doing actions

"Who is told what a form gave, as the echo area says it, once the form
has run, and whether it is why the form was not run: no one (M-:), or
Claude's `eval_fx26` (claude.fx)."
(define-type eval-report (subr pure (string bool) cmds))
(define* no-report (subr pure (string bool) cmds) (lambda (s e) nil))

"The frame with `s` in the echo area, drawn; and `report` told it."
(hide (define* said (subr turn-eff (frame string eval-report) (reply frame))
  (lambda (f s report)
    (let ((r (draw (with-echo f s))))
      (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append cmds (report s #f))))))))

"Action `a` done in the frame's turn: the frame, and the commands after."
(hide (define perform (subr turn-eff ((actor frame) frame ed-action eval-report) (reply frame))
  (lambda (fr f a report)
    (tagcase a
      (#:nothing u (let ((r (draw f))) (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append cmds (report "" #f))))))
      (#:message s (said f s report))
      (#:insert s (reply-with f (cons (tell (extract (selected-window f) #:buffer) (in-buffer fr (insert-string s)))
                                    (report (string-append "Inserted " (int->string (string-length s)) " characters") #f))))
      (#:seq as (letrec ((go (subr turn-eff (frame cmds (listof ed-action acyclic)) (reply frame))
                             (lambda (f cs as)
                               (if (null? as)
                                   (let ((r (draw f))) (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append cs (append cmds (report (extract f #:echo) #f))))))
                                   (let ((r (perform fr f (car as) no-report)))
                                     (let-fields r ((state #:state) (cmds #:cmds)) (go state (append cs cmds) (cdr as))))))))
                (go f nil as)))
      (#:command c (let-fields c ((name #:name) (body #:body)) (reply-with f (cons (lambda () (define-command! name (sum #:on-frame (user-command body))))
                                     (report (string-append "Command " name " defined") #f)))))
      (#:key k (let-fields k ((keys #:keys) (command #:command)) (reply-with f (cons (lambda () (define-key! keys command))
                                 (report (string-append keys " bound to " command) #f)))))))))

"A command user code defined: `body` run, and what it gives done, in a
turn of the frame's after the one that ran the command, so that a fault
in it loses only that turn (not M-x's minibuffer closing)."
(hide (define user-command (subr pure ((subr user-eff () ed-action)) frame-action)
  (lambda (body)
    (frame-lambda (fr f)
      (reply-with f (list (tell fr (lambda ((f frame)) (perform fr f (body) no-report)))))))))

;;; ------------------------------------------------------------ checking

"A form checked: what to do in the frame's turn; or refused, because it
is of another type (which), or for another reason (why)."
(define-type checked (sumof (#:run frame-action) (#:other string) (#:refused string)))

(hide (define type-mismatch string " is expected here, and this is a "))

"A refusal: of another type, if it says so, else as it says."
(hide (define* refusal (subr pure (stage-failure) checked)
  (lambda (why)
    (let* ((m (extract why #:message))
           (k (string-search m type-mismatch 0)))
      (if (< k 0)
          (sum #:refused m)
          (sum #:other (substring m (+ k (string-length type-mismatch)) (string-length m))))))))

"Commands `cs` run, in order."
(hide (define* run-cmds! (subr cmd-eff (cmds) unit)
  (lambda (cs) (if (null? cs) #u (begin ((car cs)) (run-cmds! (cdr cs)))))))

"Definition `d` committed: what the echo area says, and `report` told it."
(hide (define* commit! (subr cmd-eff ((actor frame) (pending user-eff @ed) eval-report) unit)
  (lambda (fr d report)
    ;; `(with #%fx session-commit!)`: the plain name is unbound in a file with a module for a
    ;; parameter, at Fixpt 8c7cc5cc (docs/requests/fixpt-standard-name-module-parameter.md).
    (tagcase ((with #%fx session-commit!) eval-session d (sum #:rerun #u))
      (#:defined n (begin (tell! fr (echo n)) (run-cmds! (report n #f))))
      (#:failed why (let-fields why ((message #:message)) (begin (tell! fr (echo message)) (run-cmds! (report message #t)))))))))


"The initializer of definition `code`, if it runs something: not a
`lambda`. `(define name init)` or `(define name type init)`."
(hide (define* initializer (subr pure (datum) (sumof (#:runs datum) (#:none unit)))
  (lambda (code)
    (letrec ((last (subr pure (datum) datum)
               (lambda (x) (if (and (pair? x) (pair? (cdr x))) (last (cdr x)) (if (pair? x) (car x) x)))))
      (let ((init (last code)))
        (if (and (pair? init) (symbol? (car init))
                 (or (string=? (symbol->string (car init)) "lambda")
                     (string=? (symbol->string (car init)) "plambda")))
            (sum #:none #u)
            (sum #:runs init)))))))

"`(begin x #u)`: `x` run at `unit`, whatever its type."
(hide (define* run-for-effect (subr pure (datum) datum)
  (lambda (x) (the datum (list (the datum 'begin) x (the datum '#u))))))

"Form `code` checked as an `ed-action`; a definition, whatever its type."
(hide (define* check-action (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (session-check eval-session user-eff ed-action code
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f) (perform fr f (p) report))))
           (#:definition d
             (let ((commit (frame-lambda (fr f) (reply-with f (list (lambda () (commit! fr d report)))))))
               (tagcase (initializer code)
                 (#:none u (sum #:run commit))
                 (#:runs init
                   (session-check eval-session user-eff unit (run-for-effect init)
                     (c (tagcase c
                          (#:expression p (sum #:run (frame-lambda (fr f) (begin (p) (commit fr f)))))
                          (#:definition d2 (sum #:run commit))))
                     (why (refusal why)))))))))
      (why (refusal why))))))

"Form `code` checked as a `unit`: run, nothing said."
(hide (define* check-unit (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (session-check eval-session user-eff unit code
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f) (begin (p) (said f "" report)))))
           (#:definition d (sum #:refused "a definition"))))
      (why (refusal why))))))

"Form `code` checked as a `string`: its written form said."
(hide (define* check-string (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (session-check eval-session user-eff string code
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f) (said f (written-string (p)) report))))
           (#:definition d (sum #:refused "a definition"))))
      (why (refusal why))))))

"Form `code` checked as an `int`."
(hide (define* check-int (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (session-check eval-session user-eff int code
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f) (said f (int->string (p)) report))))
           (#:definition d (sum #:refused "a definition"))))
      (why (refusal why))))))

"Form `code` checked as a `bool`."
(hide (define* check-bool (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (session-check eval-session user-eff bool code
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f) (said f (if (p) "#t" "#f") report))))
           (#:definition d (sum #:refused "a definition"))))
      (why (refusal why))))))

"Form `code` checked as a `char`."
(hide (define* check-char (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (session-check eval-session user-eff char code
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f)
                                    (said f (string-append "#\\" (char->string (p))) report))))
           (#:definition d (sum #:refused "a definition"))))
      (why (refusal why))))))

"Form `code`, of type `type`, run for what it does, its type said."
(hide (define* check-other (subr cmd-eff (datum string eval-report) checked)
  (lambda (code type report)
    (session-check eval-session user-eff unit (run-for-effect code)
      (c (tagcase c
           (#:expression p (sum #:run (frame-lambda (fr f)
                                    (begin (p) (said f (string-append "#<a " type ">") report)))))
           (#:definition d (sum #:refused "a definition"))))
      ;; Refused at `unit` too: the form's own fault, as the checker says it.
      (why (sum #:refused (extract why #:message)))))))

"`first`, unless it is of another type: then `next` of that type."
(hide (define* or-else (subr cmd-eff (checked (subr cmd-eff (string) checked)) checked)
  (lambda (first next)
    (tagcase first
      (#:other type (next type))
      (#:run a first)
      (#:refused m first)))))

"Form `code` checked at each type in turn."
(hide (define* check-form (subr cmd-eff (datum eval-report) checked)
  (lambda (code report)
    (or-else (check-action code report)
      (lambda ((t string))
        (or-else (check-unit code report)
          (lambda ((t string))
            (or-else (check-string code report)
              (lambda ((t string))
                (or-else (check-int code report)
                  (lambda ((t string))
                    (or-else (check-bool code report)
                      (lambda ((t string))
                        (or-else (check-char code report)
                          (lambda ((t string)) (check-other code t report))))))))))))))))

;;; ------------------------------------------------------------ the command

"Text `text` read as one FX-26 form."
(hide (define* read-form (subr (maxeff reader-eff spin) (string) (sumof (#:form datum) (#:bad string)))
  (lambda (text)
    (let ((st (eager-feed (eager-feed-string (eager-start-fx26) text) #\newline)))
      (case (eager-status st)
        ((complete)
         (let ((ds (eager-state-data st)))
           (cond ((null? ds) (sum #:bad "No form"))
                 ((pair? (cdr ds)) (sum #:bad "One form, please"))
                 (else (sum #:form (car ds))))))
        ((error) (sum #:bad (eager-state-message st)))
        (else (sum #:bad "End of file during parsing")))))))

"Text `text` read, checked, and run in the frame's turn; `report` told
what it gave, or why it was not run. (A fault while it runs is a failing
turn, which `report` is not told of: main.fx's failure handler says it.)"
(define* eval-text-reporting! (subr cmd-eff ((actor frame) string eval-report) unit)
  (lambda (fr text report)
    (let ((no (lambda ((m string)) (begin (tell! fr (echo m)) (run-cmds! (report m #t))))))
      (tagcase (read-form text)
        (#:bad m (no m))
        (#:form code
          (tagcase (check-form code report)
            (#:run a (tell! fr (lambda ((f frame)) (a fr f))))
            (#:other type (no type))
            (#:refused m (no m))))))))
(hide (define* eval-text! (subr cmd-eff ((actor frame) string) unit)
  (lambda (fr text) (eval-text-reporting! fr text no-report))))

"M-:: a form read in the minibuffer, run, and what it gives in the echo
area."
(hide (define-frame-command (eval-expression) (fr f)
  (read-string f "Eval: " ""
               (lambda ((fr (actor frame)) (f frame) (text string))
                 (let ((r (draw f)))
                   (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append cmds (list (lambda () (eval-text! fr text)))))))))))

;;; ------------------------------------------------------------ live definitions

"Whether datum `x` is the symbol `name`."
(hide (define* sym? (subr pure (datum string) bool)
  (lambda (x name) (and (symbol? x) (string=? (symbol->string x) name)))))

"The elements of datum list `x`."
(hide (define* elements (subr spin (datum) (listof datum acyclic))
  (lambda (x) (if (pair? x) (cons (car x) (elements (cdr x))) nil))))

"Element `i` of datum list `x`, or #u."
(hide (define* element (subr spin (datum int) datum)
  (lambda (x i) (cond ((not (pair? x)) (the datum '#u)) ((= i 0) (car x)) (else (element (cdr x) (- i 1)))))))

"Datum `x` with kit's macros (`loop`, `iterate`, `let-fields`, `when`, `unless`;
kit/macros.fx) expanded, as kit expands them: staged code can use no
macro (docs/requests/fixpt-live-modules.md)."
(hide (define* kit-expanded (subr spin (datum) datum)
  (lambda (x)
    (letrec ((all (subr spin ((listof datum acyclic)) (listof datum acyclic))
               (lambda (l) (if (null? l) nil (cons (kit-expanded (car l)) (all (cdr l))))))
             (d (subr pure ((listof datum acyclic)) datum) (lambda (l) (the datum l))))
      (if (not (pair? x)) x
          (let ((h (car x)))
            (cond ((and (or (sym? h "loop") (sym? h "iterate")) (= (length (elements x)) 6))
                   ;; (loop go eff ((x t i) ...) r body)
                   ;;   => (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...))
                   (let* ((go (element x 1)) (bs (elements (element x 3))))
                     (d (list (the datum 'letrec)
                              (d (list (d (list go
                                                (d (list (the datum 'subr) (element x 2)
                                                         (d (loop each spin ((bs (listof datum acyclic) bs)) (listof datum acyclic)
                                                              (if (null? bs) nil (cons (element (car bs) 1) (each (cdr bs))))))
                                                         (element x 4)))
                                                (d (list (the datum 'lambda)
                                                         (d (loop each spin ((bs (listof datum acyclic) bs)) (listof datum acyclic)
                                                              (if (null? bs) nil (cons (element (car bs) 0) (each (cdr bs))))))
                                                         (kit-expanded (element x 5))))))))
                              (d (cons go (loop each spin ((bs (listof datum acyclic) bs)) (listof datum acyclic)
                                            (if (null? bs) nil (cons (kit-expanded (element (car bs) 2)) (each (cdr bs)))))))))))
                  ((and (sym? h "let-fields") (= (length (elements x)) 4))
                   ;; (let-fields e ((x k) ...) body)
                   ;;   => (let ((p e)) (let ((x (extract p k)) ...) body)), p a name no text can spell alike by chance
                   (let ((p (the datum 'let-fields%product)))
                     (d (list (the datum 'let)
                              (d (list (d (list p (kit-expanded (element x 1))))))
                              (d (list (the datum 'let)
                                       (d (loop each spin ((bs (listof datum acyclic) (elements (element x 2)))) (listof datum acyclic)
                                            (if (null? bs) nil
                                                (cons (d (list (element (car bs) 0) (d (list (the datum 'extract) p (element (car bs) 1)))))
                                                      (each (cdr bs))))))
                                       (kit-expanded (element x 3))))))))
                  ((and (or (sym? h "when") (sym? h "unless")) (pair? (cdr x)))
                   (let ((body (d (cons (the datum 'begin) (all (cdr (elements (cdr x))))))))
                     (d (list (the datum 'if) (kit-expanded (element x 1))
                              (if (sym? h "when") body (the datum '#u))
                              (if (sym? h "when") (the datum '#u) body)))))
                  (else (d (all (elements x)))))))))))

"The start of the top-level form around point `p`: the last line at or
before its line that begins with `(`; -1 if none (scheme.fx's, for s7st)."
(hide (define* defun-start (subr spin (rope int) int)
  (lambda (t p)
    (letrec ((go (subr spin (int) int)
               (lambda (line)
                 (if (< line 0) -1
                     (let ((s (rope-line-start t line)))
                       (if (and (< s (rope-length t)) (char=? (rope-ref t s) #\())
                           s
                           (go (- line 1))))))))
      (go (rope-line-of t (min p (rope-length t))))))))

"Views laid out again: each window's buffer sends its snapshot."
(hide (define* relaid (subr pure () (msg frame))
  (lambda ()
    (lambda ((f frame))
      (let ((r (draw f)))
        (let-fields r ((state #:state) (r-cmds #:cmds)) (reply-with state
                    (append (letrec ((go (subr pure (windows) cmds)
                                       (lambda (ws) (if (null? ws) nil
                                                        (cons (tell (extract (car ws) #:buffer) (lambda ((b buffer)) (reply-with b (notify b))))
                                                              (go (cdr ws)))))))
                              (go (extract f #:windows)))
                            r-cmds))))))))

"Definition `code`, `(define* name type init)` (in a `hide` or not), made
the running editor's own, if `name` is a live slot's: its `init` staged
against the slot's module and type, the slot set, and what was done said.
`text` is the definition as typed: from then on what runs in its place
(buffer.fx's `now-running!`), so that a buffer of the slot's file says
whether its text is what runs.
The slots: view.fx's `lay-out`."
(hide (define* redefine-live! (subr cmd-eff ((actor frame) datum string) unit)
  (lambda (fr code0 text)
    (let* ((code (if (and (pair? code0) (sym? (car code0) "hide")) (element code0 1) code0))
           (name (element code 1)))
      (cond ((not (and (pair? code) (or (sym? (car code) "define*") (sym? (car code) "define")) (= (length (elements code)) 4)))
             (tell! fr (echo "Not a definition (define* name type init)")))
            ((sym? name "lay-out")
             (stage view-api (maxeff spin) lay-out-type (kit-expanded (element code 3))
               (p (begin (set live-lay-out (p))
                         ;; What runs now is this text, wherever it was typed: view.fx's own differs, or is it again.
                         (now-running! "editor/view.fx" "lay-out" text m-sexp::forward-sexp)
                         (tell! fr (relaid))
                         (tell! fr (echo "lay-out redefined: every view laid out by the new one"))))
               (why (tell! fr (echo (string-append "lay-out not redefined: " (extract why #:message)))))))
            (else (tell! fr (echo (string-append "No live slot for this definition: only lay-out (view.fx) is one")))))))))

"C-M-x in an FX-26 buffer, M-x eval-defun-live: the top-level definition
around point made the running editor's, if it is one the editor can take
while it runs (`redefine-live!`)."
(hide (define-frame-command (eval-defun-live) (fr f)
  (let* ((st (actor-state (extract (selected-window f) #:buffer)))
         (t (extract st #:text))
         (a (defun-start t (extract st #:point)))
         (e (if (< a 0) -1 (m-sexp::forward-sexp t a))))
    (cond ((< a 0) (draw (with-echo f "No top-level form here")))
          ((< e 0) (draw (with-echo f "The form here is not closed")))
          (else
           (let ((r (draw f)) (text (rope-substring t a e)))
             (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                         (append cmds
                                 (list (lambda ()
                                         (tagcase (read-form text)
                                           (#:bad m (tell! fr (echo m)))
                                           (#:form code (redefine-live! fr code text))))))))))))))

(define-command! "eval-defun-live" (sum #:on-frame (eval-defun-live)))
(define-buffer-key! "<fx26>" "C-M-x" "eval-defun-live")
(define-doc! "eval-defun-live" "The definition around point made the running editor's, checked against its type: for view.fx's lay-out.")
(define-command! "eval-expression" (sum #:on-frame (eval-expression)))
(define-key! "M-:" "eval-expression")
(define-doc! "eval-expression" "An FX-26 form read in the minibuffer and run in the editor; its value in the echo area.")
