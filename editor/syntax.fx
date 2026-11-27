;;; syntax.fx: what an FX-26 buffer's text is, read by Fixpt's own reader
;;; (cahoots' syntax actor, `(yank actor syntax)`, in its first form).
;;;
;;; A party outside the text (DESIGN.md, "Boundaries"): an actor of the
;;; idle class, subscribed to its buffer, that reads each snapshot it is
;;; sent -- of a burst, only the last -- with `fx26:eager-reader.fx`, and
;;; sends the buffer an annotation of that revision: faces for keywords,
;;; types, the names definitions define, strings and comments; the
;;; definitions themselves, for M-.; and the read error, if any. The read
;;; is a command after the actor's turn, since the reader keeps state of
;;; its own; a turn may not change what others can see.
;;;
;;; The whole text is read again each time: about 150 ns a character, 9 ms
;;; for a 60 KB file. Reading only the list an edit is in is cahoots' next
;;; step, and this one's.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-resolve (load-moduleof "resolve.fx" m-lower) #:qualified)))
(hide (import m-lower m-base m-buffer))
(hide (import m-base spawn-actor set-class! idle tell tell-latest tell! actor-state same
              reply-with rope->string scheme-name? fx26-file? eager-start-fx26 eager-feed-string
              eager-feed eager-status eager-state-syntax eager-context eager-state-message
              eager-state-position (type actor msg cmds face strings syn state)
              (effect reader-eff cmd-eff)))
(hide (import m-buffer add-buffer-attacher! set-text-analyzer! subscribe annotate known-macros set-macros-learned!
              (type references text-faces definition definitions links annotation snapshot buffer files-macros)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member? last))

(define keywords strings
  (list "define" "define*" "define-rec" "define-type" "define-datatype" "define-effect"
        "define-generative" "lambda" "plambda" "vlambda" "rlambda" "let" "let*" "letrec"
        "letregion" "letrena" "letreap" "letfreeze" "if" "cond" "case" "and" "or" "begin"
        "tagcase" "typecase" "else" "the" "proj" "with" "module" "import" "hide" "include"
        "extend" "load-module" "load-input" "module-parameters" "set" "get" "new" "spawn"
        "spawn-monitored" "send" "receive" "pselect" "race" "par" "attempt" "attempt-within" "prompt" "product"
        "tuple" "sum" "extract" "quote" "quasiquote" "acyclic" "icell-get" "icell-put!" "self"
        "define-syntax" "import-with-syntax" "syntax-rules"))
(hide (define type-words strings
  (list "subr" "poly" "productof" "sumof" "listof" "pairof" "arrayof" "ref" "union" "oneof" "anyof" "allof" "tupleof" "maxeff"
        "moduleof" "->" "->*" "vsubr" "icell" "addr" "inbox" "bytevectorof" "flatarrayof" "mu"
        "select" "nlist" "dlambda")))
(hide (define definers strings
  (list "define" "define*" "define-type" "define-datatype" "define-effect" "define-generative" "define-syntax"
        ;; frame.fx's and kit's macros.
        "define-frame-command" "define-buffer-command" "define-buffer-msg" "define-updater")))



"Comments, strings, and the other literals, with a string's face:
keywords (`#:name`), `#` constants (`#u`, `#t`, `#\\a`), and quoted data,
`'x` and `'(a b)` whole, a quasiquote's but for what it unquotes (`,e`,
`,@e`, code). FX-26's `'` is always `quote`, a kernel form no program
rebinds. Found by scanning: sorted, not overlapping."
(hide (define* lexical-faces (subr spin (string) text-faces)
  (lambda (s)
    (let ((n (string-length s)))
      (letrec ((line-end (subr spin (int) int)
                 (lambda (i) (if (or (>= i n) (char=? (string-ref s i) #\newline)) i (line-end (+ i 1)))))
               (string-end (subr spin (int) int)        ; just after the closing quote
                 (lambda (i)
                   (cond ((>= i n) n)
                         ((char=? (string-ref s i) #\\) (string-end (+ i 2)))
                         ((char=? (string-ref s i) #\") (+ i 1))
                         (else (string-end (+ i 1))))))
               (delimiter? (subr pure (char) bool) (lambda (c) (or (char-whitespace? c) (char=? c #\() (char=? c #\)) (char=? c #\") (char=? c #\;))))
               (atom-end (subr spin (int) int)          ; just after a token
                 (lambda (i) (if (or (>= i n) (delimiter? (string-ref s i))) i (atom-end (+ i 1)))))
               ;; Just after the datum from `i`: a list to its close (strings,
               ;; characters and comments in it skipped), else a token.
               (datum-end (subr spin (int) int)
                 (lambda (i)
                   (cond ((>= i n) n)
                         ((or (char=? (string-ref s i) #\') (char=? (string-ref s i) #\`)) (datum-end (+ i 1)))
                         ((char=? (string-ref s i) #\,)
                          (datum-end (if (and (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\@)) (+ i 2) (+ i 1))))
                         ((char=? (string-ref s i) #\") (string-end (+ i 1)))
                         ((char=? (string-ref s i) #\() (list-end (+ i 1) 1))
                         ((and (char=? (string-ref s i) #\#) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\())
                          (list-end (+ i 2) 1))
                         ((and (char=? (string-ref s i) #\#) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\\))
                          (atom-end (+ i 3)))
                         (else (atom-end i)))))
               (list-end (subr spin (int int) int)      ; just after the close at depth 0
                 (lambda (i d)
                   (cond ((>= i n) n)
                         ((char=? (string-ref s i) #\") (list-end (string-end (+ i 1)) d))
                         ((char=? (string-ref s i) #\;) (list-end (line-end i) d))
                         ((and (char=? (string-ref s i) #\#) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\\))
                          (list-end (+ i 3) d))
                         ((char=? (string-ref s i) #\() (list-end (+ i 1) (+ d 1)))
                         ((char=? (string-ref s i) #\)) (if (= d 1) (+ i 1) (list-end (+ i 1) (- d 1))))
                         (else (list-end (+ i 1) d)))))
               ;; A quasiquote's template from `i` to `e`: literal but for each
               ;; `,e` and `,@e` in it.
               (qq-faces (subr spin (int int int text-faces) text-faces)
                 (lambda (i e from acc)
                   (let ((seg (lambda ((to int) (acc text-faces))
                                (if (< from to) (cons (product (#:start from) (#:end to) (#:face 'string)) acc) acc))))
                     (cond ((>= i e) (seg e acc))
                           ((char=? (string-ref s i) #\") (qq-faces (string-end (+ i 1)) e from acc))
                           ((and (char=? (string-ref s i) #\#) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\\))
                            (qq-faces (+ i 3) e from acc))
                           ((char=? (string-ref s i) #\,)
                            (let ((j (datum-end i))) (qq-faces j e j (seg i acc))))
                           (else (qq-faces (+ i 1) e from acc))))))
               (go (subr spin (int text-faces) text-faces)
                 (lambda (i acc)
                   (if (>= i n)
                       (reverse acc)
                       (let ((c (string-ref s i)))
                         (cond ((char=? c #\;)
                                (let ((j (line-end i)))
                                  (go j (cons (product (#:start i) (#:end j) (#:face 'comment)) acc))))
                               ((char=? c #\")
                                (let ((j (string-end (+ i 1))))
                                  (go j (cons (product (#:start i) (#:end j) (#:face 'string)) acc))))
                               ;; A keyword, `#:name`, where a token starts: a literal.
                               ((and (char=? c #\#) (< (+ i 2) n) (char=? (string-ref s (+ i 1)) #\:)
                                     (not (delimiter? (string-ref s (+ i 2))))
                                     (or (= i 0) (delimiter? (string-ref s (- i 1)))))
                                (let ((j (atom-end (+ i 2))))
                                  (go j (cons (product (#:start i) (#:end j) (#:face 'string)) acc))))
                               ;; A character literal, `#\\a`, `#\\space` (`#\\;` and `#\\"` no
                               ;; comment or string).
                               ((and (char=? c #\#) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\\))
                                (let ((j (atom-end (+ i 3))))
                                  (go j (cons (product (#:start i) (#:end j) (#:face 'string)) acc))))
                               ;; Another `#` constant, where a token starts: `#u`, `#t`, `#f`,
                               ;; the `#u8` of `#u8"…"`; not `#(`, `#|`, `#;`.
                               ((and (char=? c #\#) (< (+ i 1) n) (not (delimiter? (string-ref s (+ i 1))))
                                     (not (char=? (string-ref s (+ i 1)) #\|))
                                     (or (= i 0) (delimiter? (string-ref s (- i 1)))))
                                (let ((j (atom-end i)))
                                  (go j (cons (product (#:start i) (#:end j) (#:face 'string)) acc))))
                               ;; Quoted data, whole.
                               ((and (char=? c #\') (or (= i 0) (delimiter? (string-ref s (- i 1)))))
                                (let ((j (datum-end (+ i 1))))
                                  (go j (cons (product (#:start i) (#:end j) (#:face 'string)) acc))))
                               ;; A quasiquote: its template but for what it unquotes.
                               ((and (char=? c #\`) (or (= i 0) (delimiter? (string-ref s (- i 1)))))
                                (let ((j (datum-end (+ i 1))))
                                  (go j (qq-faces i j i acc))))
                               (else (go (+ i 1) acc))))))))
        (go 0 nil))))))

(define-type found (productof (#:faces text-faces) (#:definitions definitions)))

"What a definition's second item defines: a name, `(name …)` (a type
with parameters, Scheme's procedure form), or nothing (\"\")."
(define* defined-name (subr spin (syn) definition)
  (lambda (x)
    (tagcase x
      (#:atom (d a b xpn) (typecase d (symbol s (product (#:name (symbol->string s)) (#:start a) (#:end b)))
                      (else y (product (#:name "") (#:start 0) (#:end 0)))))
      (#:lst (items d a b xpn) (if (pair? items) (defined-name (car items)) (product (#:name "") (#:start 0) (#:end 0))))
      (else y (product (#:name "") (#:start 0) (#:end 0))))))

(hide (define* add-face (subr pure (found int int face) found)
  (lambda (acc a b f)
    (let-fields acc ((faces #:faces) (definitions #:definitions)) (product (#:faces (cons (product (#:start a) (#:end b) (#:face f)) faces))
             (#:definitions definitions))))))

(hide (define* add-definition (subr pure (found definition) found)
  (lambda (acc d) (let-fields acc ((faces #:faces) (definitions #:definitions)) (product (#:faces faces) (#:definitions (cons d definitions)))))))

;; Keywords, type words and defined names, from the syntax read; and the
;; definitions, at the top level or one in (a module's, a `hide`'s). Faces
;; last first.
"The macros a text's forms make or import, by name: each `define-syntax`'s,
and each named in an `import-with-syntax`'s `(only …)`, at the top level or
in a `hide` or `module`; their uses' heads are coloured as a keyword's."
(hide (define* macro-names (subr spin ((listof syn acyclic)) strings)
  (lambda (forms)
    (let ((sym (lambda ((x syn)) (tagcase x (#:atom (d a b xpn) (typecase d (symbol s (symbol->string s)) (else y ""))) (else y "")))))
      (loop go spin ((fs (listof syn acyclic) forms) (acc strings nil)) strings
        (if (null? fs) acc
            (tagcase (car fs)
              (#:lst (items d a b xpn)
                (let ((h (if (pair? items) (sym (car items)) "")))
                  (go (if (and (pair? items) (or (string=? h "hide") (string=? h "module"))) (append (cdr items) (cdr fs)) (cdr fs))
                      (cond ((and (string=? h "define-syntax") (pair? (cdr items)) (not (string=? (sym (car (cdr items))) "")))
                             (cons (sym (car (cdr items))) acc))
                            ((string=? h "import-with-syntax")
                             (loop only spin ((is (listof syn acyclic) (cdr items)) (acc strings acc)) strings
                               (if (null? is) acc
                                   (tagcase (car is)
                                     (#:lst (os d a b xpn)
                                       (if (and (pair? os) (string=? (sym (car os)) "only"))
                                           (only (cdr is) (loop names spin ((ns (listof syn acyclic) (cdr os)) (acc strings acc)) strings
                                                            (if (null? ns) acc (names (cdr ns) (if (string=? (sym (car ns)) "") acc (cons (sym (car ns)) acc))))))
                                           (only (cdr is) acc)))
                                     (else y (only (cdr is) acc))))))
                            (else acc)))))
              (else y (go (cdr fs) acc)))))))))

(hide (define-rec
  (tree-faces (->* ((listof syn acyclic) int found strings) found)
    (lambda (forms depth acc ms)
      (if (null? forms)
          acc
          (tree-faces (cdr forms) depth (syn-faces (car forms) depth acc ms) ms))))

  (syn-faces (->* (syn int found strings) found)
    (lambda (x depth acc ms)
      (tagcase x
        (#:lst (items d a b xpn)
          (let ((head (if (pair? items)
                          (tagcase (car items)
                            (#:atom (hd ha hb xpn)
                              (typecase hd (symbol h (product (#:name (symbol->string h)) (#:start ha) (#:end hb)))
                                (else y (product (#:name "") (#:start 0) (#:end 0)))))
                            (else y (product (#:name "") (#:start 0) (#:end 0))))
                          (product (#:name "") (#:start 0) (#:end 0)))))
            (let-fields head ((head-name #:name) (start #:start) (end #:end)) (let* ((name head-name)
                   (acc (cond ((or (member? name keywords string=?) (member? name ms string=?))
                               (add-face acc start end 'keyword))
                              ((member? name type-words string=?)
                               (add-face acc start end 'type))
                              (else acc)))
                   (acc (if (and (member? name definers string=?) (pair? items) (pair? (cdr items)))
                            (let ((defined (defined-name (car (cdr items)))))
                              (let-fields defined ((name #:name) (defined-start #:start) (defined-end #:end)) (if (string=? name "")
                                  acc
                                  (let ((acc (add-face acc defined-start defined-end 'function-name)))
                                    (if (<= depth 1) (add-definition acc defined) acc)))))
                            acc))
                   ;; `(define-rec (name T init) …)`: each item's name.
                   (acc (if (string=? name "define-rec")
                            (loop go spin ((is (listof syn acyclic) (if (pair? items) (cdr items) nil)) (acc found acc)) found
                              (if (null? is) acc
                                  (go (cdr is)
                                      (tagcase (car is)
                                        (#:lst (its d a b xpn)
                                          (let ((defined (defined-name (car is))))
                                            (let-fields defined ((name #:name) (defined-start #:start) (defined-end #:end)) (if (string=? name "") acc
                                                (let ((acc (add-face acc defined-start defined-end 'function-name)))
                                                  (if (<= depth 1) (add-definition acc defined) acc))))))
                                        (else y acc)))))
                            acc)))
              ;; The rest, after a head; all of it if the first is no symbol
              ;; (a `let`'s bindings, `((go T e) …)`: its first binding too).
              (tree-faces (if (and (pair? items) (not (string=? head-name ""))) (cdr items) items) (+ depth 1) acc ms)))))
        (#:dotted (items tail d a b xpn) (syn-faces tail (+ depth 1) (tree-faces items (+ depth 1) acc ms) ms))
        (#:vec (items d a b xpn) (tree-faces items (+ depth 1) acc ms))
        (#:atom (d a b xpn) acc))))))

"Two sorted lists of faces as one, a face of `a` before one of `b` that
starts where it does."
(define* merge-faces (subr spin (text-faces text-faces) text-faces)
  (lambda (a b)
    (cond ((null? a) b)
          ((null? b) a)
          ((<= (extract (car a) #:start) (extract (car b) #:start)) (cons (car a) (merge-faces (cdr a) b)))
          (else (cons (car b) (merge-faces a (cdr b)))))))

"Where the outermost construct still open in a read starts, from the
reader's context (its marks: innermost first, each `(name start …)`); -1
if none is."
(hide (define* open-start (subr (maxeff (read @c) spin) ((listof datum @c)) int)
  (lambda (ctx)
    (loop go (maxeff (read @c) spin) ((l (listof datum @c) ctx) (found int -1)) int
      (if (null? l)
          found
          (let ((e (car l)))
            (go (cdr l)
                (if (and (pair? e) (pair? (cdr e)) (symbol? (car e))
                         (not (symbol=? (car e) 'top)) (not (symbol=? (car e) 'comment)))
                    (typecase (car (cdr e)) (int i i) (else y found))
                    found))))))))

"A reader's state partway through a text, at `at`: since the reader
changes nothing (its states are values), it can be resumed from there for
any text that is the same before `at`."
(define-type checkpoint (productof (#:at int) (#:state state)))
(define-type checkpoints (listof checkpoint acyclic))
"What a syntax actor keeps between reads: the text read last, and the
checkpoints in it, in order."
(define-type memory (productof (#:text string) (#:checkpoints checkpoints)))
(define no-memory memory (product (#:text "") (#:checkpoints nil)))

"Where `a` and `b` first differ (the shorter's length if one is the start
of the other)."
(hide (define* first-difference (subr spin (string string) int)
  (lambda (a b)
    (let ((n (min (string-length a) (string-length b))))
      (loop go spin ((i int 0)) int
        (if (or (>= i n) (not (char=? (string-ref a i) (string-ref b i)))) i (go (+ i 1))))))))

"The checkpoints of `cs` at or before `d`, in order."
(hide (define* checkpoints-before (subr spin (checkpoints int) checkpoints)
  (lambda (cs d)
    (cond ((null? cs) nil)
          ((> (extract (car cs) #:at) d) nil)
          (else (cons (car cs) (checkpoints-before (cdr cs) d)))))))


"Text `s` read from `from` on, given the reader's state there: the state at
the end, and a checkpoint at each line after `from`, newest first, onto
`acc`. Any position would do; a state there is good for any text that is
the same before it."
(hide (define* read-from (subr (maxeff reader-eff spin) (string int state checkpoints)
                         (productof (#:state state) (#:checkpoints checkpoints)))
  (lambda (s from st acc)
    (let ((n (string-length s)))
      (letrec ((boundary (subr spin (int) int)        ; the next line start after i; or n
                 (lambda (i)
                   (cond ((>= i n) n)
                         ((char=? (string-ref s (- i 1)) #\newline) i)
                         (else (boundary (+ i 1))))))
               (go (subr (maxeff reader-eff spin) (int state checkpoints) (productof (#:state state) (#:checkpoints checkpoints)))
                 (lambda (i st acc)
                   (if (>= i n)
                       (product (#:state st) (#:checkpoints acc))
                       (let* ((j (boundary (+ i 1)))
                              (st2 (eager-feed-string st (substring s i j))))
                         (go j st2 (if (< j n) (cons (product (#:at j) (#:state st2)) acc) acc)))))))
        (go from st acc))))))


(hide (define* append-definitions (subr spin (definitions links) definitions)
  (lambda (ds ls)
    (if (null? ds)
        (loop go spin ((ls links ls)) definitions
          (if (null? ls) nil
              (cons (product (#:name (extract (car ls) #:name)) (#:start (extract (car ls) #:start))
                             (#:end (extract (car ls) #:end)))
                    (go (cdr ls)))))
        (cons (car ds) (append-definitions (cdr ds) ls))))))

"What text `s` of revision `rev` is, from the reader's state `st` at its
end: the text of file `file`, the macros it imports found in `known` (the
index's)."
(hide (define* annotation-of (subr (maxeff reader-eff spin) (string int state string files-macros) annotation)
  (lambda (s rev st file known)
    (let* ((status (eager-status st))
           (found (tree-faces (eager-state-syntax st) 0 (product (#:faces nil) (#:definitions nil)) (macro-names (eager-state-syntax st))))
           (problem (case status
                      ((error) (eager-state-message st))
                      ((incomplete) "a form is not closed")
                      (else "")))
           (at (case status
                 ((error) (min (eager-state-position st) (max 0 (- (string-length s) 1))))
                 ((incomplete) (max 0 (open-start (eager-context st))))
                 (else -1)))
           (tree (reverse (extract found #:faces)))
           (links (m-resolve::import-links (eager-state-syntax st)))
           (refs (m-resolve::resolve-text (eager-state-syntax st) (m-resolve::imported-macro-sigs file links known)))
           ;; A binding site, a name a scope binds (resolve.fx's references to
           ;; themselves), coloured apart from the uses of it.
           (bound (loop go spin ((rs references refs)) text-faces
                    (cond ((null? rs) nil)
                          ((and (>= (extract (car rs) #:binder-start) 0) (= (extract (car rs) #:start) (extract (car rs) #:binder-start)))
                           (cons (product (#:start (extract (car rs) #:start)) (#:end (extract (car rs) #:end)) (#:face 'variable-name)) (go (cdr rs))))
                          (else (go (cdr rs))))))
           (marked (if (< at 0) tree
                       (merge-faces tree (list (product (#:start at) (#:end (+ at 1)) (#:face 'error)))))))
      (product (#:revision rev) (#:faces (merge-faces (lexical-faces s) (merge-faces marked bound)))
               ;; The names imported count as definitions too: M-. from another
               ;; file lands on the import, and goes on from there.
               (#:definitions (append-definitions (reverse (extract found #:definitions)) links))
               (#:references refs)
               (#:links links)
               (#:macros (m-resolve::text-macro-sigs (eager-state-syntax st) nil))
               (#:problem problem) (#:problem-at at))))))

"Text `s`, of revision `rev`, read -- from the last checkpoint before where
it first differs from the text read last -- and what it is; and the
memory for next time. The text of file `file`, the index's macros `known`."
(define* analyze-incremental (subr (maxeff reader-eff spin) (string int memory string files-macros) (productof (#:annotation annotation) (#:memory memory)))
  (lambda (s rev mem file known)
    (let-fields mem ((text #:text) (checkpoints #:checkpoints)) (let* ((d (first-difference text s))
           (kept (checkpoints-before checkpoints d))
           (base (if (null? kept) (product (#:at 0) (#:state (eager-start-fx26))) (last kept)))
           (read (read-from s (extract base #:at) (extract base #:state) (reverse kept)))
           (st (eager-feed (extract read #:state) #\newline)))
      (product (#:annotation (annotation-of s rev st file known))
               (#:memory (product (#:text s) (#:checkpoints (reverse (extract read #:checkpoints))))))))))

"Text `s`, of revision `rev`, read whole, and what it is."
(define* analyze (subr (maxeff reader-eff spin (read @globals)) (string int) annotation)
  (lambda (s rev) (extract (analyze-incremental s rev no-memory "" nil) #:annotation)))

(define-type syntax-state (productof (#:buffer (actor buffer)) (#:revision int) (#:memory (ref memory @ed))))

"Message for a syntax actor: a snapshot of its buffer, read after the turn
unless it is of the revision read last."
(hide (define* syntax-snapshot (subr pure (snapshot) (msg syntax-state))
  (lambda (snap)
    (let-fields snap ((snap-text #:text) (snap-revision #:revision)) (lambda ((st syntax-state))
      (let-fields st ((revision #:revision) (memory #:memory) (buffer #:buffer)) (let ((rev snap-revision) (b buffer))
        (if (= rev revision)
            (same st)
            (let ((text snap-text) (cell memory))
              (reply-with (product (#:buffer b) (#:revision rev) (#:memory cell))
                          (list (lambda ()
                                  (let ((r (analyze-incremental (rope->string text) rev (get cell)
                                                                (extract (actor-state b) #:file) (known-macros))))
                                    (let-fields r ((r-memory #:memory) (annotation #:annotation)) (begin (set cell r-memory)
                                      (tell! b (annotate annotation)))))))))))))))))

"Message for a syntax actor: the text read last read again, the index
having learned macros, so that their binders are found."
(hide (define* syntax-refresh (subr pure () (msg syntax-state))
  (lambda ()
    (lambda ((st syntax-state))
      (let-fields st ((revision #:revision) (memory #:memory) (buffer #:buffer))
        (let ((rev revision) (b buffer) (cell memory))
          (if (< rev 0) (same st)
              (reply-with st
                          (list (lambda ()
                                  (let ((r (analyze-incremental (extract (get cell) #:text) rev (get cell)
                                                                (extract (actor-state b) #:file) (known-macros))))
                                    (let-fields r ((r-memory #:memory) (annotation #:annotation)) (begin (set cell r-memory)
                                      (tell! b (annotate annotation)))))))))))))))

"The syntax actors made, for `syntax-refresh`."
(define syntax-actors (ref (listof (actor syntax-state) acyclic) @ed) (new nil))

;; Every syntax actor read again when the index learns macros (buffer.fx's
;; `macros-learned`).
(set-macros-learned! (lambda ()
                       (loop go cmd-eff ((l (listof (actor syntax-state) acyclic) (get syntax-actors))) unit
                         (if (null? l) #u (begin (tell! (car l) (syntax-refresh)) (go (cdr l)))))))

"Whether a file is FX-26: its name ends in `.fx`."

"What attaches its analysis to a Scheme buffer (scheme.fx sets it), as
`attach-syntax` attaches the syntax actor to an FX-26 one."
(define scheme-attach (ref (listof (subr (maxeff (alloc @ed) (read @globals) spin) ((actor buffer) string) cmds) acyclic) @ed) (new nil))

"What attaches the CFA's client (cfa.fx sets it) to a file's buffer, by
its file's name."
(define flow-attach (ref (listof (subr (maxeff (alloc @ed) (read @globals) spin) ((actor buffer) string) cmds) acyclic) @ed) (new nil))
"For an FX-26 or a Scheme file's buffer, what `flow-attach` gives."
(define* attach-flow (subr (maxeff (alloc @ed) (read @ed) (read @globals) spin) ((actor buffer) string) cmds)
  (lambda (b file)
    (if (and (pair? (get flow-attach)) (or (fx26-file? file) (scheme-name? file))) ((car (get flow-attach)) b file) nil)))

"For an FX-26 buffer, a syntax actor, and the commands that make it idle
and subscribe it; for a Scheme one, what `scheme-attach` gives; for
another, none."
(define* attach-syntax (subr (maxeff (alloc @ed) (read @ed) (read @globals) spin) ((actor buffer) string) cmds)
  (lambda (b name)
    (if (and (string=? (extract (actor-state b) #:kind) "<scheme>") (pair? (get scheme-attach)))
        ((car (get scheme-attach)) b name)
    (if (string=? (extract (actor-state b) #:kind) "<fx26>")
        (let ((sx (spawn-actor (string-append "syntax of " name)
                               (product (#:buffer b) (#:revision -1) (#:memory (the (ref memory @ed) (new no-memory)))))))
          (list (lambda () (begin (set-class! sx idle) (set syntax-actors (cons sx (get syntax-actors)))))
                (tell b (subscribe -1 (lambda ((s snapshot)) (tell-latest sx "snapshot" (syntax-snapshot s)))))))
        nil))))

;; The syntax actor and the flow analysis's, for each buffer of a file shown
;; (buffer.fx's `attach-to-buffer`).
(add-buffer-attacher! (lambda ((b (actor buffer)) (name string) (file string) (new bool))
                        (append (attach-syntax b name) (attach-flow b file))))

;; The index's analysis of a file's text (buffer.fx's `analyze-text`).
(set-text-analyzer! analyze)
