;;; claude.fx: Claude, through Anthropic's Messages API, talked with in a
;;; buffer; it looks at the editor and acts in it through tools.
;;;
;;;   M-x claude         *claude* shown in another window, and selected
;;;   RET in *claude*    the text after the last `> ` sent
;;;   C-c C-k            in *claude*: the request out given up
;;;   M-x claude-ask     a question read in the minibuffer, sent
;;;   M-x claude-reset   the conversation forgotten
;;;   C-c m, C-c e       in *claude*: which model is asked (M-x claude-model),
;;;                      how hard it thinks (M-x claude-effort)
;;;
;;; *claude*'s mode line says the model and its price, and what every
;;; request since the editor began has used and cost; after each answer, a
;;; line says what that question cost. Prices are claude-models.json's.
;;;
;;; The editor runs the agent loop. A request is one run of
;;; ../bin/heist-claude, which posts the body it is given to the API with
;;; curl and writes the answer; the main loop polls it (`claude-poll!`), as
;;; it polls the CFA. If the answer asks for tools, each is run in the
;;; editor, in turn -- most in a turn of the frame's, which can read every
;;; buffer -- their results added to the conversation, and the next request
;;; made. The turn is over when an answer asks for none.
;;;
;;; The system prompt and the tools' definitions are files beside this one
;;; (claude-system.md, claude-tools.json), read for each request, so that
;;; they can be changed while the editor runs. The conversation is kept as
;;; the JSON the API gave (json.fx), and sent back as it came, thinking
;;; blocks too. A turn that fails is forgotten: the conversation is again
;;; what it was before the turn's question.
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)
                    (m-buffer (load-moduleof "buffer.fx" m-base) #:qualified)
                    (m-keymap (load-moduleof "keymap.fx" m-base) #:qualified)
                    (m-docs (load-moduleof "docs.fx") #:qualified)
                    (m-sexp (load-moduleof "sexp.fx" m-base m-buffer) #:qualified)
                    (m-view (load-moduleof "view.fx" m-base m-buffer) #:qualified)
                    (m-frame (load-moduleof "frame.fx" m-base m-buffer m-keymap) #:qualified)
                    (m-process (load-moduleof "process.fx" m-base m-buffer m-keymap m-sexp m-frame) #:qualified)
                    (m-help (load-moduleof "help.fx" m-base m-buffer m-keymap m-docs m-sexp m-frame m-process) #:qualified)
                    (m-eval (load-moduleof "eval.fx" m-base m-buffer m-keymap m-docs m-sexp m-view m-frame) #:qualified)))
(hide (import m-keymap define-buffer-key!))
(hide (import m-docs define-doc!))
(hide (import m-base spawn-actor tell tell! actor-state reply-with string->rope rope->string
              rope-length rope-insert rope-delete rope-substring rope-line-start rope-line-end
              rope-line-of rope-line-count make-regexp regexp-search json-parse json-write
              json-ref json-ref-string json-ref-int json-elements json-str json-int json-bool
              json-array json-object json-field base-name
              (type actor msg reply cmds rope regexp json jsons strings ints)
              (effect turn-eff cmd-eff)))
(hide (import m-buffer set-wrap! attach-to-buffer new-buffer buffer-of with-text with-point say fold-case? notify
              (type buffer)))
(hide (import m-frame same-actor? frame-of with-echo selected-window draw echo in-buffer
 show-other-window read-completing read-string find-buffer find-file-buffer
 unique-name file-text listing-text command-named define-command!
 (type windows buffer-infos frame)))
(hide (import m-help sorted-command-names command-summary))
(hide (import-with-syntax m-buffer (only define-buffer-command)))
(hide (import-with-syntax m-frame (only define-frame-command frame-lambda)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop unless let-fields)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-join))

;;; ------------------------------------------------------------ state

"What a tool's result is given to: its text, and whether it is an error."
(define-type claude-k (subr cmd-eff (string bool) unit))

(hide (define model (ref string @ed) (new "claude-opus-5-5")))
(hide (define effort (ref string @ed) (new "medium")))
"The most requests one question may make (each answer that asks for tools
makes one more)."
(hide (define max-rounds int 40))

"The conversation, newest message first; and what it was before this
turn's question, to go back to if the turn fails."
(hide (define history (ref jsons @ed) (new nil)))
(hide (define history-before (ref jsons @ed) (new nil)))
"Whether a turn is under way; whether it has been given up (C-c C-k while
tools run); how many requests it has made; the tokens it has used."
(hide (define busy (ref bool @ed) (new #f)))
(hide (define cancelled (ref bool @ed) (new #f)))
(hide (define rounds (ref int @ed) (new 0)))
(hide (define tokens-in (ref int @ed) (new 0)))
(hide (define tokens-cached (ref int @ed) (new 0)))
(hide (define tokens-out (ref int @ed) (new 0)))
(hide (define turn-cost (ref int @ed) (new 0)))
(hide (define turn-requests (ref int @ed) (new 0)))
"What every request since the editor began has used and cost: tokens of
input not cached, read from the cache, and written to it; of output; the
cost, in billionths of a dollar (`priced`); the requests, and how many of
them were of a model of no known price."
(hide (define all-in (ref int @ed) (new 0)))
(hide (define all-read (ref int @ed) (new 0)))
(hide (define all-written (ref int @ed) (new 0)))
(hide (define all-out (ref int @ed) (new 0)))
(hide (define all-cost (ref int @ed) (new 0)))
(hide (define all-requests (ref int @ed) (new 0)))
(hide (define all-unpriced (ref int @ed) (new 0)))
"The models claude-models.json names, for M-x claude-model to complete."
(hide (define known-models (ref strings @ed) (new nil)))
"The request out: ../bin/heist-claude's process, and what it has written."
(hide (define request (ref ints @ed) (new nil)))
(hide (define answer (ref string @ed) (new "")))
"The tool running, waiting to be given its result: the failure handler
gives it one if the tool's turn fails (`claude-turn-failed!`)."
(hide (define tool-waiting (ref (listof claude-k acyclic) @ed) (new nil)))
"*claude* and the frame it is in, once made; and where in it the
conversation has reached, after which is what the user is typing."
(define-type chat-place (productof (#:frame (actor frame)) (#:buffer (actor buffer))))
(hide (define chat (ref (listof chat-place acyclic) @ed) (new nil)))
(hide (define out-at (ref int @ed) (new 0)))

(hide (define prompt string "\n> "))

;;; ------------------------------------------------------------ *claude*

"`b`, not modified: *claude* is never a file's."
(hide (define* unmodified (subr pure (buffer) buffer)
  (lambda (b)
    (let-fields b ((text #:text) (point #:point) (mark #:mark) (revision #:revision) (undo #:undo) (subscribers #:subscribers)) (buffer-of b text point mark revision #f
               undo subscribers)))))

"Message for *claude*: `s` put where the conversation has reached, before
any input typed after it; point after it if it was there or later (as
comint does)."
(hide (define* chat-insert (subr pure (string) (msg buffer))
  (lambda (s)
    (lambda ((b buffer))
      (let-fields b ((text #:text) (point #:point)) (let* ((t text)
             (at (min (get out-at) (rope-length t)))
             (n (string-length s))
             (p point)
             (b2 (unmodified (with-text b (rope-insert t at s) (if (>= p at) (+ p n) p)))))
        (reply-with b2 (cons (lambda () (set out-at (+ at n))) (notify b2)))))))))

"`s` said in *claude*."
(hide (define* say! (subr cmd-eff (string) unit)
  (lambda (s)
    (let ((c (get chat)))
      (unless (null? c) (tell! (extract (car c) #:buffer) (chat-insert s)))))))
"`s` in the echo area."
(hide (define* echo! (subr cmd-eff (string) unit)
  (lambda (s)
    (let ((c (get chat)))
      (unless (null? c) (tell! (extract (car c) #:frame) (echo s)))))))

"`s`, cut to `n` characters, its newlines made spaces."
(hide (define* clipped (subr spin (string int) string)
  (lambda (s n)
    (let ((t (if (> (string-length s) n) (string-append (substring s 0 n) "...") s)))
      (list->string (loop go spin ((i int (- (string-length t) 1)) (acc (listof char acyclic) nil)) (listof char acyclic)
                      (if (< i 0) acc
                          (go (- i 1) (cons (if (char=? (string-ref t i) #\newline) #\space (string-ref t i)) acc)))))))))

;;; ------------------------------------------------------------ models and money

(hide (define* file-string (subr (maxeff (io fs-read) spin) (string) string)
  (lambda (file) (rope->string (extract (file-text file) #:text)))))

"The models of claude-models.json, read now; and its names kept."
(hide (define* models! (subr cmd-eff () jsons)
  (lambda ()
    (let ((ms (tagcase (json-parse (file-string "claude-models.json"))
                (#:ok j (tagcase (json-ref j "models") (#:some m (json-elements m)) (#:none u nil)))
                (#:bad why nil))))
      (begin
        (set known-models (loop go spin ((ms jsons ms)) strings
                            (if (null? ms) nil (cons (json-ref-string (car ms) "id") (go (cdr ms))))))
        ms)))))

"What claude-models.json says of model `id`."
(hide (define* model-entry! (subr cmd-eff (string) (sumof (#:none unit) (#:some json)))
  (lambda (id)
    (loop go spin ((ms jsons (models!))) (sumof (#:none unit) (#:some json))
      (cond ((null? ms) (sum #:none #u))
            ((string=? (json-ref-string (car ms) "id") id) (sum #:some (car ms)))
            (else (go (cdr ms))))))))

"What a request cost, in billionths of a dollar, at the prices of model
entry `e`: `in` tokens of input not cached, `read` from the cache,
`written` to it, `out` of output. A price is in thousandths of a dollar a
million tokens, a token's cost in billionths of a dollar. Past
`long_above` tokens of prompt, the `long` prices."
(hide (define* priced (subr spin (json int int int int) int)
  (lambda (e in read written out)
    (let* ((above (json-ref-int e "long_above" 0))
           (p (if (and (> above 0) (> (+ in (+ read written)) above))
                  (tagcase (json-ref e "long") (#:some l l) (#:none u e))
                  e)))
      (+ (* in (json-ref-int p "input" 0))
         (+ (* read (json-ref-int p "cache_read" 0))
            (+ (* written (json-ref-int p "cache_write" 0)) (* out (json-ref-int p "output" 0)))))))))

"`k`, at least `n` digits, with 0s before."
(hide (define* digits (subr spin (int int) string)
  (lambda (k n)
    (let ((s (int->string k)))
      (if (>= (string-length s) n) s (string-append (substring "000000000" 0 (- n (string-length s))) s))))))

"Billionths of a dollar as dollars: $0.0123."
(hide (define* dollars (subr spin (int) string)
  (lambda (n)
    (let ((c (quotient (+ n 50000) 100000)))       ; in hundredths of a cent
      (string-append "$" (int->string (quotient c 10000)) "." (digits (remainder c 10000) 4))))))

"A price, in thousandths of a dollar a million tokens, in dollars: $4,
$2.50, $0.10, $0.125."
(hide (define* price-words (subr spin (int) string)
  (lambda (m)
    (let ((d (quotient m 1000)) (r (remainder m 1000)))
      (string-append "$" (int->string d)
                     (cond ((= r 0) "")
                           ((= (remainder r 10) 0) (string-append "." (digits (quotient r 10) 2)))
                           (else (string-append "." (digits r 3)))))))))

"A count of tokens, short: 950, 12.3k, 1.2M."
(hide (define* token-words (subr spin (int) string)
  (lambda (n)
    (cond ((< n 1000) (int->string n))
          ((< n 1000000) (string-append (int->string (quotient n 1000)) "." (int->string (quotient (remainder n 1000) 100)) "k"))
          (else (string-append (int->string (quotient n 1000000)) "." (int->string (quotient (remainder n 1000000) 100000)) "M"))))))

"A model's short name and prices, as the mode line says them."
(hide (define* model-words! (subr cmd-eff (string) string)
  (lambda (id)
    (tagcase (model-entry! id)
      (#:some e (let ((s (json-ref-string e "short")))
                (string-append (if (string=? s "") id s) " " (price-words (json-ref-int e "input" 0)) "/"
                               (price-words (json-ref-int e "output" 0)) "/Mtok")))
      (#:none u (string-append id " (price unknown)"))))))

"*claude*'s mode line made to say the model, its prices, and what Claude
has cost since the editor began."
(hide (define* update-mode! (subr cmd-eff () unit)
  (lambda ()
    (begin
      (m-view::set-mode-note! "*claude*"
                      ;; Most wanted first: a narrow window cuts the end off.
                      (string-append "  " (model-words! (get model)) " " (get effort)
                                     (if (get busy) " | waiting" "")
                                     " | " (dollars (get all-cost)) (if (> (get all-unpriced) 0) "+?" "")
                                     " | " (int->string (get all-requests)) " req "
                                     (token-words (+ (get all-in) (+ (get all-read) (get all-written)))) " in "
                                     (token-words (get all-out)) " out, " (token-words (get all-read)) " cached"))
      (let ((c (get chat)))
        (unless (null? c)
          (tell! (extract (car c) #:buffer) (lambda ((b buffer)) (reply-with b (notify b))))))))))

;;; ------------------------------------------------------------ the tools

"What a tool run in the frame's turn gives: the frame after it, what to do
after the turn, and its result."
(define-type tool-out (productof (#:frame frame) (#:cmds cmds) (#:text string) (#:error bool)))
(hide (define* out (subr pure (frame string) tool-out)
  (lambda (f s) (product (#:frame f) (#:cmds nil) (#:text s) (#:error #f)))))
(hide (define* out-error (subr pure (frame string) tool-out)
  (lambda (f s) (product (#:frame f) (#:cmds nil) (#:text s) (#:error #t)))))

"Lines `from` to `to` of `t` (from 1; `to` 0: to the end), each after its
number and a tab; 2000 at most."
(hide (define* numbered-lines (subr spin (rope int int) string)
  (lambda (t from to)
    (let* ((count (rope-line-count t))
           (a (max 1 from))
           (b0 (if (<= to 0) count (min to count)))
           (b (min b0 (+ a 1999))))
      (if (> a count)
          (string-append "(The text has " (int->string count) " lines.)")
          (string-append
           (apply string-append
                  (the strings
                       (loop go spin ((i int b) (acc strings nil)) strings
                         (if (< i a) acc
                             (go (- i 1) (cons (string-append (int->string i) "\t"
                                                              (rope-substring t (rope-line-start t (- i 1)) (rope-line-end t (- i 1)))
                                                              "\n")
                                               acc))))))
           (if (< b b0)
               (string-append "(Lines " (int->string (+ b 1)) " to " (int->string b0) " not shown: ask for them.)\n")
               "")))))))

"Where position `p` of `t` is, as `line L, column C` (both from 1)."
(hide (define* place-words (subr spin (rope int) string)
  (lambda (t p)
    (let ((i (rope-line-of t p)))
      (string-append "line " (int->string (+ i 1)) ", column " (int->string (+ 1 (- p (rope-line-start t i)))))))))

"editor_state: the windows, what each shows and where its point is, the
selected one, and the echo area."
(hide (define* editor-state (subr turn-eff (frame) string)
  (lambda (f)
    (let-fields f ((f-windows #:windows) (echo #:echo) (mini #:mini) (buffers #:buffers) (selected #:selected)) (let ((sel selected))
      (string-append
       "Windows, top to bottom (* the selected one):\n"
       (apply string-append
              (the strings
                   (loop go turn-eff ((ws windows f-windows)) strings
                     (if (null? ws) nil
                         (let* ((w (car ws))
                                (st (actor-state (extract w #:buffer)))
                                (t (extract st #:text))
                                (mark (extract st #:mark)))
                           (let-fields st ((name #:name) (file #:file) (modified #:modified) (point #:point)) (let-fields w ((id #:id) (height #:height)) (cons (string-append (if (= id sel) "* " "  ") name
                                                (if (string=? file "") "" (string-append " (file " file ")"))
                                                (if modified ", modified" "")
                                                ": point at " (place-words t point)
                                                (if (< mark 0) "" (string-append "; mark at " (place-words t (min mark (rope-length t)))))
                                                "; " (int->string (rope-line-count t)) " lines; "
                                                (int->string (- height 1)) " rows shown\n")
                                 (go (cdr ws))))))))))
       "Echo area: " (if (string=? echo "") "(empty)" echo) "\n"
       (tagcase mini
         (#:reading m (let-fields m ((m-prompt #:prompt) (text #:text)) (string-append "The minibuffer is reading: " m-prompt text "\n")))
         (else y ""))
       (int->string (length buffers)) " buffers (list_buffers lists them).\n"))))))

"list_buffers: each buffer's name, file, size and kind."
(hide (define* buffer-list (subr turn-eff (frame) string)
  (lambda (f)
    (apply string-append
           (the strings
                (loop go turn-eff ((bs buffer-infos (extract f #:buffers))) strings
                  (if (null? bs) nil
                      (let* ((st (actor-state (extract (car bs) #:actor)))
                             (kind (extract st #:kind)))
                        (let-fields st ((name #:name) (file #:file) (modified #:modified) (text #:text)) (cons (string-append name
                                             (if (string=? file "") "" (string-append "\tfile " file))
                                             (if modified "\tmodified" "")
                                             "\t" (int->string (rope-line-count text)) " lines"
                                             (if (string=? kind "") "" (string-append "\t" kind))
                                             "\n")
                              (go (cdr bs))))))))))))

"The buffer named `name`'s actor, if there is one."
(hide (define* buffer-named (subr spin (frame string) (sumof (#:none unit) (#:found (actor buffer))))
  (lambda (f name)
    (tagcase (find-buffer (extract f #:buffers) name)
      (#:found info (sum #:found (extract info #:actor)))
      (#:none u (sum #:none #u))))))

"Matches of `re` in buffer `name`'s text `t`, a line each, `limit` at most."
(hide (define* matches-in (subr spin (regexp string rope int) strings)
  (lambda (re name t limit)
    (let ((s (rope->string t)) (n (rope-length t)))
      (loop go spin ((from int 0) (left int limit)) strings
        (if (or (<= left 0) (> from n)) nil
            (tagcase (regexp-search re s from #t)
              (#:none u nil)
              (#:some m (let* ((i (rope-line-of t (extract m #:start)))
                             (e (rope-line-end t i)))
                        (cons (string-append name ":" (int->string (+ i 1)) ": " (rope-substring t (rope-line-start t i) e) "\n")
                              (go (+ e 1) (- left 1))))))))))))

"search_buffers: lines matching a regexp, in one buffer or all."
(hide (define* search-buffers (subr turn-eff (frame json) tool-out)
  (lambda (f input)
    (let ((which (json-ref-string input "buffer")))
      (tagcase (make-regexp (json-ref-string input "regexp") (fold-case? (json-ref-string input "regexp")))
        (#:bad why (out-error f (string-append "Bad regexp: " why)))
        (#:ok re
          (let ((found (loop go turn-eff ((bs buffer-infos (extract f #:buffers)) (left int 200)) strings
                         (cond ((or (null? bs) (<= left 0)) nil)
                               ((and (not (string=? which "")) (not (string=? (extract (car bs) #:name) which))) (go (cdr bs) left))
                               (else (let ((ms (matches-in re (extract (car bs) #:name)
                                                           (extract (actor-state (extract (car bs) #:actor)) #:text) left)))
                                       (append ms (go (cdr bs) (- left (length ms))))))))))
            (out f (if (null? found) "No matches" (apply string-append found))))))))))

"The words of `s`, between spaces."
(hide (define* words-of (subr spin (string) strings)
  (lambda (s)
    (let ((n (string-length s)))
      (loop go spin ((i int 0) (from int 0)) strings
        (cond ((>= i n) (if (> i from) (list (substring s from i)) nil))
              ((char=? (string-ref s i) #\space)
               (if (> i from) (cons (substring s from i) (go (+ i 1) (+ i 1))) (go (+ i 1) (+ i 1))))
              (else (go (+ i 1) from))))))))

"list_commands: the commands whose names have every word, with their keys
and what they do; with no words, every command's name."
(hide (define* list-commands (subr turn-eff (json) string)
  (lambda (input)
    (let* ((ws (words-of (json-ref-string input "words")))
           (all (sorted-command-names)))
      (if (null? ws)
          (string-join all "\n")
          (let ((found (loop go turn-eff ((ns strings all)) strings
                         (cond ((null? ns) nil)
                               ((loop each spin ((ws strings ws)) bool
                                  (or (null? ws) (and (>= (string-search (car ns) (car ws) 0) 0) (each (cdr ws)))))
                                (cons (command-summary (car ns)) (go (cdr ns))))
                               (else (go (cdr ns)))))))
            (if (null? found) "No command matches" (apply string-append found))))))))

"Message for a buffer: `len` characters at `at` replaced by `s`, as one
change that undo undoes; point kept on the same text."
(hide (define* replace-at (subr pure (int int string) (msg buffer))
  (lambda (at len s)
    (lambda ((b buffer))
      (let-fields b ((text #:text) (point #:point)) (let* ((t text)
             (e (min (rope-length t) (+ at len)))
             (p point)
             (k (string-length s))
             (b2 (with-text b (rope-insert (rope-delete t at e) at s)
                            (cond ((< p at) p) ((< p e) (+ at k)) (else (+ p (- k (- e at))))))))
        (reply-with b2 (notify b2))))))))

"edit_buffer: `old_text`, found once, replaced by `new_text`; or, with no
`old_text`, `new_text` inserted at point."
(hide (define* edit-buffer (subr turn-eff (frame json) tool-out)
  (lambda (f input)
    (let ((name (json-ref-string input "buffer"))
          (old (json-ref-string input "old_text"))
          (new (json-ref-string input "new_text")))
      (if (string=? name "*claude*")
          (out-error f "*claude* is the conversation: it is not edited by tools")
          (tagcase (buffer-named f name)
            (#:none u (out-error f (string-append "No buffer " name)))
            (#:found b
              (let* ((st (actor-state b))
                     (t (extract st #:text))
                     (s (rope->string t)))
                (let-fields st ((point #:point)) (if (string=? old "")
                    (product (#:frame f) (#:cmds (list (tell b (replace-at point 0 new))))
                             (#:text (string-append "Inserted at " (place-words t point))) (#:error #f))
                    (let ((k (string-search s old 0)))
                      (cond ((< k 0) (out-error f "old_text is not in the buffer (it must match exactly, whitespace too)"))
                            ((>= (string-search s old (+ k 1)) 0)
                             (out-error f "old_text is in the buffer more than once: give more of the text around it"))
                            (else (product (#:frame f) (#:cmds (list (tell b (replace-at k (string-length old) new))))
                                           (#:text (string-append "Replaced, at " (place-words t k))) (#:error #f)))))))))))))))

"run_command: a command run by name, as M-x runs it: one on the buffer in
buffer `buffer` if given, else in the selected window's."
(hide (define* run-named (subr turn-eff ((actor frame) frame json) tool-out)
  (lambda (fr f input)
    (let ((name (json-ref-string input "name"))
          (where (json-ref-string input "buffer")))
      (cond ((>= (string-search name "kill-editor" 0) 0) (out-error f "That would end the editor: ask the user to do it"))
            (else
             (tagcase (command-named name)
               (#:none u (out-error f (string-append "No command " name)))
               (#:found a
                 (tagcase a
                   (#:on-frame g
                     (let* ((r (g fr f)) (f2 (extract r #:state)))
                       (product (#:frame f2) (#:cmds (extract r #:cmds))
                                (#:text (tagcase (extract f2 #:mini)
                                        (#:reading m (string-append "Run. It now reads in the minibuffer, \"" (extract m #:prompt)
                                                                  "\": the user is to answer it."))
                                        (else y "Run.")))
                                (#:error #f))))
                   (#:on-buffer c
                     (let ((target (if (string=? where "")
                                       (sum #:found (extract (selected-window f) #:buffer))
                                       (buffer-named f where))))
                       (tagcase target
                         (#:none u (out-error f (string-append "No buffer " where)))
                         (#:found b (product (#:frame f) (#:cmds (list (tell b (in-buffer fr c))))
                                           (#:text "Run.") (#:error #f)))))))))))))))

"Message for the frame: buffer `b`, of `file`, made, to be known by name
and shown in another window, the selected one staying selected."
(hide (define* file-made-elsewhere (subr pure ((actor frame) string string (actor buffer)) (msg frame))
  (lambda (fr name file b)
    (lambda ((f frame))
      (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (let* ((f2 (frame-of f windows selected
                           (append buffers (list (product (#:name name) (#:file file) (#:actor b))))
                           next-id echo prefix mini))
             (r (m-process::display-buffer fr f2 b)))
        (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append (attach-to-buffer b name file #f) cmds)))))))))

"open_file: a file visited in a buffer, shown in another window; or the
buffer that visits it, shown."
(hide (define* open-file (subr turn-eff ((actor frame) frame json) tool-out)
  (lambda (fr f input)
    (let-fields f ((buffers #:buffers)) (let ((file (json-ref-string input "path")))
      (tagcase (find-file-buffer buffers file)
        (#:found info (let-fields info ((name #:name) (actor #:actor)) (let ((r (m-process::display-buffer fr f actor)))
                      (let-fields r ((state #:state) (cmds #:cmds)) (product (#:frame state) (#:cmds cmds)
                               (#:text (string-append "It is buffer " name ", shown")) (#:error #f))))))
        (#:none u
          (let ((name (unique-name buffers (base-name file))))
            (product (#:frame f)
                     (#:cmds (list (lambda ()
                                   (let* ((got (file-text file))
                                          (b (spawn-actor name (new-buffer name file (extract got #:text)))))
                                     (tell! fr (file-made-elsewhere fr name file b))))))
                     (#:text (string-append "Visited in buffer " name ", shown (empty if the file does not exist)"))
                     (#:error #f))))))))))

"Tool `name` run in the frame's turn."
(hide (define* frame-tool (subr turn-eff ((actor frame) frame string json) tool-out)
  (lambda (fr f name input)
    (cond ((string=? name "editor_state") (out f (editor-state f)))
          ((string=? name "list_buffers") (out f (buffer-list f)))
          ((string=? name "read_buffer")
           (tagcase (buffer-named f (json-ref-string input "buffer"))
             (#:none u (out-error f (string-append "No buffer " (json-ref-string input "buffer"))))
             (#:found b (out f (numbered-lines (extract (actor-state b) #:text)
                                             (json-ref-int input "start_line" 1) (json-ref-int input "end_line" 0))))))
          ((string=? name "search_buffers") (search-buffers f input))
          ((string=? name "list_commands") (out f (list-commands input)))
          ((string=? name "edit_buffer") (edit-buffer f input))
          ((string=? name "run_command") (run-named fr f input))
          ((string=? name "open_file") (open-file fr f input))
          (else (out-error f (string-append "No tool " name)))))))

"read_file: lines of a file on disk, numbered."
(hide (define* read-file-tool (subr cmd-eff (json) (productof (#:text string) (#:error bool)))
  (lambda (input)
    (let* ((file (json-ref-string input "path"))
           (got (file-text file)))
      (let-fields got ((found #:found) (text #:text)) (if found
          (product (#:text (numbered-lines text (json-ref-int input "start_line" 1) (json-ref-int input "end_line" 0)))
                   (#:error #f))
          (product (#:text (string-append "No file " file)) (#:error #t))))))))

"list_directory: a directory's listing, as dired shows it."
(hide (define* list-directory-tool (subr cmd-eff (json) (productof (#:text string) (#:error bool)))
  (lambda (input)
    (let* ((path (json-ref-string input "path"))
           (dir (if (and (> (string-length path) 0) (char=? (string-ref path (- (string-length path) 1)) #\/))
                    path (string-append path "/"))))
      (tagcase (the (sumof (#:names (listof string @pf)) (#:failed io-error)) (list-dir dir))
        (#:names ns (product (#:text (listing-text dir)) (#:error #f)))
        (#:failed e (product (#:text (string-append "Cannot list " dir ": " (extract e #:detail))) (#:error #t))))))))

"Tool `name` run, on `input`; `k` given its result, once."
(hide (define* run-tool! (subr cmd-eff (string json claude-k) unit)
  (lambda (name input k)
    (let ((fr (extract (car (get chat)) #:frame))
          (once (lambda ((text string) (error bool)) (begin (set tool-waiting nil) (k text error)))))
      (begin
        (set tool-waiting (list once))
        (cond ((string=? name "read_file") (let ((r (read-file-tool input))) (let-fields r ((text #:text) (error #:error)) (once text error))))
              ((string=? name "list_directory") (let ((r (list-directory-tool input))) (let-fields r ((text #:text) (error #:error)) (once text error))))
              ((string=? name "eval_fx26")
               (m-eval::eval-text-reporting! fr (json-ref-string input "form")
                                     (lambda ((s string) (e bool)) (list (lambda () (once s e))))))
              (else
               (tell! fr (lambda ((f frame))
                           (let ((o (frame-tool fr f name input)))
                             (let-fields o ((frame #:frame) (cmds #:cmds) (text #:text) (error #:error)) (reply-with frame
                                         (append cmds
                                                 (list (lambda () (once text error))))))))))))))))

;;; ------------------------------------------------------------ turns

"The turn over: `note` said, the prompt, and the tokens used in the echo
area."
"What this question has cost, as *claude* says it after the answer."
(hide (define* cost-line (subr (maxeff (read @ed) spin) () string)
  (lambda ()
    (string-append "[" (dollars (get turn-cost)) " this question: " (int->string (get turn-requests)) " req, "
                   (token-words (get tokens-in)) " in (" (token-words (get tokens-cached)) " cached), "
                   (token-words (get tokens-out)) " out; " (dollars (get all-cost)) " in all]\n"))))

"The turn over: `note` said, what it cost, the prompt; the mode line
brought up to date."
(hide (define* turn-done! (subr cmd-eff (string) unit)
  (lambda (note)
    (begin
      (set busy #f)
      (say! (string-append note (cost-line) prompt))
      (update-mode!)
      (echo! "")))))

"The turn failed, for `why`: said, and the conversation as it was before
it."
(hide (define* turn-failed! (subr cmd-eff (string) unit)
  (lambda (why)
    (begin
      (set busy #f)
      (set history (get history-before))
      (say! (string-append "\n[" why " -- this question is forgotten]\n" (cost-line) prompt))
      (update-mode!)))))

(hide (define* message-of (subr pure (string json) json)
  (lambda (role content) (json-object (list (json-field "role" (json-str role)) (json-field "content" content))))))

"Whether a request to the model of entry `e` asks for fallbacks: unless
claude-models.json says not."
(hide (define* fallbacks? (subr spin ((sumof (#:none unit) (#:some json))) bool)
  (lambda (e)
    (tagcase e
      (#:some m (tagcase (json-ref m "fallbacks") (#:some v (tagcase v (#:bool b b) (else y #t))) (#:none u #t)))
      (#:none u #t)))))

"The request's body: the model, the system prompt and tools (from files
read now), and the conversation."
(hide (define* request-body (subr cmd-eff () (sumof (#:ok string) (#:bad string)))
  (lambda ()
    (tagcase (json-parse (file-string "claude-tools.json"))
      (#:bad why (sum #:bad (string-append "claude-tools.json: " why)))
      (#:ok tools
        (sum #:ok (json-write
                 (json-object
                  (append
                  (list (json-field "model" (json-str (get model)))
                        (json-field "max_tokens" (json-int 16000))
                        ;; The conversation's prefix cached, at its end.
                        (json-field "cache_control" (json-object (list (json-field "type" (json-str "ephemeral")))))
                        (json-field "output_config" (json-object (list (json-field "effort" (json-str (get effort))))))
                        (json-field "system" (json-str (file-string "claude-system.md")))
                        (json-field "tools" tools)
                        (json-field "messages" (json-array (the jsons (reverse (get history))))))
                  ;; A refusal answered by another model (heist-claude sends
                  ;; the beta header), unless the model has none to go to.
                  (if (fallbacks? (model-entry! (get model)))
                      (list (json-field "fallbacks" (json-str "default")))
                      nil))))))))))

"The conversation sent, ../bin/heist-claude started to post it."
(hide (define* send-request! (subr cmd-eff () unit)
  (lambda ()
    (tagcase (request-body)
      (#:bad why (turn-failed! why))
      (#:ok body
        (tagcase (process-start (list "../bin/heist-claude") "")
          (#:started id (begin (set request (list id)) (set answer "")
                        (process-write id body)
                        (process-close-input id)))
          (#:failed e (turn-failed! (string-append "Could not start ../bin/heist-claude: " (extract e #:detail))))))))))

"Question `text` asked: the turn begun."
(hide (define* ask! (subr cmd-eff (string) unit)
  (lambda (text)
    (begin
      (set busy #t) (set cancelled #f) (set rounds 0)
      (set tokens-in 0) (set tokens-cached 0) (set tokens-out 0) (set turn-cost 0) (set turn-requests 0)
      (set history-before (get history))
      (set history (cons (message-of "user" (json-str text)) (get history)))
      (echo! "Claude is thinking... (C-c C-k in *claude* gives up)")
      (update-mode!)
      (send-request!)))))

"Answer `j`'s usage counted: in this turn's and in all, its cost at the
prices of the model that gave it."
(hide (define* count-usage! (subr cmd-eff (json) unit)
  (lambda (j)
    (tagcase (json-ref j "usage")
      (#:some u (let* ((in (json-ref-int u "input_tokens" 0))
                     (read (json-ref-int u "cache_read_input_tokens" 0))
                     (written (json-ref-int u "cache_creation_input_tokens" 0))
                     (out (json-ref-int u "output_tokens" 0))
                     (by (json-ref-string j "model"))
                     (cost (tagcase (model-entry! (if (string=? by "") (get model) by))
                             (#:some e (priced e in read written out))
                             (#:none n (begin (set all-unpriced (+ 1 (get all-unpriced))) 0)))))
                (begin
                  (set tokens-in (+ (get tokens-in) (+ in (+ read written))))
                  (set tokens-cached (+ (get tokens-cached) read))
                  (set tokens-out (+ (get tokens-out) out))
                  (set turn-cost (+ (get turn-cost) cost))
                  (set turn-requests (+ 1 (get turn-requests)))
                  (set all-in (+ (get all-in) in))
                  (set all-read (+ (get all-read) read))
                  (set all-written (+ (get all-written) written))
                  (set all-out (+ (get all-out) out))
                  (set all-cost (+ (get all-cost) cost))
                  (set all-requests (+ 1 (get all-requests)))
                  (update-mode!))))
      (#:none u #u)))))

(hide (define* blocks-of (subr spin (json string) jsons)
  (lambda (content type)
    (loop go spin ((bs jsons (json-elements content))) jsons
      (cond ((null? bs) nil)
            ((string=? (json-ref-string (car bs) "type") type) (cons (car bs) (go (cdr bs))))
            (else (go (cdr bs))))))))

(hide (define* input-of (subr spin (json) json)
  (lambda (u) (tagcase (json-ref u "input") (#:some i i) (#:none n (json-object nil))))))

"What *claude* shows of an answer's content: its text, and a line for
each tool it asks for."
(hide (define* shown-text (subr spin (json) string)
  (lambda (content)
    (apply string-append
           (the strings
                (loop go spin ((bs jsons (json-elements content))) strings
                  (if (null? bs) nil
                      (let ((b (car bs)) (type (json-ref-string (car bs) "type")))
                        (cond ((string=? type "text") (cons (json-ref-string b "text") (cons "\n" (go (cdr bs)))))
                              ((string=? type "tool_use")
                               (cons (string-append "  [" (json-ref-string b "name") " "
                                                    (clipped (json-write (input-of b)) 160) "]\n")
                                     (go (cdr bs))))
                              (else (go (cdr bs))))))))))))

"The most of a tool's result sent back."
(hide (define result-limit int 100000))

(hide (define* tool-result (subr spin (string string bool) json)
  (lambda (id text error)
    (let ((t (if (> (string-length text) result-limit)
                 (string-append (substring text 0 result-limit) "\n(The rest, "
                                (int->string (- (string-length text) result-limit)) " characters, was cut: ask for less.)")
                 text)))
      (json-object (append (list (json-field "type" (json-str "tool_result"))
                                 (json-field "tool_use_id" (json-str id))
                                 (json-field "content" (json-str (if (string=? t "") "(nothing)" t))))
                           (if error (list (json-field "is_error" (json-bool #t))) nil)))))))

"Text `s` written by ../bin/heist-claude: the API's answer."
(hide (define* answered! (subr cmd-eff (string) unit)
  (lambda (text)
    (tagcase (json-parse text)
      (#:bad why (turn-failed! (string-append "The answer is not JSON (" why "): " (clipped text 300))))
      (#:ok j
        (if (string=? (json-ref-string j "type") "error")
            (turn-failed! (tagcase (json-ref j "error")
                            (#:some e (string-append "Error: " (json-ref-string e "type") ": " (json-ref-string e "message")))
                            (#:none u (string-append "Error: " (clipped text 300)))))
            (let* ((content (tagcase (json-ref j "content") (#:some c c) (#:none u (json-array nil))))
                   (stop (json-ref-string j "stop_reason"))
                   (uses (blocks-of content "tool_use")))
              (begin
                (count-usage! j)
                (set history (cons (message-of "assistant" content) (get history)))
                (say! (shown-text content))
                (cond ((and (pair? uses) (string=? stop "max_tokens"))
                       ;; A tool call cut off: its input is not whole.
                       (turn-failed! "The answer reached its length limit inside a tool call"))
                      ((pair? uses) (run-tools! uses nil))
                      ((string=? stop "refusal") (turn-done! "[Claude declined to go on.]\n"))
                      ((string=? stop "max_tokens") (turn-done! "[The answer reached its length limit.]\n"))
                      (else (turn-done! ""))))))))))

"The tools asked for, `uses`, run in turn, their results onto `results`;
then all sent back, in one message, and the next request made.")
(hide (define* run-tools! (subr cmd-eff (jsons jsons) unit)
  (lambda (uses results)
    (cond ((get cancelled) (turn-failed! "Given up"))
          ((null? uses)
           (begin
             (set history (cons (message-of "user" (json-array (the jsons (reverse results)))) (get history)))
             (set rounds (+ 1 (get rounds)))
             (if (>= (get rounds) max-rounds)
                 (turn-done! (string-append "[Stopped after " (int->string max-rounds) " requests: say `go on` to let it go on.]\n"))
                 (send-request!))))
          (else
           (let ((u (car uses)))
             (run-tool! (json-ref-string u "name") (input-of u)
                        (lambda ((text string) (error bool))
                          (begin
                            (say! (string-append (if error "    !! " "    -> ") (clipped text 100) "\n"))
                            (run-tools! (cdr uses) (cons (tool-result (json-ref-string u "id") text error) results))))))))))
)
"The server's answer, if it has come, acted on. Whether a request is still
out, for the main loop to look again soon."
(define* claude-poll! (subr cmd-eff () bool)
  (lambda ()
    (let ((r (get request)))
      (if (null? r) #f
          ;; The status first: output after the last `process-output` is
          ;; kept only for one taken after it.
          (let* ((status (process-status (car r)))
                 (text (string-append (get answer) (process-output (car r)))))
            (tagcase status
              (#:running u (begin (set answer text) #t))
              (else y (begin (set request nil) (set answer "") (answered! text) (pair? (get request))))))))))

(define* claude-awaited? (subr cmd-eff () bool) (lambda () (pair? (get request))))

"A turn failed (main.fx's failure handler): if a tool waits on it, the
failure is the tool's result."
(define* claude-turn-failed! (subr cmd-eff (string string) unit)
  (lambda (who why)
    (let ((w (get tool-waiting)))
      (unless (null? w) ((car w) (string-append "Its turn failed (" who "): " why) #t)))))

"The request out stopped (the editor ends)."
(define* claude-stop! (subr cmd-eff () unit)
  (lambda ()
    (let ((r (get request)))
      (unless (null? r) (process-signal (car r) 15) (m-process::abandon-process! (car r)) (set request nil)))))

;;; ------------------------------------------------------------ commands

(hide (define* intro (subr (read @ed) () string)
  (lambda ()
    (string-append "Claude, through Anthropic's API (" (get model) ", effort " (get effort) ").\n"
                   "Type after the last > and press RET. It can see and act in the editor.\n"
                   "C-c C-k gives up a request; C-c m changes the model, C-c e the effort;\n"
                   "M-x claude-reset forgets the conversation. The mode line says what it costs.\n"
                   prompt))))

"Whether a window shows `b`; its number if so."
(hide (define* window-showing (subr spin (windows (actor buffer)) int)
  (lambda (ws b)
    (cond ((null? ws) -1)
          ((same-actor? (extract (car ws) #:buffer) b) (extract (car ws) #:id))
          (else (window-showing (cdr ws) b))))))

"*claude* shown and selected: its window, if one shows it, else another;
made first if it is not."
(hide (define* to-chat (subr turn-eff ((actor frame) frame) (reply frame))
  (lambda (fr f)
    (let-fields f ((windows #:windows) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini) (selected #:selected)) (tagcase (find-buffer buffers "*claude*")
      (#:found info
        (let-fields info ((actor #:actor)) (let ((w (window-showing windows actor)))
          (if (>= w 0)
              (draw (frame-of f windows w buffers next-id echo
                              prefix mini))
              (show-other-window fr f actor)))))
      (#:none u
        (let* ((text (intro))
               (b (spawn-actor "*claude*" (with-point (new-buffer "*claude*" "" (string->rope text)) (string-length text))))
               (f2 (frame-of f windows selected
                             (append buffers (list (product (#:name "*claude*") (#:file "") (#:actor b))))
                             next-id echo prefix mini))
               (r (show-other-window fr f2 b)))
          (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                      (cons (lambda () (begin (set chat (list (product (#:frame fr) (#:buffer b))))
                                         (set out-at (string-length text))
                                         (update-mode!)))
                            cmds))))))))))

"M-x claude: *claude* shown, and selected."
(define-frame-command (claude) (fr f) (to-chat fr f))

"RET in *claude*: the text after the conversation sent."
(define-buffer-command (claude-send) (b)
  (let* ((t (extract b #:text))
         (n (rope-length t))
         (line (rope-substring t (min (get out-at) n) n)))
    (cond ((get busy) (say b "Claude is busy: C-c C-k gives up the request"))
          ((null? (words-of line)) (say b "Nothing to send"))
          (else (product (#:buffer (unmodified (with-text b (rope-insert t n "\n") (+ n 1))))
                         (#:cmds (list (lambda () (begin (set out-at (+ n 1)) (ask! line)))))
                         (#:message ""))))))

"M-x claude-ask: a question read in the minibuffer, put in *claude* as if
typed there, and sent."
(define-frame-command (claude-ask) (fr f)
  (if (get busy)
      (draw (with-echo f "Claude is busy: C-c C-k in *claude* gives up the request"))
      (read-string f "Ask Claude: " ""
                   (lambda ((fr (actor frame)) (f frame) (q string))
                     (let ((r (to-chat fr f)))
                       (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                                   (append cmds
                                           (list (lambda () (begin (say! (string-append q "\n")) (ask! q))))))))))))

"C-c C-k in *claude*: the request out given up, or the tools running
stopped after this one."
(define-frame-command (claude-cancel) (fr f)
  (let ((r (draw f)))
    (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                (append cmds
                        (list (lambda ()
                                (let ((q (get request)) (w (get tool-waiting)))
                                  (cond ((pair? q)
                                         (begin (process-signal (car q) 15) (m-process::abandon-process! (car q)) (set request nil)
                                                (turn-failed! "Given up")))
                                        ((get busy)
                                         (begin (set cancelled #t)
                                                (unless (null? w) ((car w) "Given up by the user" #t))))
                                        (else (echo! "No request to give up")))))))))))

"M-x claude-reset: the conversation forgotten."
(define-frame-command (claude-reset) (fr f)
  (if (get busy)
      (draw (with-echo f "Claude is busy: C-c C-k in *claude* gives up the request"))
      (reply-with f (list (lambda () (begin (set history nil) (say! (string-append "\n[The conversation is forgotten.]\n" prompt))))))))

"M-x claude-effort: how hard Claude thinks, read."
(define-frame-command (claude-effort) (fr f)
  (read-string f "Effort (low, medium, high, xhigh, max): " (get effort)
               (lambda ((fr (actor frame)) (f frame) (s string))
                 (reply-with f (list (lambda () (begin (set effort s) (update-mode!) (tell! fr (echo (string-append "Claude's effort: " s))))))))))

"M-x claude-model, C-c m in *claude*: the model asked, read, its name
completed from claude-models.json's. A conversation may change model
between questions: the next request reads nothing from the cache (it is a
model's own), and the new model drops the earlier one's thinking unless
it can read it."
(define-frame-command (claude-model) (fr f)
  (read-completing f "Model: " (get model) (sum #:names (get known-models))
                   (lambda ((fr (actor frame)) (f frame) (s string))
                     (reply-with f (list (lambda () (begin (set model s) (update-mode!)
                                                      (tell! fr (echo (string-append "Claude's model: " (model-words! s)))))))))))

;; Its long lines wrapped: an answer's paragraph is one line.
(set-wrap! "*claude*" #t)
(define-command! "claude" (sum #:on-frame (claude)))
(define-command! "claude-ask" (sum #:on-frame (claude-ask)))
(define-command! "claude-send" (sum #:on-buffer (claude-send)))
(define-command! "claude-cancel" (sum #:on-frame (claude-cancel)))
(define-command! "claude-reset" (sum #:on-frame (claude-reset)))
(define-command! "claude-effort" (sum #:on-frame (claude-effort)))
(define-command! "claude-model" (sum #:on-frame (claude-model)))
(define-buffer-key! "*claude*" "RET" "claude-send")
(define-buffer-key! "*claude*" "C-c C-k" "claude-cancel")
(define-buffer-key! "*claude*" "C-c m" "claude-model")
(define-buffer-key! "*claude*" "C-c e" "claude-effort")
(define-doc! "claude" "*claude* shown and selected: a conversation with Claude, through Anthropic's API, which can see and act in the editor.")
(define-doc! "claude-ask" "A question read in the minibuffer and sent to Claude, in *claude*.")
(define-doc! "claude-send" "In *claude*: the text after the last prompt sent to Claude.")
(define-doc! "claude-cancel" "In *claude*: the request out to Claude given up, and the question forgotten.")
(define-doc! "claude-reset" "Claude's conversation forgotten.")
(define-doc! "claude-effort" "How hard Claude thinks (low, medium, high, xhigh, max), read.")
(define-doc! "claude-model" "Which Claude model is asked, read.")
