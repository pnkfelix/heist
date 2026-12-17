;;; frame.fx: the frame -- windows, the echo area and minibuffer, keys and
;;; the commands they name (cahoots' `(yank actor frame)` and
;;; `(yank actor frame-base)`, c337e2a).
;;;
;;; A key goes to the frame, which looks it up: a command on the buffer is
;;; sent to the selected window's buffer, as code run in a turn there; a
;;; command on the frame (windows, files, buffers) runs in the frame's own
;;; turn. Each window has a view; each view reports what it shows, and the
;;; frame puts the windows and the echo area together into a screen, which
;;; the painter, an actor of the display class, writes once per burst.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)))
(hide (import m-lower m-base m-buffer m-keymap))
(hide (import m-keymap paredit-on prefixes binding-name define-key!))
(hide (import m-base trace-recording? trace-replaying? trace-note!))
(hide (import m-base spawn-actor tell tell-latest tell! actor-state same
 reply-with empty-rope string->rope rope->string rope-length rope-insert
 rope-delete rope-ref rope-substring rope-line-start rope-line-end rope-line-of
 key->string keys->string key=? meta-key make-row face-row
 blank-row make-screen with-images base-name directory-of
 (type actor msg reply cmd cmds rope key keys rows screen strings image-places)
 (effect turn-eff cmd-eff)))
(hide (import m-buffer make-window-view set-wrap! wraps? attach-to-buffer new-buffer buffer-of with-point done self-insert delete-backward
 delete-forward move-by line-start line-end buffer-start buffer-end move-lines
 move-word kill-word open-line set-mark
 exchange-point-and-mark kill-region copy-region kill-line yank yank-pop undo
 keyboard-quit fail-on-purpose isearch-begin isearch-key-in isearch-exit
 show-uses next-mark subscribe unsubscribe notify marked-saved point-set settle-literals literals-raw literal-policy
 (type view-handle reporter definitions buffer command search-key search-report)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-records (load-module "../kit/records.fx"))
      (import-with-syntax kit-records (only define-updater)))
(define-updater frame-but (height width windows selected buffers next-id echo prefix mini painter))
(define-updater isearch-but (prompt esc))
(define-updater minibuffer-but (prompt text point then complete hint))
(define-updater window-but (id buffer view height rows mode cursor-row cursor-column images))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member?))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-prefix?))

(define-type window
  (productof (#:id int) (#:buffer (actor buffer)) (#:view view-handle) (#:height int)
             (#:rows rows) (#:mode string) (#:cursor-row int) (#:cursor-column int)
             (#:images image-places)))                  ; the images in its text, by rows and columns of the window
(define-type windows (listof window acyclic))
(define-type buffer-info (productof (#:name string) (#:file string) (#:actor (actor buffer))))
(define-type buffer-infos (listof buffer-info acyclic))
"What TAB completes the minibuffer's text from: nothing, the names of
files, or names given."
(define-type completion (sumof (#:nothing unit) (#:files unit) (#:names (listof string acyclic))))
"The minibuffer while it reads: its prompt, the text so far and point in
it, and what to do with the text when RET is typed; what TAB completes
from, and what the last TAB said (shown after the text)."
(define-type minibuffer
  (productof (#:prompt string) (#:text string) (#:point int) (#:then frame-action-of-string)
             (#:complete completion) (#:hint string)))
"An incremental search: its prompt, as the buffer searching last said it,
and whether an ESC was typed, to make the next key a Meta one."
(define-type isearch (productof (#:prompt string) (#:esc bool)))
"What the bottom line is doing: showing the echo area, reading in the
minibuffer, or searching."
(define-type mini-state (sumof (#:none unit) (#:reading minibuffer) (#:searching isearch)))
(define-type frame
  (productof (#:height int) (#:width int) (#:windows windows) (#:selected int) (#:buffers buffer-infos)
             (#:next-id int) (#:echo string) (#:prefix keys)
             (#:mini mini-state)
             (#:painter (actor screen))))
"A command on the frame: run in the frame's turn, given the frame actor."
(define-type frame-action (subr turn-eff ((actor frame) frame) (reply frame)))
(define-type frame-action-of-string (subr turn-eff ((actor frame) frame string) (reply frame)))
"`(define-frame-command (name (x T) ...) (fr f) body)`: `name`, a command
on the frame of arguments `x ...`, which runs `body` with `fr` the frame
actor and `f` the frame."
(define-syntax define-frame-command
  (macro (letrec-shape ((pair (p (fr @ bvar f @ bvar) (export fr f))))
           (_ (name @ bvar (x @ bvar desc) ...) ps @ pair body @ expr))
         (defn name)
    (bind name (x ...) ps in body))
  (syntax-rules
    ((_ (name (x t) ...) (fr f) body)
     (define* name (subr pure (t ...) frame-action)
       (lambda (x ...) (lambda ((fr (actor frame)) (f frame)) body))))))
"`(frame-lambda (fr f) body)`: a `frame-action`, `body` run with `fr` the
frame actor and `f` the frame."
(define-syntax frame-lambda
  (macro (letrec-shape ((pair (p (fr @ bvar f @ bvar) (export fr f)))) (_ ps @ pair body @ expr)) expr
    (bind ps in body))
  (syntax-rules ((_ (fr f) body) (lambda ((fr (actor frame)) (f frame)) body))))
"What a command name is bound to: a command on the selected window's
buffer, or one on the frame."
(define-type action (sumof (#:on-buffer command) (#:on-frame frame-action)))

"Set while the editor runs; C-x C-c clears it."
(define running (ref bool @ed) (new #t))
"The directory the editor was started in, with its last `/` (main.fx sets
it, from `$HEIST_CWD`, bin/heist-edit's); \"\": not known. A buffer of no
file is in it: a name typed there is a name in it."
(define start-directory (ref string @ed) (new ""))

;;; ------------------------------------------------------------ the frame's fields

"Whether two buffer actors are one: their states are one cell."
(define* same-actor? (subr pure ((actor buffer) (actor buffer)) bool)
  (lambda (a b) (eq? (extract a #:state) (extract b #:state))))


(define* frame-of
  (subr pure (frame windows int buffer-infos int string keys mini-state) frame)
  (lambda (f ws sel bufs next echo prefix mini)
    (frame-but f (windows ws) (selected sel)
                 (buffers bufs) (next-id next) (echo echo) (prefix prefix) (mini mini))))

(define* with-echo (subr pure (frame string) frame)
  (lambda (f m)
    (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (prefix #:prefix) (mini #:mini)) (frame-of f windows selected buffers next-id
              m prefix mini))))

(define* with-prefix (subr pure (frame keys) frame)
  (lambda (f ks)
    (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (mini #:mini)) (frame-of f windows selected buffers next-id
              echo ks mini))))

(hide (define* with-mini (subr pure (frame mini-state) frame)
  (lambda (f m)
    (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix)) (frame-of f windows selected buffers next-id
              echo prefix m)))))

(define no-mini mini-state (sum #:none #u))

(hide (define* window-of (subr pure (window (actor buffer) view-handle int int) window)
  (lambda (w b v id h)
    (window-but w (id id) (buffer b) (view v) (height h)))))

(define* selected-window (subr spin (frame) window)
  (lambda (f)
    (let-fields f ((selected #:selected) (f-windows #:windows)) (loop go spin ((ws windows f-windows)) window
      (cond ((null? (cdr ws)) (car ws))
            ((= (extract (car ws) #:id) selected) (car ws))
            (else (go (cdr ws))))))))

;;; ------------------------------------------------------------ drawing

"What the user does, as a front end says it: a key; the mouse pressed at
one cell (row, column) and let go at another; the screen's new size. Or
that nothing came in the time given, or that a process has news first."
(define-type input
  (sumof (#:key key)
         (#:mouse (productof (#:row int) (#:column int) (#:to-row int) (#:to-column int)))
         (#:resize (productof (#:rows int) (#:columns int)))
         (#:news unit)
         (#:none unit)))

"What a front end's procedures may do: a command's, and a terminal's or a
server's waits."
(define-effect front-end-eff (maxeff cmd-eff (io stdin) (io clock) (io stderr)))

"A front end: where the editor's screen is shown and its input comes from
(terminal.fx: a terminal; web.fx: a page in a browser). main.fx is written
against this alone.
  start    made ready to show and to read; #f if it could not be
  stop     put back as it was
  size     the screen's rows and columns now
  next     the next input, waited for up to so many milliseconds (0: only
           what is already there)
  paint    the screen changed from the one shown last to a new one
  settled  told that the editor has no more to do for now (for what
           drives it: a test)"
(define-type front-end
  (productof (#:start (subr front-end-eff () bool))
             (#:stop (subr front-end-eff () unit))
             (#:size (subr front-end-eff () (productof (#:rows int) (#:columns int))))
             (#:next (subr front-end-eff (int) input))
             (#:paint (subr cmd-eff (screen screen) unit))
             (#:settled (subr front-end-eff () unit))))

"How the painter shows a screen: the front end's `paint`, once main.fx has
set it (none or one; with none, nothing is shown)."
(hide (define painter-output (ref (listof (subr cmd-eff (screen screen) unit) acyclic) @ed) (new nil)))
(define* set-painter! (subr (maxeff (read @ed) (write @ed)) ((subr cmd-eff (screen screen) unit)) unit)
  (lambda (h) (set painter-output (list h))))

"The painter: the screen shown last; told a new one, it has the front end
show what changed."
(hide (define* paint (subr (maxeff (read @ed) (read @globals)) (screen) (msg screen))
  (lambda (new)
    (lambda ((old screen))
      (let ((outs (get painter-output)))
        (reply-with new (if (null? outs) nil (list (lambda () ((car outs) old new))))))))))

"`n` rows of `rs`, cut, or padded with blank ones."
(hide (define* fit-rows (subr spin (int int rows) rows)
  (lambda (n w rs)
    (cond ((<= n 0) nil)
          ((null? rs) (cons (blank-row w) (fit-rows (- n 1) w nil)))
          (else (cons (car rs) (fit-rows (- n 1) w (cdr rs))))))))

"*Messages*: once main has made it, a list of it alone."
(define messages-buffer (ref (listof (actor buffer) acyclic) @ed) (new nil))
"The message last put in *Messages*, while the echo area still shows it."
(hide (define echo-logged (ref string @ed) (new "")))
"What eldoc (eldoc.fx) said last: shown, but not a message to keep."
(define eldoc-said (ref string @ed) (new ""))

"`last`, a line of *Messages*, as `m` repeated: 1 if it is `m`, n if it is
`m [n times]`, else 0."
(hide (define* times-said (subr spin (string string) int)
  (lambda (last m)
    (let ((n (string-length last)) (k (string-length m)))
      (cond ((string=? last m) 1)
            ((and (> n (+ k 9)) (string=? (substring last 0 (+ k 2)) (string-append m " ["))
                  (string=? (substring last (- n 7) n) " times]"))
             (parse-nat (substring last (+ k 2) (- n 7)) 10))
            (else 0))))))

"Message for *Messages*: `m` added as its last line, or, if that line is
`m` already, counted again (`m [2 times]`), as Emacs's are. Point, at
the end, stays at the end; the buffer is never modified, nor undone."
(hide (define* log-message (subr pure (string) (msg buffer))
  (lambda (m)
    (lambda ((b buffer))
      (let-fields b ((text #:text) (point #:point) (mark #:mark) (revision #:revision) (subscribers #:subscribers)) (let* ((t text)
             (n (rope-length t))
             (from (if (= n 0) 0 (rope-line-start t (rope-line-of t (- n 1)))))
             (k (if (= n 0) 0 (times-said (rope-substring t from (- n 1)) m)))
             (t2 (if (> k 0)
                     (rope-insert (rope-delete t from n) from
                                  (string-append m " [" (int->string (+ k 1)) " times]\n"))
                     (rope-insert t n (string-append m "\n"))))
             (p point)
             (b2 (buffer-of b t2 (if (>= p (if (> k 0) from n)) (rope-length t2) p) mark
                            (+ 1 revision) #f nil subscribers)))
        (reply-with b2 (notify b2))))))))

"A command: the echo area's `m` kept in *Messages* -- unless it is empty,
or a prefix's keys (`prefixed`), or eldoc's, or kept already."
(hide (define* log-echo (subr pure (string bool) cmd)
  (lambda (m prefixed)
    (lambda ()
      (cond ((string=? m "") (set echo-logged ""))
            ((or prefixed (string=? m (get echo-logged)) (string=? m (get eldoc-said))) #u)
            (else (begin (set echo-logged m)
                    (let ((bs (get messages-buffer))) (if (pair? bs) (tell! (car bs) (log-message m)) #u)))))))))

"The frame's screen: each window's rows and mode line, then the echo area
or minibuffer; and the command that has the painter show it."
(define* draw (subr turn-eff (frame) (reply frame))
  (lambda (f)
    (let-fields f ((painter #:painter) (echo #:echo) (prefix #:prefix) (width #:width) (selected #:selected) (f-windows #:windows) (height #:height) (mini #:mini)) (let* ((w width)
           (sel selected)
           (body (letrec ((go (subr turn-eff (windows int) (productof (#:rows rows) (#:row int) (#:column int)))
                            ;; The rows from window list `ws` on, starting at screen row `r`; and
                            ;; the selected window's cursor.
                            (lambda (ws r)
                              (if (null? ws)
                                  (product (#:rows nil) (#:row 0) (#:column 0))
                                  (let* ((win (car ws))
                                         (h (extract win #:height))
                                         (rest (go (cdr ws) (+ r h)))
                                         (mine (append (fit-rows (- h 1) w (extract win #:rows))
                                                       (list (face-row w (extract win #:mode)
                                                                       (if (= (extract win #:id) sel)
                                                                           'mode-line 'mode-line-inactive)))))
                                         (here (= (extract win #:id) sel)))
                                    (let-fields win ((cursor-row #:cursor-row) (cursor-column #:cursor-column)) (let-fields rest ((rows #:rows) (row #:row) (column #:column)) (product (#:rows (append mine rows))
                                             (#:row (if here (+ r cursor-row) row))
                                             (#:column (if here cursor-column column))))))))))
                   (go f-windows 0)))
           (last-row (- height 1))
           (bottom (tagcase mini
                     (#:reading m (let-fields m ((m-prompt #:prompt) (text #:text) (hint #:hint) (point #:point)) (let* ((all (string-append m-prompt text hint))
                                       (column (+ (string-length m-prompt) point))
                                       ;; Its start left off, if point would be past the right edge.
                                       (skip (max 0 (- column (- w 2)))))
                                  (product (#:text (substring all skip (string-length all))) (#:column (- column skip))))))
                     (#:searching i (product (#:text (extract i #:prompt)) (#:column -1)))
                     (#:none u (product (#:text echo) (#:column -1)))))
           ;; A window of an image file's buffer shows the image over its rows; another, the image literals in its text.
           (images (letrec ((go (subr turn-eff (windows int) image-places)
                              (lambda (ws r)
                                (if (null? ws) nil
                                    (let* ((win (car ws))
                                           (h (extract win #:height))
                                           (st (actor-state (extract win #:buffer))))
                                      (if (and (string=? (extract st #:kind) "<image>") (> h 1))
                                          (cons (product (#:file (extract st #:file)) (#:data "") (#:row r) (#:column 0) (#:rows (- h 1)) (#:columns w))
                                                (go (cdr ws) (+ r h)))
                                          ;; The image literals in its text, where its view shows them, cut to the window.
                                          (append (letrec ((at (subr spin (image-places) image-places)
                                                             (lambda (is)
                                                               (cond ((null? is) nil)
                                                                     ((or (>= (extract (car is) #:row) (- h 1)) (>= (extract (car is) #:column) w)) (at (cdr is)))
                                                                     (else
                                                                      (let ((i (car is)))
                                                                        (cons (product (#:file (extract i #:file)) (#:data (extract i #:data))
                                                                                       (#:row (+ r (extract i #:row))) (#:column (extract i #:column))
                                                                                       (#:rows (min (extract i #:rows) (- (- h 1) (extract i #:row))))
                                                                                       (#:columns (min (extract i #:columns) (- w (extract i #:column)))))
                                                                              (at (cdr is)))))))))
                                                    (at (extract win #:images)))
                                                  (go (cdr ws) (+ r h)))))))))
                     (go f-windows 0)))
           (s (with-images
               (make-screen height w
                            (append (extract body #:rows) (list (make-row w (extract bottom #:text) nil)))
                            (if (>= (extract bottom #:column) 0) last-row (extract body #:row))
                            (if (>= (extract bottom #:column) 0) (min (- w 1) (extract bottom #:column))
                                (extract body #:column)))
               images)))
      (reply-with f (list (tell-latest painter "paint" (paint s))
                          (log-echo echo (pair? prefix))))))))

;;; ------------------------------------------------------------ running commands

"Message for the frame: `m` in the echo area."
(define* echo (subr pure (string) (msg frame))
  (lambda (m)
    (lambda ((f frame))
      (let ((r (draw (with-echo f m))))
        ;; A trace's note of it (trace.fx), if it says anything.
        (if (and (not (string=? m "")) (or (trace-recording?) (trace-replaying?)))
            (reply-with (extract r #:state) (cons (lambda () (trace-note! "echo" m)) (extract r #:cmds)))
            r)))))

"A command for the buffer: run, its subscribers sent a snapshot, and its
message sent to the frame's echo area. In an image's buffer, a command
that would change the text does nothing."
(define* in-buffer (subr pure ((actor frame) command) (msg buffer))
  (lambda (fr c)
    (lambda ((b buffer))
      (let* ((o (c b))
             ;; A tagged literal is one thing: point not left inside one, none left in part (buffer.fx).
             (b2 (settle-literals b (extract o #:buffer)))
             (m (extract o #:message)))
        ;; An image's buffer has no text to change: what would is not done.
        (if (and (string=? (extract b #:kind) "<image>") (not (= (extract b2 #:revision) (extract b #:revision))))
            (reply-with b (list (tell fr (echo "An image is shown, not edited"))))
            (reply-with b2 (append (extract o #:cmds)
                                   (append (notify b2)
                                           (if (string=? m "") nil (list (tell fr (echo m))))))))))))

(hide (define* run-action (subr turn-eff ((actor frame) frame action) (reply frame))
  (lambda (fr f a)
    (tagcase a
      (#:on-buffer c (reply-with f (list (tell (extract (selected-window f) #:buffer) (in-buffer fr c)))))
      (#:on-frame g (g fr f))))))

;;; ------------------------------------------------------------ windows

"The windows' heights, the text area shared as evenly as can be, each
height counting its mode line; and each view told its new size."
(hide (define* relayout (subr turn-eff (frame windows) (productof (#:windows windows) (#:cmds cmds)))
  (lambda (f ws)
    (let-fields f ((width #:width) (height #:height)) (let* ((n (length ws))
           (total (- height 1))
           (each (quotient total (max 1 n)))
           (extra (- total (* each (max 1 n)))))
      (loop go turn-eff ((ws windows ws) (i int 0)) (productof (#:windows windows) (#:cmds cmds))
        (if (null? ws)
            (product (#:windows nil) (#:cmds nil))
            (let* ((win (car ws))
                   (h (if (= i 0) (+ each extra) each))
                   (rest (go (cdr ws) (+ i 1))))
              (let-fields rest ((windows #:windows) (cmds #:cmds)) (let-fields win ((buffer #:buffer) (view #:view) (id #:id)) (product (#:windows (cons (window-of win buffer view id h)
                                      windows))
                       (#:cmds (cons ((extract view #:resize) (- h 1) width)
                                   cmds)))))))))))))

"Message for the frame: window `id`'s view shows `rs`."
(hide (define* window-shows (subr pure (int rows string int int image-places) (msg frame))
  (lambda (id rs mode cr cc is)
    (lambda ((f frame))
      (let-fields f ((f-windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (if (loop has spin ((ws windows f-windows)) bool
            (and (pair? ws) (or (= (extract (car ws) #:id) id) (has (cdr ws)))))
          (draw (frame-of f
                          (loop go spin ((ws windows f-windows)) windows
                            (cond ((null? ws) nil)
                                  ((= (extract (car ws) #:id) id)
                                   (let ((w (car ws)))
                                     (cons (window-but w (id id) (rows rs) (mode mode)
                                                         (cursor-row cr) (cursor-column cc) (images is))
                                           (cdr ws))))
                                  (else (cons (car ws) (go (cdr ws))))))
                          selected buffers next-id
                          echo prefix mini))
          ;; A view replaced since: what it shows is no window's.
          (same f)))))))

"What a view of window `id` reports to: the frame, told what it shows."
(hide (define* reporter-for (subr pure ((actor frame)) reporter)
  (lambda (fr)
    (lambda ((id int) (rs rows) (mode string) (cr int) (cc int) (is image-places))
      (tell fr (window-shows id rs mode cr cc is))))))

"A new window of buffer `b`, number `id`, `h` rows high; and the commands
that make its view display-class, and subscribe it to the buffer."
(define* new-window (subr turn-eff ((actor frame) frame (actor buffer) int int) (productof (#:window window) (#:cmds cmds)))
  (lambda (fr f b id h)
    (let ((v (make-window-view id (reporter-for fr) (- h 1) (extract f #:width))))
      (let-fields v ((start #:start) (watch #:watch)) (product (#:window (product (#:id id) (#:buffer b) (#:view v) (#:height h) (#:rows nil) (#:mode "")
                                (#:cursor-row 0) (#:cursor-column 0) (#:images nil)))
               (#:cmds (append start (list (tell b (subscribe id watch))))))))))

"The selected window made to show buffer `b`: a new view, and the old one
unsubscribed."
(define* show-buffer (subr turn-eff ((actor frame) frame (actor buffer)) (reply frame))
  (lambda (fr f b)
    (let-fields f ((buffers #:buffers) (echo #:echo) (prefix #:prefix) (mini #:mini) (next-id #:next-id) (f-windows #:windows)) (let* ((old (selected-window f))
           (id next-id)
           (made (new-window fr f b id (extract old #:height)))
           (ws (loop go spin ((ws windows f-windows)) windows
                 (cond ((null? ws) nil)
                       ((= (extract (car ws) #:id) (extract old #:id)) (cons (extract made #:window) (cdr ws)))
                       (else (cons (car ws) (go (cdr ws))))))))
      (let-fields old ((buffer #:buffer) (old-id #:id)) (reply-with (frame-of f ws id buffers (+ id 1) echo prefix mini)
                  (cons (tell buffer (unsubscribe old-id)) (extract made #:cmds))))))))

;;; ------------------------------------------------------------ frame commands

"The selected window split, the new window below showing buffer `b`,
the selected one staying selected."
(define* split-showing (subr turn-eff ((actor frame) frame (actor buffer)) (reply frame))
  (lambda (fr f b)
    (let-fields f ((selected #:selected) (buffers #:buffers) (echo #:echo) (prefix #:prefix) (mini #:mini) (next-id #:next-id) (f-windows #:windows)) (let ((old (selected-window f)))
        (let-fields old ((height #:height) (old-id #:id)) (if (< (quotient height 2) 2)
            (draw (with-echo f "Window too small for splitting"))
            (let* ((id next-id)
                   (made (new-window fr f b id (quotient height 2)))
                   (ws (loop go spin ((ws windows f-windows)) windows
                         (cond ((null? ws) nil)
                               ((= (extract (car ws) #:id) old-id)
                                (cons (car ws) (cons (extract made #:window) (cdr ws))))
                               (else (cons (car ws) (go (cdr ws)))))))
                   (laid (relayout f ws)))
              (let-fields laid ((windows #:windows) (cmds #:cmds)) (reply-with (frame-of f windows selected buffers (+ id 1)
                                    echo prefix mini)
                          (append (extract made #:cmds) cmds))))))))))

(hide (define-frame-command (split-window) (fr f)
  (split-showing fr f (extract (selected-window f) #:buffer))))

(define-frame-command (other-window) (fr f)
  (let-fields f ((buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini) (selected #:selected) (f-windows #:windows)) (let ((ws f-windows))
    (letrec ((after (subr spin (windows) int)
               (lambda (l)
                 (cond ((null? l) (extract (car ws) #:id))
                       ((= (extract (car l) #:id) selected)
                        (if (null? (cdr l)) (extract (car ws) #:id) (extract (car (cdr l)) #:id)))
                       (else (after (cdr l)))))))
      (draw (frame-of f ws (after ws) buffers next-id
                      echo prefix mini))))))

"M-x toggle-literals: tagged literals (`#Ltag\"text\"`: an image's, shown as
the picture) made plain text in every buffer, to be edited by hand; or
back. Each window laid out again."
(define-frame-command (toggle-literals) (fr f)
  (let ((r (draw (with-echo f (if (get literals-raw) "Literals shown as what they are" "Literals shown as text")))))
    (reply-with (extract r #:state)
                (cons (lambda () (set literals-raw (not (get literals-raw))))
                      (append (loop go spin ((ws windows (extract f #:windows))) cmds
                                (if (null? ws) nil
                                    (cons (tell (extract (car ws) #:buffer) (lambda ((b buffer)) (reply-with b (notify b))))
                                          (go (cdr ws)))))
                              (extract r #:cmds))))))

"M-x literals-as-images, literals-in-frames, literals-cleaned,
literals-direct: how a page shows SVG and HTML literals from now on
(`literal-policy`, buffer.fx)."
(define-frame-command (literals-as-images) (fr f)
  (let ((r (draw (with-echo f "Literals as images: no script runs"))))
    (reply-with (extract r #:state) (cons (lambda () (set literal-policy 0)) (extract r #:cmds)))))
(define-frame-command (literals-in-frames) (fr f)
  (let ((r (draw (with-echo f "Literals in frames: scripts run, kept from the editor"))))
    (reply-with (extract r #:state) (cons (lambda () (set literal-policy 1)) (extract r #:cmds)))))
(define-frame-command (literals-cleaned) (fr f)
  (let ((r (draw (with-echo f "Literals in the page, cleaned: scripts taken out"))))
    (reply-with (extract r #:state) (cons (lambda () (set literal-policy 2)) (extract r #:cmds)))))
(define-frame-command (literals-direct) (fr f)
  (let ((r (draw (with-echo f "Literals in the page as they are: THEIR SCRIPTS CAN DRIVE THE EDITOR"))))
    (reply-with (extract r #:state) (cons (lambda () (set literal-policy 3)) (extract r #:cmds)))))

(define-frame-command (delete-other-windows) (fr f)
  (let-fields f ((buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini) (f-windows #:windows)) (let* ((keep (selected-window f))
         (gone (loop go turn-eff ((ws windows f-windows)) cmds
                 (cond ((null? ws) nil)
                       ((= (extract (car ws) #:id) (extract keep #:id)) (go (cdr ws)))
                       (else (cons (tell (extract (car ws) #:buffer) (unsubscribe (extract (car ws) #:id)))
                                   (go (cdr ws)))))))
         (laid (relayout f (list keep))))
    (let-fields laid ((windows #:windows) (cmds #:cmds)) (reply-with (frame-of f windows (extract keep #:id) buffers next-id
                          echo prefix mini)
                (append gone cmds))))))

(define-frame-command (delete-window) (fr f)
  (let-fields f ((f-windows #:windows) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (if (null? (cdr f-windows))
      (draw (with-echo f "Attempt to delete minibuffer or sole ordinary window"))
      (let* ((gone (selected-window f))
             (ws (loop go spin ((ws windows f-windows)) windows
                   (cond ((null? ws) nil)
                         ((= (extract (car ws) #:id) (extract gone #:id)) (go (cdr ws)))
                         (else (cons (car ws) (go (cdr ws)))))))
             (laid (relayout f ws)))
        (let-fields gone ((buffer #:buffer) (id #:id)) (let-fields laid ((windows #:windows) (cmds #:cmds)) (reply-with (frame-of f windows (extract (car ws) #:id) buffers
                              next-id echo prefix mini)
                    (cons (tell buffer (unsubscribe id)) cmds))))))))

"Two replies, one after the other: `then` of the first's frame."
(define* and-then (subr turn-eff ((actor frame) (reply frame) frame-action) (reply frame))
  (lambda (fr r then)
    (let-fields r ((r-cmds #:cmds) (r-state #:state)) (let ((r2 (then fr r-state)))
      (let-fields r2 ((state #:state) (cmds #:cmds)) (reply-with state (append r-cmds cmds)))))))

"q in a list (Yank's quit-window): the selected window's buffer put last
among the buffers, and the window closed -- or, if it is the only one,
showing the buffer now first."
(define-frame-command (quit-window) (fr f)
  (let-fields f ((windows #:windows) (buffers #:buffers) (selected #:selected) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (let* ((b (extract (selected-window f) #:buffer))
         (mine (loop go spin ((bs buffer-infos buffers)) buffer-infos
                 (cond ((null? bs) nil)
                       ((same-actor? (extract (car bs) #:actor) b) (cons (car bs) (go (cdr bs))))
                       (else (go (cdr bs))))))
         (others (loop go spin ((bs buffer-infos buffers)) buffer-infos
                   (cond ((null? bs) nil)
                         ((same-actor? (extract (car bs) #:actor) b) (go (cdr bs)))
                         (else (cons (car bs) (go (cdr bs)))))))
         (f2 (frame-of f windows selected (append others mine) next-id
                       echo prefix mini)))
    (cond ((pair? (cdr windows)) ((delete-window) fr f2))
          ((null? others) (draw f2))
          (else (show-buffer fr f2 (extract (car others) #:actor)))))))

"The window after the selected one selected; if there is none, a new one
below it, showing its buffer."
(define-frame-command (other-window-or-split) (fr f)
  (if (null? (cdr (extract f #:windows)))
      (and-then fr (split-showing fr f (extract (selected-window f) #:buffer)) (other-window))
      ((other-window) fr f)))

"Buffer `b` shown in another window, selected: the window after this one,
or, if this is the only one, a new one below it."
(define* show-other-window (subr turn-eff ((actor frame) frame (actor buffer)) (reply frame))
  (lambda (fr f b)
    (and-then fr ((other-window-or-split) fr f) (frame-lambda (fr f) (show-buffer fr f b)))))

"A command on the buffer that depends on the selected window's height:
`(make lines)`, given the lines the window shows."
(hide (define-frame-command (with-window-lines (make (subr (maxeff (read @globals) spin) (int) command))) (fr f)
  (let ((win (selected-window f)))
    (let-fields win ((buffer #:buffer) (height #:height)) (reply-with f (list (tell buffer (in-buffer fr (make (max 1 (- height 3)))))))))))

"Read a string in the minibuffer, after `prompt`, starting as `initial`,
TAB completing it from `c`; then `then` of it."
(define* read-completing (subr turn-eff (frame string string completion frame-action-of-string) (reply frame))
  (lambda (f prompt initial c then)
    (draw (with-mini (with-echo f "")
                     (sum #:reading (product (#:prompt prompt) (#:text initial) (#:point (string-length initial))
                                           (#:then then) (#:complete c) (#:hint "")))))))

(hide (define no-completion completion (sum #:nothing #u)))

"Read a string in the minibuffer, after `prompt`, starting as `initial`;
then `then` of it."
(define* read-string (subr turn-eff (frame string string frame-action-of-string) (reply frame))
  (lambda (f prompt initial then) (read-completing f prompt initial no-completion then)))

(define* find-buffer (subr spin (buffer-infos string) (sumof (#:none unit) (#:found buffer-info)))
  (lambda (bs name)
    (cond ((null? bs) (sum #:none #u))
          ((string=? (extract (car bs) #:name) name) (sum #:found (car bs)))
          (else (find-buffer (cdr bs) name)))))

(define* find-file-buffer (subr spin (buffer-infos string) (sumof (#:none unit) (#:found buffer-info)))
  (lambda (bs file)
    (cond ((null? bs) (sum #:none #u))
          ((string=? (extract (car bs) #:file) file) (sum #:found (car bs)))
          (else (find-file-buffer (cdr bs) file)))))

"A name for a buffer of `base` no other has: base, base<2>, …"
(define* unique-name (subr spin (buffer-infos string) string)
  (lambda (bs base)
    (loop go spin ((n int 1)) string
      (let ((name (if (= n 1) base (string-append base "<" (int->string n) ">"))))
        (tagcase (find-buffer bs name) (#:none u name) (#:found b (go (+ n 1))))))))

"Message for the frame: buffer `b` made (a file read, a listing), to be
known by name and shown in the selected window."
(define* buffer-made (subr pure ((actor frame) string string (actor buffer)) (msg frame))
  (lambda (fr name file b)
    (lambda ((f frame))
      (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (let* ((f2 (frame-of f windows selected
                           (append buffers (list (product (#:name name) (#:file file) (#:actor b))))
                           next-id echo prefix mini))
             (r (show-buffer fr f2 b)))
        (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                    (append (attach-to-buffer b name file #t) cmds))))))))

"File name `name` as typed in the minibuffer, resolved against `dir` (a
buffer's directory) unless it is absolute, as Emacs's default-directory
does. (No `~`: FX-26 reads no environment, so no HOME; Heist's
fx26-for-yank.md, R7.)"
(define* expand-file-name (subr spin (string string) string)
  (lambda (name dir)
    (if (and (> (string-length name) 0) (char=? (string-ref name 0) #\/))
        name
        (string-append dir name))))

"The text of `file`: its contents; empty, and whether it was found."
(define* file-text (subr (maxeff (io fs-read) spin) (string) (productof (#:text rope) (#:found bool)))
  (lambda (file)
    (tagcase (read-file file)
      (#:data d (tagcase (bytes->utf8 d)
                (#:text s (product (#:text (string->rope (utf8->string s))) (#:found #t)))
                (else y (product (#:text empty-rope) (#:found #t)))))
      (else y (product (#:text empty-rope) (#:found #f))))))


"A listing (dired's, Yank's): its directory's path; then a line a name,
`../` first, each `M mode size time name`: a mark in column 0 (`*`
marked, `D` flagged to delete), the kind and permissions as `ls -l`
writes them, the size in bytes (none for a directory), when last
modified, and the name, a directory's with a `/`, a link's with
` -> target`. Where the name starts on its line."
(define listing-name-column int 39)

(hide (define* two-digits (subr pure (int) string)
  (lambda (n) (if (< n 10) (string-append "0" (int->string n)) (int->string n)))))

"`t`, seconds since the epoch, as `YYYY-MM-DD hh:mm` in UTC: FX-26 knows
no time zone. (Howard Hinnant's `civil_from_days`.)"
(hide (define* utc-time-string (subr pure (int) string)
  (lambda (t)
    (let* ((days (if (< t 0) (- (quotient (+ t 1) 86400) 1) (quotient t 86400)))
           (secs (- t (* days 86400)))
           (z (+ days 719468))
           (era (if (< z 0) (quotient (- z 146096) 146097) (quotient z 146097)))
           (doe (- z (* era 146097)))
           (yoe (quotient (- (+ (- doe (quotient doe 1460)) (quotient doe 36524)) (quotient doe 146096)) 365))
           (doy (- doe (- (+ (* 365 yoe) (quotient yoe 4)) (quotient yoe 100))))
           (mp (quotient (+ (* 5 doy) 2) 153))
           (d (+ (- doy (quotient (+ (* 153 mp) 2) 5)) 1))
           (m (if (< mp 10) (+ mp 3) (- mp 9)))
           (y (+ (+ yoe (* era 400)) (if (<= m 2) 1 0))))
      (string-append (int->string y) "-" (two-digits m) "-" (two-digits d) " "
                     (two-digits (quotient secs 3600)) ":" (two-digits (quotient (remainder secs 3600) 60)))))))

(define-type file-kind (sumof (#:file unit) (#:directory unit) (#:symlink unit) (#:other unit)))
(define-type file-facts (productof (#:kind file-kind) (#:size int) (#:modified int) (#:mode int)))

"The kind and permission bits of a file, as `ls -l` writes them."
(hide (define* mode-string (subr pure (file-kind int) string)
  (lambda (kind mode)
    (let ((bit (lambda ((k int) (c string)) (if (= (bitwise-and mode k) 0) "-" c))))
      (string-append (tagcase kind (#:file u "-") (#:directory u "d") (#:symlink u "l") (#:other u "?"))
                     (bit 256 "r") (bit 128 "w") (bit 64 "x") (bit 32 "r") (bit 16 "w") (bit 8 "x")
                     (bit 4 "r") (bit 2 "w") (bit 1 "x"))))))

"`s` right-aligned in `n` columns."
(hide (define* pad-left (subr spin (string int) string)
  (lambda (s n) (if (>= (string-length s) n) s (pad-left (string-append " " s) n)))))

"The listing's line for `name` in `dir` (no newline), its mark `mark`."
(hide (define* listing-line (subr (maxeff (io fs-read) spin) (string string char) string)
  (lambda (dir name mark)
    (let ((path (string-append dir name)))
      (tagcase (the (sumof (#:info file-facts) (#:failed io-error)) (file-info path))
        (#:info i (let-fields i ((mode #:mode) (size #:size) (modified #:modified) (i-kind #:kind)) (let ((kind i-kind))
                  (string-append (char->string mark) " " (mode-string kind mode) " "
                                 (pad-left (tagcase kind (#:directory u "") (else y (int->string size))) 8) " "
                                 (utc-time-string modified) " "
                                 name
                                 (tagcase kind
                                   (#:directory u (if (string=? name "..") "" "/"))
                                   (#:symlink u (tagcase (read-symlink path) (#:target t (string-append " -> " t)) (#:failed e "")))
                                   (else y ""))))))
        (#:failed e (string-append (char->string mark) " " (pad-left "" (- listing-name-column 2)) name
                                 "  (" (extract e #:detail) ")")))))))


"The listing of directory `dir` (ending in `/`): marks kept on the names
`marks` gives them; and the line `at` is on, its first file's if it is
not there."
(define* listing-of (subr (maxeff (io fs-read) (read @pf) (alloc @pf) spin) (string (listof (productof (#:name string) (#:mark char)) acyclic) string)
                          (productof (#:text string) (#:line int)))
  (lambda (dir marks at)
    (tagcase (the (sumof (#:names (listof string @pf)) (#:failed io-error)) (list-dir dir))
      (#:names ns
        (letrec ((mark-of (subr spin ((listof (productof (#:name string) (#:mark char)) acyclic) string) char)
                   (lambda (ms n) (cond ((null? ms) #\space) ((string=? (extract (car ms) #:name) n) (extract (car ms) #:mark))
                                        (else (mark-of (cdr ms) n)))))
                 (go (subr (maxeff (io fs-read) (read @pf) spin) ((listof string @pf) int int) (productof (#:lines strings) (#:line int)))
                   (lambda (l i found)
                     (if (null? l) (product (#:lines nil) (#:line found))
                         (let ((rest (go (cdr l) (+ i 1) (if (string=? (car l) at) i found))))
                           (let-fields rest ((lines #:lines) (line #:line)) (product (#:lines (cons (string-append (listing-line dir (car l) (mark-of marks (car l))) "\n")
                                                 lines))
                                    (#:line line))))))))
          (let ((files (go ns 2 (if (string=? at "..") 1 -1))))
            (let-fields files ((lines #:lines) (line #:line)) (product (#:text (apply string-append
                                  (the strings (cons (string-append "  " dir ":\n" (listing-line dir ".." #\space) "\n")
                                                     lines))))
                     (#:line (if (< line 0) (if (null? ns) 1 2) line)))))))
      (#:failed e (product (#:text (string-append "  " dir ":\n  " (extract e #:detail) "\n")) (#:line 0))))))

"The listing of directory `dir`, no marks."
(define* listing-text (subr (maxeff (io fs-read) (read @pf) (alloc @pf) spin) (string) string)
  (lambda (dir) (extract (listing-of dir nil "") #:text)))




"Message for a buffer: its text replaced, as one change."
(define* replace-text (subr pure (rope) (msg buffer))
  (lambda (t)
    (lambda ((b buffer))
      (let-fields b ((revision #:revision) (undo #:undo) (subscribers #:subscribers)) (let ((b2 (buffer-of b t 0 -1 (+ 1 revision) #f undo subscribers)))
        (reply-with b2 (notify b2)))))))




;;; ------------------------------------------------------------ definitions

"Where M-. has been from, newest first: a buffer and its point, for M-,."
(define-type place (productof (#:buffer (actor buffer)) (#:point int)))
(define places (ref (listof place acyclic) @ed) (new nil))

"Whether `c` can be in a symbol, as FX-26 reads one."
(define* symbol-char? (subr pure (char) bool)
  (lambda (c)
    (not (or (char-whitespace? c) (char-in? c "()[]\";'`,")))))

"The symbol point is in or just after, in `t`; \"\" if none."
(define* symbol-at (subr spin (rope int) string)
  (lambda (t p)
    (let ((n (rope-length t)))
      (letrec ((back (subr spin (int) int)
                 (lambda (i) (if (and (> i 0) (symbol-char? (rope-ref t (- i 1)))) (back (- i 1)) i)))
               (fwd (subr spin (int) int)
                 (lambda (i) (if (and (< i n) (symbol-char? (rope-ref t i))) (fwd (+ i 1)) i))))
        (let ((a (back p)) (b (fwd p)))
          (if (< a b) (rope-substring t a b) ""))))))

"Message for a buffer: point to `p`."
(define* goto-position (subr pure (int) command)
  (lambda (p) (lambda ((b buffer)) (done (with-point b p)))))

"The buffer that defines `name`, and where: the selected one first, then
the others in order."
(define* find-definition (subr turn-eff (frame (actor buffer) string) (sumof (#:none unit) (#:found place)))
  (lambda (f current name)
    (letrec ((in (subr spin (definitions) int)
               (lambda (ds) (cond ((null? ds) -1)
                                  ((string=? (extract (car ds) #:name) name) (extract (car ds) #:start))
                                  (else (in (cdr ds))))))
             (look (subr turn-eff ((actor buffer)) int)
               (lambda (b) (in (extract (extract (actor-state b) #:annotation) #:definitions))))
             (others (subr turn-eff (buffer-infos) (sumof (#:none unit) (#:found place)))
               (lambda (bs)
                 (if (null? bs)
                     (sum #:none #u)
                     (let ((at (look (extract (car bs) #:actor))))
                       (if (>= at 0)
                           (sum #:found (product (#:buffer (extract (car bs) #:actor)) (#:point at)))
                           (others (cdr bs))))))))
      (let ((here (look current)))
        (if (>= here 0)
            (sum #:found (product (#:buffer current) (#:point here)))
            (others (extract f #:buffers)))))))

"Go to place `pl`: its buffer shown in the selected window (if it is not),
and point there."
(define* go-to-place (subr turn-eff ((actor frame) frame place) (reply frame))
  (lambda (fr f pl)
    (let-fields pl ((point #:point) (buffer #:buffer)) (let* ((b buffer)
           (r (if (same-actor? b (extract (selected-window f) #:buffer)) (same f) (show-buffer fr f b))))
      (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                  (append cmds (list (tell b (in-buffer fr (goto-position point)))))))))))

"Where Fixpt's built-in module files are, from the editor's directory:
`fx26:name` is this directory's `name`."
(define fixpt-sources string "../fixpt/crates/fixpt-fx26/src/")

"The file a `load-module` in `from` names as `f`: a built-in one in Fixpt's
sources, another beside `from`."
(define* linked-file (subr spin (string string) string)
  (lambda (from f)
    (if (and (> (string-length f) 5) (string=? (substring f 0 5) "fx26:"))
        (string-append fixpt-sources (substring f 5 (string-length f)))
        (string-append (directory-of from) f))))

(define* definition-in (subr spin (definitions string) int)
  (lambda (ds name)
    (cond ((null? ds) -1)
          ((string=? (extract (car ds) #:name) name) (extract (car ds) #:start))
          (else (definition-in (cdr ds) name)))))


"FX-26's special forms: what the checker reads itself, as expressions,
definitions and declarations, not procedures (Fixpt's parse.rs, the heads
its expressions are told by; top.rs, KEYWORDS; syn.rs)."
(define special-forms strings
  (list "lambda" "vlambda" "rlambda" "plambda" "dlambda" "proj" "if" "cond" "case" "else" "=>" "and" "or"
        "let" "let*" "letrec" "letrena" "letreap" "begin" "the" "quote" "quasiquote" "tagcase" "typecase"
        "product" "tuple" "extract" "sum" "with" "select" "prompt" "goto" "comefrom" "await"
        "confirm-length" "confirm-nat" "acyclic" "convention" "extend"
        "spawn" "spawn-monitored" "send" "receive" "self" "par" "race" "attempt" "attempt-within" "pselect"
        "define" "define*" "define-rec" "define-type" "define-generative"
        "define-effect" "define-convention" "define-datatype" "module" "module-parameters"
        "load-module" "import" "make-bloblet" "rmake-bloblet" "bloblet-ref" "bloblet-set!"
        "bloblet-freeze" "bloblet-byte" "bloblet-set-byte!" "bloblet-bytes" "blobref-at" "blobref+"
        "blobref-owner" "blobref-offset" "blobref-get" "blobref-set!" "blobref-index" "blobref-length"
        "blobref-variant!"))

"FX-26's type syntax: the forms a type is written with, its effects, and
its base types (parse.rs, TYPE_FORMS and its effect atoms; check.rs)."
(define type-syntax strings
  (list "subr" "vsubr" "->" "->*" "poly" "mu" "listof" "nlist" "pairof" "arrayof" "narrayof" "productof"
        "sumof" "tupleof" "oneof" "anyof" "allof" "union" "restrict" "select" "ref" "icell" "bloblet" "place" "moduleof" "proves" "items" "composable"
        "oneshot" "prompt-tag" "mark-key" "dletrec" "nat"
        "pure" "spin" "maxeff" "read" "write" "alloc" "io" "region" "effect" "type" "init" "const"
        "int" "bool" "string" "unit" "char" "symbol" "false" "f32" "f64" "i8" "u8" "i32" "u32" "i64" "u64"
        "bytevector" "tword" "wcell" "wglobal"))

"Message for the frame: `file` visited with point at `at`, in the buffer
that visits it or in a new one of text `t` (just read); M-, back to `from`."
(hide (define* visited-at (subr pure ((actor frame) string int rope place) (msg frame))
  (lambda (fr file at t from)
    (lambda ((f frame))
      (let-fields f ((buffers #:buffers)) (let ((r (tagcase (find-file-buffer buffers file)
                 (#:found info (go-to-place fr f (product (#:buffer (extract info #:actor)) (#:point at))))
                 (#:none u (let* ((bname (unique-name buffers (base-name file)))
                                (b (spawn-actor bname (with-point (new-buffer bname file t) at))))
                           (reply-with f (list (lambda () (tell! fr (buffer-made fr bname file b))))))))))
        (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (cons (lambda () (set places (cons from (get places)))) cmds)))))))))

"Where FX-26's own documents are, from the editor's directory."
(define fixpt-docs string "../fixpt/docs/")

"File `file`, read: its text, and where in it the first of `needles` is
found, at the start of its line; -1 if none is, or the file is not."
(hide (define* place-in-file (subr (maxeff (io fs-read) spin) (string strings) (productof (#:text rope) (#:at int)))
  (lambda (file needles)
    (let* ((got (file-text file))
           (t (extract got #:text))
           (s (rope->string t))
           (at (loop go spin ((ns strings needles)) int
                 (if (null? ns) -1
                     (let ((k (string-search s (car ns) 0))) (if (>= k 0) k (go (cdr ns))))))))
      (product (#:text t) (#:at (if (< at 0) -1 (rope-line-start t (rope-line-of t at)))))))))

"M-. on a name the program does not define, read in a command. A special
form or type syntax of FX-26: its production in Fixpt's grammar
(fx26-grammar.md) visited. One of FX-26's standard names: its row in
fx26.md's tables, else its entry in Fixpt's table of them (standard.rs,
where the checker learns their types), visited, and its type said. Else
that no definition was found. M-, comes back to `from`."
(define* say-standard (subr pure ((actor frame) string place) cmd)
  (lambda (fr name from)
    (lambda ()
      (let ((kind (cond ((member? name special-forms string=?) "a special form")
                        ((member? name type-syntax string=?) "type syntax")
                        (else ""))))
        (if (not (string=? kind ""))
            (let* ((file (string-append fixpt-docs "fx26-grammar.md"))
                   (p (place-in-file file (list (string-append "\"(\" \"" name "\"") (string-append "\"" name "\"")))))
              (let-fields p ((at #:at) (text #:text)) (begin
                (if (>= at 0) (tell! fr (visited-at fr file at text from)) #u)
                (tell! fr (echo (string-append name " is " kind " of FX-26"
                                               (if (>= at 0) ": its grammar (M-, goes back)" ", so has no definition here")))))))
            (let* ((std-file (string-append fixpt-sources "standard.rs"))
                   (std (place-in-file std-file (list (string-append "(\"" name "\", \""))))
                   (s (rope->string (extract std #:text)))
                   (key (string-append "(\"" name "\", \""))
                   (k (string-search s key 0))
                   (e (if (< k 0) -1 (string-search s "\")," (+ k (string-length key)))))
                   (type (if (< e 0) "" (substring s (+ k (string-length key)) e)))
                   (doc-file (string-append fixpt-docs "fx26.md"))
                   (doc (place-in-file doc-file (list (string-append "| `" name "` ") (string-append "| `" name "`|")))))
              (let-fields std ((std-at #:at) (std-text #:text)) (let-fields doc ((at #:at) (text #:text)) (cond ((>= at 0)
                     (begin (tell! fr (visited-at fr doc-file at text from))
                            (tell! fr (echo (string-append name " is built in to FX-26"
                                                           (if (string=? type "") "" (string-append ": " type)))))))
                    ((>= std-at 0)
                     (begin (tell! fr (visited-at fr std-file std-at std-text from))
                            (tell! fr (echo (string-append name " is built in to FX-26: " type)))))
                    (else (tell! fr (echo (string-append "No definition of " name " found")))))))))))))


"What M-. says of a name a Scheme buffer defines nowhere (scheme.fx sets
it: what s7st knows of it)."
(define scheme-no-definition (ref (listof (subr pure ((actor frame) string) cmd) acyclic) @ed) (new nil))

"Where the symbol point is in or just after starts, in `t`."
(define* symbol-start (subr spin (rope int) int)
  (lambda (t p) (if (and (> p 0) (symbol-char? (rope-ref t (- p 1)))) (symbol-start t (- p 1)) p)))

"The string literal point is in, on its line, in `t`: its text, or \"\"
if point is in none."
(define* string-at (subr spin (rope int) string)
  (lambda (t p)
    (let* ((i (rope-line-of t p))
           (ls (rope-line-start t i))
           (line (rope-substring t ls (rope-line-end t i)))
           (n (string-length line))
           (at (- p ls)))
      ;; The quotes before point, in pairs, a backslash's character skipped.
      (loop go spin ((j int 0) (open int -1)) string
        (cond ((>= j n) "")
              ((and (>= open 0) (char=? (string-ref line j) #\\)) (go (+ j 2) open))
              ((char=? (string-ref line j) #\")
               (cond ((< open 0) (if (> j at) "" (go (+ j 1) j)))
                     ((>= j at) (if (> at open) (substring line (+ open 1) j) ""))
                     (else (go (+ j 1) -1))))
              ((and (< open 0) (char=? (string-ref line j) #\;)) "")
              (else (go (+ j 1) open)))))))

"Whether string `s` names a file M-. may visit: an FX-26, Scheme or
Markdown file, or one of Fixpt's (`fx26:`)."
(define* file-name? (subr spin (string) bool)
  (lambda (s)
    (let ((n (string-length s))
          (ends (lambda ((x string)) (and (>= (string-length s) (string-length x))
                                          (string=? (substring s (- (string-length s) (string-length x)) (string-length s)) x)))))
      (and (> n 0) (not (char-in? #\space s))
           (or (ends ".fx") (ends ".scm") (ends ".sld") (ends ".md") (string-prefix? "fx26:" s))))))



"M-,: back to where the last M-. was from."
(hide (define-frame-command (pop-definition) (fr f)
  (let ((ps (get places)))
    (if (null? ps)
        (draw (with-echo f "No previous location"))
        (let ((r (go-to-place fr f (car ps))))
          (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (cons (lambda () (set places (cdr (get places)))) cmds))))))))

;;; ------------------------------------------------------------ searching

"Message for the frame: the search's prompt, or that it is over."
(hide (define* isearch-status (subr pure ((sumof (#:prompt string) (#:over unit))) (msg frame))
  (lambda (st)
    (lambda ((f frame))
      (tagcase (extract f #:mini)
        (#:searching i (tagcase st
                       (#:prompt p (draw (with-mini f (sum #:searching (isearch-but i (prompt p))))))
                       (#:over u (draw (with-mini f no-mini)))))
        (else y (same f)))))))

(hide (define* search-reporter (subr pure ((actor frame)) search-report)
  (lambda (fr) (lambda ((st (sumof (#:prompt string) (#:over unit)))) (tell fr (isearch-status st))))))

"C-s, C-r: a search begun, in the selected window's buffer; C-M-s, C-M-r,
one for a regexp."
(define-frame-command (isearch (forward bool) (regexp bool)) (fr f)
  (let ((r (draw (with-mini (with-echo f "")
                            (sum #:searching (product (#:prompt (string-append (if regexp "Regexp I-search" "I-search")
                                                                           (if forward ": " " backward: ")))
                                                    (#:esc #f)))))))
    (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                (cons (tell (extract (selected-window f) #:buffer) (in-buffer fr (isearch-begin forward regexp (search-reporter fr))))
                      cmds)))))

;;; ------------------------------------------------------------ commands by name, and keys

"Message for buffer `self`: its text written to its file, in a command;
then the buffer marked saved and the frame told so -- or, if the write
failed, told why, and the buffer left modified."
(define* save-buffer-to (subr pure ((actor frame) (actor buffer)) (msg buffer))
  (lambda (fr self)
    (lambda ((b buffer))
      (let-fields b ((b-file #:file) (revision #:revision) (b-text #:text)) (let ((file b-file) (rev revision) (text (rope->string b-text)))
        (cond ((string=? file "")
            (reply-with b (list (tell fr (echo "This buffer has no file")))))
              ;; An image's buffer has no text of it: writing it would empty the file.
              ((string=? (extract b #:kind) "<image>")
               (reply-with b (list (tell fr (echo "An image is shown, not edited: nothing written")))))
              (else
            (reply-with b (list (lambda ()
                                  (tagcase (write-file file (utf8->bytes (string->utf8 text)))
                                    (#:done u (begin (tell! self (marked-saved rev))
                                              (tell! fr (echo (string-append "Wrote " file)))))
                                    (#:failed e (tell! fr (echo (string-append "Could not write " file ": "
                                                                             (extract e #:detail))))))))))))))))

"C-x C-s: the selected buffer saved."
(define-frame-command (save-buffer) (fr f)
  (let ((b (extract (selected-window f) #:buffer))) (reply-with f (list (tell b (save-buffer-to fr b))))))

(define-type named (productof (#:name string) (#:action action)))
"Commands and keys that files after this one add (`define-command!`,
`define-key!`), looked up after the built-in ones: how the editor is
extended, as Emacs's is, by tables it consults each time."
(define more-commands (ref (listof named acyclic) @ed) (new nil))

"What C-h k does with the keys it read (as `keys->string` writes them)
and the name of their command (\"\": none): help.fx makes it show a
description; until then, the echo area says the name."
(define key-describer (ref (subr pure (string string) frame-action) @ed)
  (new (lambda ((ks string) (name string))
         (frame-lambda (fr f)
           (draw (with-echo f (if (string=? name "") (string-append ks " is undefined")
                                  (string-append ks " runs the command " name))))))))

(hide (define* buffer-command (subr pure (string command) named)
  (lambda (name c) (product (#:name name) (#:action (sum #:on-buffer c))))))
(hide (define* frame-command (subr pure (string frame-action) named)
  (lambda (name g) (product (#:name name) (#:action (sum #:on-frame g))))))

(define-rec
  ;; Every command, by Emacs's name; a command by its name; and M-x,
  ;; which runs one by name.
  (commands (->* () (listof named acyclic))
    (lambda ()
      (list (buffer-command "forward-char" (move-by 1))
            (buffer-command "backward-char" (move-by -1))
            (buffer-command "next-line" (move-lines 1))
            (buffer-command "previous-line" (move-lines -1))
            (buffer-command "move-beginning-of-line" (line-start))
            (buffer-command "move-end-of-line" (line-end))
            (buffer-command "forward-word" (move-word 1))
            (buffer-command "backward-word" (move-word -1))
            (buffer-command "beginning-of-buffer" (buffer-start))
            (buffer-command "end-of-buffer" (buffer-end))
            (frame-command "scroll-up-command" (with-window-lines (lambda ((n int)) (move-lines n))))
            (frame-command "scroll-down-command" (with-window-lines (lambda ((n int)) (move-lines (- 0 n)))))
            (buffer-command "delete-backward-char" (delete-backward))
            (buffer-command "delete-char" (delete-forward))
            (buffer-command "set-mark-command" (set-mark))
            (buffer-command "exchange-point-and-mark" (exchange-point-and-mark))
            (buffer-command "kill-region" (kill-region))
            (buffer-command "kill-ring-save" (copy-region))
            (buffer-command "kill-line" (kill-line))
            (buffer-command "yank" (yank))
            (buffer-command "yank-pop" (yank-pop))
            (buffer-command "undo" (undo))
            (buffer-command "keyboard-quit" (keyboard-quit))
            (frame-command "save-buffer" (save-buffer))
            (buffer-command "fail-on-purpose" (fail-on-purpose))
            (frame-command "isearch-forward" (isearch #t #f))
            (frame-command "isearch-backward" (isearch #f #f))
            (frame-command "isearch-forward-regexp" (isearch #t #t))
            (frame-command "isearch-backward-regexp" (isearch #f #t))
            (frame-command "xref-go-back" (pop-definition))
            (buffer-command "xref-mark-references" (show-uses))
            (buffer-command "next-use" (next-mark 1))
            (buffer-command "previous-use" (next-mark -1))
            (frame-command "split-window-below" (split-window))
            (frame-command "other-window" (other-window))
            (frame-command "delete-other-windows" (delete-other-windows))
            (frame-command "toggle-literals" (toggle-literals))
            (frame-command "literals-as-images" (literals-as-images))
            (frame-command "literals-in-frames" (literals-in-frames))
            (frame-command "literals-cleaned" (literals-cleaned))
            (frame-command "literals-direct" (literals-direct))
            (frame-command "delete-window" (delete-window))
            (frame-command "execute-extended-command" (execute-extended-command)))))

  (command-named (->* (string) (sumof (#:none unit) (#:found action)))
    (lambda (name)
      (loop go spin ((cs (listof named acyclic) (append (commands) (get more-commands)))) (sumof (#:none unit) (#:found action))
        (cond ((null? cs) (sum #:none #u))
              ((string=? (extract (car cs) #:name) name) (sum #:found (extract (car cs) #:action)))
              (else (go (cdr cs)))))))
  (execute-extended-command (subr (maxeff (read @globals) spin) () frame-action)
    (lambda ()
      (frame-lambda (fr f)
        (read-completing f "M-x " ""
                     (sum #:names (loop go spin ((cs (listof named acyclic) (append (commands) (get more-commands)))) strings
                                  (if (null? cs) nil (cons (extract (car cs) #:name) (go (cdr cs))))))
                     (lambda ((fr (actor frame)) (f frame) (name string))
                       (tagcase (command-named name)
                         (#:found a (run-action fr f a))
                         (#:none u (draw (with-echo f (string-append "No command named " name)))))))))))


"Paredit's keys, while M-x paredit-mode has it on."



"What `ks` does: a command, more keys to come, or nothing."
(define* binding (subr (maxeff (read @ed) spin) (keys string string) (sumof (#:command action) (#:prefix unit) (#:undefined unit)))
  (lambda (ks buffer-name kind)
    (let ((s (keys->string ks)) (name (binding-name ks buffer-name kind)))
      (letrec ((prefix? (subr spin (strings) bool)
                 (lambda (ps) (and (pair? ps) (or (string=? (car ps) s) (prefix? (cdr ps)))))))
        (cond ((not (string=? name ""))
               (tagcase (command-named name) (#:found a (sum #:command a)) (#:none u (sum #:undefined #u))))
              ((prefix? prefixes) (sum #:prefix #u))
              ((and (pair? ks) (null? (cdr ks)))
               (typecase (car ks)
                 (char c (sum #:command (sum #:on-buffer (self-insert c))))
                 (else y (sum #:undefined #u))))
              (else (sum #:undefined #u)))))))

;;; ------------------------------------------------------------ keys

"`m` with text `t`, point at `q`, and hint `h`."
(hide (define* mini-with (subr pure (minibuffer string int string) minibuffer)
  (lambda (m t q h)
    (minibuffer-but m (text t) (point q) (hint h)))))

"TAB on `typed`, among `names`: the longest start that all the names
starting with it share, and what to say after it -- nothing, or no
match, the sole completion, or the names it could be."
(hide (define* complete-among (subr spin (string strings) (productof (#:text string) (#:hint string)))
  (lambda (typed names)
    (let ((ms (loop go spin ((l strings names)) strings
                (cond ((null? l) nil)
                      ((string-prefix? typed (car l)) (cons (car l) (go (cdr l))))
                      (else (go (cdr l)))))))
      (if (null? ms)
          (product (#:text typed) (#:hint " [No match]"))
          (let ((shared (loop common spin ((pre string (car ms)) (l strings (cdr ms))) string
                          (if (null? l) pre
                              (let ((s (car l)))
                                (letrec ((upto (subr spin (int) int)
                                           (lambda (i) (if (and (< i (string-length pre)) (< i (string-length s))
                                                                (char=? (string-ref pre i) (string-ref s i)))
                                                           (upto (+ i 1)) i))))
                                  (common (substring pre 0 (upto 0)) (cdr l))))))))
            (cond ((> (string-length shared) (string-length typed)) (product (#:text shared) (#:hint "")))
                  ((null? (cdr ms)) (product (#:text typed) (#:hint " [Sole completion]")))
                  (else (product (#:text typed)
                                 (#:hint (string-append " {" (loop join spin ((l strings ms)) string
                                                             (if (null? (cdr l)) (car l)
                                                                 (string-append (car l) " | " (join (cdr l)))))
                                                      "}")))))))))))

"Message for the frame: TAB's completion of `typed` in the minibuffer,
`text` and `hint`, if it still reads `typed`."
(hide (define* mini-completed (subr pure (string string string) (msg frame))
  (lambda (typed text hint)
    (lambda ((f frame))
      (tagcase (extract f #:mini)
        (#:reading m (if (string=? (extract m #:text) typed)
                       (draw (with-mini f (sum #:reading (mini-with m text (string-length text) hint))))
                       (same f)))
        (else y (same f)))))))

"TAB on file name `typed`: completed among the names in its directory,
in a command; a sole completion that is a directory gets a `/`."
(hide (define* complete-file (subr pure ((actor frame) string) cmd)
  (lambda (fr typed)
    (lambda ()
      (let* ((dir (directory-of typed))
             (base (substring typed (string-length dir) (string-length typed)))
             (names (tagcase (the (sumof (#:names (listof string @pf)) (#:failed io-error)) (list-dir (if (string=? dir "") "." dir)))
                      (#:names ns (letrec ((copy (->* ((listof string @pf)) strings)
                                           (lambda (l) (if (null? l) nil (cons (car l) (copy (cdr l)))))))
                                  (copy ns)))
                      (#:failed e nil)))
             (c (complete-among base names))
             (text (string-append dir (extract c #:text)))
             (dir? (and (member? (extract c #:text) names string=?)
                        (tagcase (the (sumof (#:names (listof string @pf)) (#:failed io-error)) (list-dir text))
                          (#:names ns #t) (#:failed e #f)))))
        (tell! fr (mini-completed typed (if dir? (string-append text "/") text)
                                  (if dir? "" (extract c #:hint)))))))))

"A key typed while the minibuffer reads."
(hide (define* minibuffer-key (subr turn-eff ((actor frame) frame minibuffer key) (reply frame))
  (lambda (fr f m k)
    (let-fields m ((then #:then) (complete #:complete) (m-text #:text) (point #:point)) (let* ((text m-text) (p point) (n (string-length text))
           (edit (lambda ((t string) (q int)) (draw (with-mini f (sum #:reading (mini-with m t q ""))))))
           (name (key->string k)))
      (typecase k
        (char c (edit (string-append (substring text 0 p) (char->string c) (substring text p n)) (+ p 1)))
        (else y
          (case name
            (("RET") (then fr (with-mini f no-mini) text))
            (("C-g") (draw (with-echo (with-mini f no-mini) "Quit")))
            (("DEL") (if (= p 0) (same f) (edit (string-append (substring text 0 (- p 1)) (substring text p n)) (- p 1))))
            (("C-d") (if (= p n) (same f) (edit (string-append (substring text 0 p) (substring text (+ p 1) n)) p)))
            (("C-a" "<home>") (edit text 0))
            (("C-e" "<end>") (edit text n))
            (("C-b" "<left>") (edit text (max 0 (- p 1))))
            (("C-f" "<right>") (edit text (min n (+ p 1))))
            (("C-k") (edit (substring text 0 p) p))
            (("TAB")
             (tagcase complete
               (#:nothing u (same f))
               (#:files u (reply-with f (list (complete-file fr text))))
               (#:names ns (let ((c (complete-among text ns)))
                           (let-fields c ((text #:text) (hint #:hint)) (draw (with-mini f (sum #:reading (mini-with m text (string-length text)
                                                                      hint)))))))))
            (else (same f))))))))))

"Keys `ks` then `k`: after ESC, `k` with Meta instead (ESC x is M-x, as
in Emacs, for terminals without a Meta key)."
(hide (define* keys-then (subr spin (keys key) keys)
  (lambda (ks k)
    (cond ((null? ks) (list k))
          ((and (null? (cdr ks)) (key=? (car ks) 'ESC)) (list (meta-key k)))
          (else (cons (car ks) (keys-then (cdr ks) k)))))))

"Whether `ks` is C-h k and the keys it describes."
(hide (define* describing? (subr pure (keys) bool)
  (lambda (ks)
    (and (pair? ks) (key=? (car ks) 'C-h) (pair? (cdr ks)) (key=? (car (cdr ks)) #\k) (pair? (cdr (cdr ks)))))))

"A key typed with no minibuffer or search: looked up, with any prefix.
After C-h k, the keys are described (`key-describer`), not run."
(define* dispatch-key (subr turn-eff ((actor frame) frame key) (reply frame))
  (lambda (fr f k)
    (let-fields f ((echo #:echo) (prefix #:prefix)) (let* ((ks (keys-then prefix k))
           (cleared (with-echo (with-prefix f nil) ""))
           (bst (actor-state (extract (selected-window f) #:buffer)))
           (bname (extract bst #:name))
           (bkind (extract bst #:kind)))
      (if (describing? ks)
          (let* ((rest (cdr (cdr ks)))
                 (describe (lambda ((name string))
                             (run-action fr cleared (sum #:on-frame ((get key-describer) (keys->string rest) name))))))
            (tagcase (binding rest bname bkind)
              (#:prefix u (draw (with-echo (with-prefix f ks) (string-append "Describe key: " (keys->string rest) "-"))))
              (#:command a (let ((n (binding-name rest bname bkind)))
                           (describe (if (string=? n "") "self-insert-command" n))))
              (#:undefined u (describe ""))))
        (tagcase (binding ks bname bkind)
          (#:command a (let* ((r0 (run-action fr cleared a))
                              ;; A trace's note of it (trace.fx): the keys, the command, the buffer.
                              (r (if (or (trace-recording?) (trace-replaying?))
                                     (let ((n (binding-name ks bname bkind)) (typed (keys->string ks)))
                                       (reply-with (extract r0 #:state)
                                                   (cons (lambda () (trace-note! "command" (string-append typed " " (if (string=? n "") "self-insert-command" n) " " bname)))
                                                         (extract r0 #:cmds))))
                                     r0)))
                       ;; The echo area cleared, and shown so, if it said something.
                       (let-fields r ((state #:state) (cmds #:cmds)) (if (string=? echo "")
                           r
                           (reply-with state
                                       (append cmds (extract (draw state) #:cmds)))))))
          (#:prefix u (draw (with-echo (with-prefix f ks) (string-append (keys->string ks) "-"))))
          (#:undefined u (draw (with-echo (with-prefix f nil)
                                        (string-append (keys->string ks) " is undefined"))))))))))

"A key typed while searching: one the search takes, told to the buffer;
RET, the search ended; any other, the search ended, and then the key does
what it does."
(hide (define* isearch-key (subr turn-eff ((actor frame) frame isearch key) (reply frame))
  (lambda (fr f i k0)
    (let-fields i ((i-esc #:esc)) (let* ((k (if i-esc (meta-key k0) k0))
           (f (if i-esc (with-mini f (sum #:searching (isearch-but i (esc #f)))) f))
           (b (extract (selected-window f) #:buffer))
           (report (search-reporter fr))
           (take (lambda ((sk search-key)) (reply-with f (list (tell b (in-buffer fr (isearch-key-in sk report)))))))
           (leave (lambda ()
                    (let ((r (draw (with-mini f no-mini))))
                      (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (cons (tell b (in-buffer fr (isearch-exit report))) cmds)))))))
      (typecase k
        (char c (take (sum #:add (char->string c))))
        (else y
          (case (key->string k)
            (("TAB") (take (sum #:add "\t")))
            (("C-s" "C-M-s") (take (sum #:again #t)))
            (("C-r" "C-M-r") (take (sum #:again #f)))
            (("M-r") (take (sum #:toggle-regexp #u)))
            (("ESC") (same (with-mini f (sum #:searching (isearch-but i (esc #t))))))
            (("DEL") (take (sum #:back #u)))
            (("C-w") (take (sum #:word #u)))
            (("C-g") (take (sum #:quit #u)))
            (("RET") (leave))
            (else
             (let* ((ended (leave))
                    (r (dispatch-key fr (extract ended #:state) k)))
               (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append (extract ended #:cmds) cmds)))))))))))))


"A mouse pressed at screen row `r1`, column `c1`, and let go at `r2`,
`c2` (the same cell: a click): a front end's `mouse` input.
The window pressed in is selected; in its text, point goes where it was
let go, and if that is elsewhere, the mark where it was pressed. Nothing
while the minibuffer reads, or on the echo area; on a mode line, the
window is selected and no more."
(define* mouse (subr pure ((actor frame) int int int int) (msg frame))
  (lambda (fr r1 c1 r2 c2)
    (lambda ((f frame))
      (tagcase (extract f #:mini)
        (#:none u
          (loop go turn-eff ((ws windows (extract f #:windows)) (top int 0)) (reply frame)
            (if (null? ws) (same f)
                (let* ((win (car ws)) (h (extract win #:height)))
                  (if (or (< r1 top) (>= r1 (+ top h)))
                      (go (cdr ws) (+ top h))
                      (let ((r (draw (frame-but f (selected (extract win #:id))))))
                        (if (>= (- r1 top) (- h 1)) r
                            (let ((b (extract win #:buffer)))
                              (reply-with (extract r #:state)
                                          (append (extract r #:cmds)
                                                  (list ((extract (extract win #:view) #:click)
                                                         (- r1 top) c1 (max 0 (min (- h 2) (- r2 top))) c2
                                                         (lambda ((p1 int) (p2 int)) (tell b (point-set p2 (if (= p1 p2) -1 p1))))))))))))))))
        (else x (same f))))))

"Message for the frame: a key typed."
(define* key-typed (subr pure ((actor frame) key) (msg frame))
  (lambda (fr k)
    (lambda ((f frame))
      (tagcase (extract f #:mini)
        (#:reading m (minibuffer-key fr f m k))
        (#:searching i (isearch-key fr f i k))
        (#:none u (dispatch-key fr f k))))))

"Message for the frame: the terminal is now `h` rows by `w`."
(define* resized (subr pure (int int) (msg frame))
  (lambda (h w)
    (lambda ((f frame))
      (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (let* ((f2 (frame-but f (height h) (width w)))
             (laid (relayout f2 windows))
             (f3 (frame-of f2 (extract laid #:windows) selected buffers next-id
                           echo prefix mini)))
        (reply-with f3 (append (extract laid #:cmds) (extract (draw f3) #:cmds))))))))

"Message for the frame: its first window, on buffer `b`."
(define* first-window (subr pure ((actor frame) string string (actor buffer)) (msg frame))
  (lambda (fr name file b)
    (lambda ((f frame))
      (let-fields f ((next-id #:next-id) (height #:height) (buffers #:buffers) (echo #:echo) (prefix #:prefix) (mini #:mini)) (let* ((made (new-window fr f b next-id (- height 1)))
             (id next-id)
             (f2 (frame-of f (list (extract made #:window)) id
                           (cons (product (#:name name) (#:file file) (#:actor b)) buffers)
                           (+ id 1) echo prefix mini)))
        (reply-with f2 (append (attach-to-buffer b name file #t) (extract made #:cmds))))))))




"A command added by name, for M-x and keys."
(define* define-command! (subr (maxeff (read @ed) (write @ed)) (string action) unit)
  (lambda (name a) (set more-commands (cons (product (#:name name) (#:action a)) (get more-commands)))))



;;; ------------------------------------------------------------ paredit mode, and wrapping (paredit.fx has the commands)

(define-frame-command (paredit-mode) (fr f)
  (let ((on (not (get paredit-on))))
    (reply-with (extract (draw (with-echo f (if on "Paredit mode enabled (in FX-26 and Scheme buffers)" "Paredit mode disabled"))) #:state)
                (cons (lambda () (set paredit-on on))
                      (extract (draw (with-echo f (if on "Paredit mode enabled (in FX-26 and Scheme buffers)" "Paredit mode disabled"))) #:cmds)))))

"M-x toggle-truncate-lines: the selected window's buffer's long lines
wrapped onto the rows below, or cut at the window's edge again."
(define-frame-command (toggle-truncate-lines) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (name (extract (actor-state b) #:name))
         (wrap (not (wraps? name)))
         (r (draw (with-echo f (if wrap "Truncate long lines disabled" "Truncate long lines enabled")))))
    (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                (cons (lambda () (begin (set-wrap! name wrap)
                                   ;; Its views laid out again.
                                   (tell! b (lambda ((b buffer)) (reply-with b (notify b))))))
                      cmds)))))
(define-command! "paredit-mode" (sum #:on-frame (paredit-mode)))
(define-command! "toggle-truncate-lines" (sum #:on-frame (toggle-truncate-lines)))

;;; ------------------------------------------------------------ lines, files, buffers






(define-command! "kill-word" (sum #:on-buffer (kill-word 1)))
(define-command! "backward-kill-word" (sum #:on-buffer (kill-word -1)))
(define-command! "open-line" (sum #:on-buffer (open-line)))
(define-command! "quit-window" (sum #:on-frame (quit-window)))
(define-key! "M-d" "kill-word")
(define-key! "M-DEL" "backward-kill-word")
(define-key! "C-o" "open-line")
(define-key! "M-g g" "goto-line")
(define-key! "M-g M-g" "goto-line")
(define-key! "C-x C-w" "write-file")
(define-key! "C-x k" "kill-buffer")
