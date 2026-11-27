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
(module-parameters ((m-base (load-moduleof "base.fx") #:unqualified)
                    (m-buffer (load-moduleof "buffer.fx" m-base) #:unqualified)
                    (m-resolve (load-moduleof "resolve.fx" m-base m-buffer) #:unqualified)
                    (m-syntax (load-moduleof "syntax.fx" m-base m-buffer m-resolve) #:unqualified)
                    (m-sexp (load-moduleof "sexp.fx" m-base m-buffer m-resolve m-syntax) #:unqualified)
                    (m-index (load-moduleof "index.fx" m-base m-buffer m-resolve m-syntax m-sexp) #:unqualified)
                    (m-view (load-moduleof "view.fx" m-base m-buffer m-resolve m-syntax m-sexp m-index) #:unqualified)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-records (load-module "../kit/records.fx"))
      (import-with-syntax kit-records (only define-updater)))
(define-updater frame-but (height width windows selected buffers next-id echo prefix mini painter))
(define-updater isearch-but (prompt esc))
(define-updater minibuffer-but (prompt text point then complete hint))
(define-updater window-but (id buffer view height rows mode cursor-row cursor-column))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member?))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-prefix?))

(define-type window
  (productof (id int) (buffer (actor buffer)) (view (actor view)) (height int)
             (rows rows) (mode string) (cursor-row int) (cursor-column int)))
(define-type windows (listof window acyclic))
(define-type buffer-info (productof (name string) (file string) (actor (actor buffer))))
(define-type buffer-infos (listof buffer-info acyclic))
"What TAB completes the minibuffer's text from: nothing, the names of
files, or names given."
(define-type completion (sumof (nothing unit) (files unit) (names (listof string acyclic))))
"The minibuffer while it reads: its prompt, the text so far and point in
it, and what to do with the text when RET is typed; what TAB completes
from, and what the last TAB said (shown after the text)."
(define-type minibuffer
  (productof (prompt string) (text string) (point int) (then frame-action-of-string)
             (complete completion) (hint string)))
"An incremental search: its prompt, as the buffer searching last said it,
and whether an ESC was typed, to make the next key a Meta one."
(define-type isearch (productof (prompt string) (esc bool)))
"What the bottom line is doing: showing the echo area, reading in the
minibuffer, or searching."
(define-type mini-state (sumof (none unit) (reading minibuffer) (searching isearch)))
(define-type frame
  (productof (height int) (width int) (windows windows) (selected int) (buffers buffer-infos)
             (next-id int) (echo string) (prefix keys)
             (mini mini-state)
             (painter (actor screen))))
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
(define-type action (sumof (on-buffer command) (on-frame frame-action)))

"Set while the editor runs; C-x C-c clears it."
(define running (ref bool @ed) (new #t))

;;; ------------------------------------------------------------ the frame's fields

"Whether two buffer actors are one: their states are one cell."
(define* same-actor? (subr pure ((actor buffer) (actor buffer)) bool)
  (lambda (a b) (eq? (extract a state) (extract b state))))


(define* frame-of
  (subr pure (frame windows int buffer-infos int string keys mini-state) frame)
  (lambda (f ws sel bufs next echo prefix mini)
    (frame-but f (windows ws) (selected sel)
                 (buffers bufs) (next-id next) (echo echo) (prefix prefix) (mini mini))))

(define* with-echo (subr pure (frame string) frame)
  (lambda (f m)
    (frame-of f (extract f windows) (extract f selected) (extract f buffers) (extract f next-id)
              m (extract f prefix) (extract f mini))))

(define* with-prefix (subr pure (frame keys) frame)
  (lambda (f ks)
    (frame-of f (extract f windows) (extract f selected) (extract f buffers) (extract f next-id)
              (extract f echo) ks (extract f mini))))

(hide (define* with-mini (subr pure (frame mini-state) frame)
  (lambda (f m)
    (frame-of f (extract f windows) (extract f selected) (extract f buffers) (extract f next-id)
              (extract f echo) (extract f prefix) m))))

(define no-mini mini-state (sum none #u))

(hide (define* window-of (subr pure (window (actor buffer) (actor view) int int) window)
  (lambda (w b v id h)
    (window-but w (id id) (buffer b) (view v) (height h)))))

(define* selected-window (subr spin (frame) window)
  (lambda (f)
    (loop go spin ((ws windows (extract f windows))) window
      (cond ((null? (cdr ws)) (car ws))
            ((= (extract (car ws) id) (extract f selected)) (car ws))
            (else (go (cdr ws)))))))

;;; ------------------------------------------------------------ drawing

"The painter: the screen shown last; told a new one, it writes what
changed."
(hide (define* paint (subr pure (screen) (msg screen))
  (lambda (new)
    (lambda ((old screen))
      (let ((out (screen-update old new)))
        (reply-with new (if (string=? out "") nil (list (lambda () (begin (write-out out) #u))))))))))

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
      (let* ((t (extract b text))
             (n (rope-length t))
             (from (if (= n 0) 0 (rope-line-start t (rope-line-of t (- n 1)))))
             (k (if (= n 0) 0 (times-said (rope-substring t from (- n 1)) m)))
             (t2 (if (> k 0)
                     (rope-insert (rope-delete t from n) from
                                  (string-append m " [" (int->string (+ k 1)) " times]\n"))
                     (rope-insert t n (string-append m "\n"))))
             (p (extract b point))
             (b2 (buffer-of b t2 (if (>= p (if (> k 0) from n)) (rope-length t2) p) (extract b mark)
                            (+ 1 (extract b revision)) #f nil (extract b subscribers))))
        (reply-with b2 (notify b2)))))))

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
    (let* ((w (extract f width))
           (sel (extract f selected))
           (body (letrec ((go (subr turn-eff (windows int) (productof (rows rows) (row int) (column int)))
                            ;; The rows from window list `ws` on, starting at screen row `r`; and
                            ;; the selected window's cursor.
                            (lambda (ws r)
                              (if (null? ws)
                                  (product (rows nil) (row 0) (column 0))
                                  (let* ((win (car ws))
                                         (h (extract win height))
                                         (rest (go (cdr ws) (+ r h)))
                                         (mine (append (fit-rows (- h 1) w (extract win rows))
                                                       (list (face-row w (extract win mode)
                                                                       (if (= (extract win id) sel)
                                                                           'mode-line 'mode-line-inactive)))))
                                         (here (= (extract win id) sel)))
                                    (product (rows (append mine (extract rest rows)))
                                             (row (if here (+ r (extract win cursor-row)) (extract rest row)))
                                             (column (if here (extract win cursor-column) (extract rest column)))))))))
                   (go (extract f windows) 0)))
           (last-row (- (extract f height) 1))
           (bottom (tagcase (extract f mini)
                     (reading m (let* ((all (string-append (extract m prompt) (extract m text) (extract m hint)))
                                       (column (+ (string-length (extract m prompt)) (extract m point)))
                                       ;; Its start left off, if point would be past the right edge.
                                       (skip (max 0 (- column (- w 2)))))
                                  (product (text (substring all skip (string-length all))) (column (- column skip)))))
                     (searching i (product (text (extract i prompt)) (column -1)))
                     (none u (product (text (extract f echo)) (column -1)))))
           (s (make-screen (extract f height) w
                           (append (extract body rows) (list (make-row w (extract bottom text) nil)))
                           (if (>= (extract bottom column) 0) last-row (extract body row))
                           (if (>= (extract bottom column) 0) (min (- w 1) (extract bottom column))
                               (extract body column)))))
      (reply-with f (list (tell-latest (extract f painter) "paint" (paint s))
                          (log-echo (extract f echo) (pair? (extract f prefix))))))))

;;; ------------------------------------------------------------ running commands

"Message for the frame: `m` in the echo area."
(define* echo (subr pure (string) (msg frame))
  (lambda (m) (lambda ((f frame)) (draw (with-echo f m)))))

"A command for the buffer: run, its subscribers sent a snapshot, and its
message sent to the frame's echo area."
(define* in-buffer (subr pure ((actor frame) command) (msg buffer))
  (lambda (fr c)
    (lambda ((b buffer))
      (let* ((o (c b))
             (b2 (extract o buffer))
             (m (extract o message)))
        (reply-with b2 (append (extract o cmds)
                               (append (notify b2)
                                       (if (string=? m "") nil (list (tell fr (echo m)))))))))))

(hide (define* run-action (subr turn-eff ((actor frame) frame action) (reply frame))
  (lambda (fr f a)
    (tagcase a
      (on-buffer c (reply-with f (list (tell (extract (selected-window f) buffer) (in-buffer fr c)))))
      (on-frame g (g fr f))))))

;;; ------------------------------------------------------------ windows

"The windows' heights, the text area shared as evenly as can be, each
height counting its mode line; and each view told its new size."
(hide (define* relayout (subr turn-eff (frame windows) (productof (windows windows) (cmds cmds)))
  (lambda (f ws)
    (let* ((n (length ws))
           (total (- (extract f height) 1))
           (each (quotient total (max 1 n)))
           (extra (- total (* each (max 1 n)))))
      (loop go turn-eff ((ws windows ws) (i int 0)) (productof (windows windows) (cmds cmds))
        (if (null? ws)
            (product (windows nil) (cmds nil))
            (let* ((win (car ws))
                   (h (if (= i 0) (+ each extra) each))
                   (rest (go (cdr ws) (+ i 1))))
              (product (windows (cons (window-of win (extract win buffer) (extract win view) (extract win id) h)
                                      (extract rest windows)))
                       (cmds (cons (tell (extract win view) (view-resize (- h 1) (extract f width)))
                                   (extract rest cmds)))))))))))

"Message for the frame: window `id`'s view shows `rs`."
(hide (define* window-shows (subr pure (int rows string int int) (msg frame))
  (lambda (id rs mode cr cc)
    (lambda ((f frame))
      (if (loop has spin ((ws windows (extract f windows))) bool
            (and (pair? ws) (or (= (extract (car ws) id) id) (has (cdr ws)))))
          (draw (frame-of f
                          (loop go spin ((ws windows (extract f windows))) windows
                            (cond ((null? ws) nil)
                                  ((= (extract (car ws) id) id)
                                   (let ((w (car ws)))
                                     (cons (window-but w (id id) (rows rs) (mode mode)
                                                         (cursor-row cr) (cursor-column cc))
                                           (cdr ws))))
                                  (else (cons (car ws) (go (cdr ws))))))
                          (extract f selected) (extract f buffers) (extract f next-id)
                          (extract f echo) (extract f prefix) (extract f mini)))
          ;; A view replaced since: what it shows is no window's.
          (same f))))))

"What a view of window `id` reports to: the frame, told what it shows."
(hide (define* reporter-for (subr pure ((actor frame)) reporter)
  (lambda (fr)
    (lambda ((id int) (rs rows) (mode string) (cr int) (cc int))
      (tell fr (window-shows id rs mode cr cc))))))

"A new window of buffer `b`, number `id`, `h` rows high; and the commands
that make its view display-class, and subscribe it to the buffer."
(define* new-window (subr turn-eff ((actor frame) frame (actor buffer) int int) (productof (window window) (cmds cmds)))
  (lambda (fr f b id h)
    (let ((v (make-view id (reporter-for fr) (- h 1) (extract f width))))
      (product (window (product (id id) (buffer b) (view v) (height h) (rows nil) (mode "")
                                (cursor-row 0) (cursor-column 0)))
               (cmds (list (lambda () (set-class! v display))
                           (tell b (subscribe id (lambda ((s snapshot)) (tell-latest v "snapshot" (view-snapshot s)))))))))))

"The selected window made to show buffer `b`: a new view, and the old one
unsubscribed."
(define* show-buffer (subr turn-eff ((actor frame) frame (actor buffer)) (reply frame))
  (lambda (fr f b)
    (let* ((old (selected-window f))
           (id (extract f next-id))
           (made (new-window fr f b id (extract old height)))
           (ws (loop go spin ((ws windows (extract f windows))) windows
                 (cond ((null? ws) nil)
                       ((= (extract (car ws) id) (extract old id)) (cons (extract made window) (cdr ws)))
                       (else (cons (car ws) (go (cdr ws))))))))
      (reply-with (frame-of f ws id (extract f buffers) (+ id 1) (extract f echo) (extract f prefix) (extract f mini))
                  (cons (tell (extract old buffer) (unsubscribe (extract old id))) (extract made cmds))))))

;;; ------------------------------------------------------------ frame commands

"The selected window split, the new window below showing buffer `b`,
the selected one staying selected."
(define* split-showing (subr turn-eff ((actor frame) frame (actor buffer)) (reply frame))
  (lambda (fr f b)
    (let ((old (selected-window f)))
        (if (< (quotient (extract old height) 2) 2)
            (draw (with-echo f "Window too small for splitting"))
            (let* ((id (extract f next-id))
                   (made (new-window fr f b id (quotient (extract old height) 2)))
                   (ws (loop go spin ((ws windows (extract f windows))) windows
                         (cond ((null? ws) nil)
                               ((= (extract (car ws) id) (extract old id))
                                (cons (car ws) (cons (extract made window) (cdr ws))))
                               (else (cons (car ws) (go (cdr ws)))))))
                   (laid (relayout f ws)))
              (reply-with (frame-of f (extract laid windows) (extract f selected) (extract f buffers) (+ id 1)
                                    (extract f echo) (extract f prefix) (extract f mini))
                          (append (extract made cmds) (extract laid cmds))))))))

(hide (define-frame-command (split-window) (fr f)
  (split-showing fr f (extract (selected-window f) buffer))))

(define-frame-command (other-window) (fr f)
  (let ((ws (extract f windows)))
    (letrec ((after (subr spin (windows) int)
               (lambda (l)
                 (cond ((null? l) (extract (car ws) id))
                       ((= (extract (car l) id) (extract f selected))
                        (if (null? (cdr l)) (extract (car ws) id) (extract (car (cdr l)) id)))
                       (else (after (cdr l)))))))
      (draw (frame-of f ws (after ws) (extract f buffers) (extract f next-id)
                      (extract f echo) (extract f prefix) (extract f mini))))))

(define-frame-command (delete-other-windows) (fr f)
  (let* ((keep (selected-window f))
         (gone (loop go turn-eff ((ws windows (extract f windows))) cmds
                 (cond ((null? ws) nil)
                       ((= (extract (car ws) id) (extract keep id)) (go (cdr ws)))
                       (else (cons (tell (extract (car ws) buffer) (unsubscribe (extract (car ws) id)))
                                   (go (cdr ws)))))))
         (laid (relayout f (list keep))))
    (reply-with (frame-of f (extract laid windows) (extract keep id) (extract f buffers) (extract f next-id)
                          (extract f echo) (extract f prefix) (extract f mini))
                (append gone (extract laid cmds)))))

(define-frame-command (delete-window) (fr f)
  (if (null? (cdr (extract f windows)))
      (draw (with-echo f "Attempt to delete minibuffer or sole ordinary window"))
      (let* ((gone (selected-window f))
             (ws (loop go spin ((ws windows (extract f windows))) windows
                   (cond ((null? ws) nil)
                         ((= (extract (car ws) id) (extract gone id)) (go (cdr ws)))
                         (else (cons (car ws) (go (cdr ws)))))))
             (laid (relayout f ws)))
        (reply-with (frame-of f (extract laid windows) (extract (car ws) id) (extract f buffers)
                              (extract f next-id) (extract f echo) (extract f prefix) (extract f mini))
                    (cons (tell (extract gone buffer) (unsubscribe (extract gone id))) (extract laid cmds))))))

"Two replies, one after the other: `then` of the first's frame."
(define* and-then (subr turn-eff ((actor frame) (reply frame) frame-action) (reply frame))
  (lambda (fr r then)
    (let ((r2 (then fr (extract r state))))
      (reply-with (extract r2 state) (append (extract r cmds) (extract r2 cmds))))))

"q in a list (Yank's quit-window): the selected window's buffer put last
among the buffers, and the window closed -- or, if it is the only one,
showing the buffer now first."
(define-frame-command (quit-window) (fr f)
  (let* ((b (extract (selected-window f) buffer))
         (mine (loop go spin ((bs buffer-infos (extract f buffers))) buffer-infos
                 (cond ((null? bs) nil)
                       ((same-actor? (extract (car bs) actor) b) (cons (car bs) (go (cdr bs))))
                       (else (go (cdr bs))))))
         (others (loop go spin ((bs buffer-infos (extract f buffers))) buffer-infos
                   (cond ((null? bs) nil)
                         ((same-actor? (extract (car bs) actor) b) (go (cdr bs)))
                         (else (cons (car bs) (go (cdr bs)))))))
         (f2 (frame-of f (extract f windows) (extract f selected) (append others mine) (extract f next-id)
                       (extract f echo) (extract f prefix) (extract f mini))))
    (cond ((pair? (cdr (extract f windows))) ((delete-window) fr f2))
          ((null? others) (draw f2))
          (else (show-buffer fr f2 (extract (car others) actor))))))

"The window after the selected one selected; if there is none, a new one
below it, showing its buffer."
(define-frame-command (other-window-or-split) (fr f)
  (if (null? (cdr (extract f windows)))
      (and-then fr (split-showing fr f (extract (selected-window f) buffer)) (other-window))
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
    (reply-with f (list (tell (extract win buffer) (in-buffer fr (make (max 1 (- (extract win height) 3))))))))))

"Read a string in the minibuffer, after `prompt`, starting as `initial`,
TAB completing it from `c`; then `then` of it."
(define* read-completing (subr turn-eff (frame string string completion frame-action-of-string) (reply frame))
  (lambda (f prompt initial c then)
    (draw (with-mini (with-echo f "")
                     (sum reading (product (prompt prompt) (text initial) (point (string-length initial))
                                           (then then) (complete c) (hint "")))))))

(hide (define no-completion completion (sum nothing #u)))

"Read a string in the minibuffer, after `prompt`, starting as `initial`;
then `then` of it."
(define* read-string (subr turn-eff (frame string string frame-action-of-string) (reply frame))
  (lambda (f prompt initial then) (read-completing f prompt initial no-completion then)))

(define* find-buffer (subr spin (buffer-infos string) (sumof (none unit) (found buffer-info)))
  (lambda (bs name)
    (cond ((null? bs) (sum none #u))
          ((string=? (extract (car bs) name) name) (sum found (car bs)))
          (else (find-buffer (cdr bs) name)))))

(define* find-file-buffer (subr spin (buffer-infos string) (sumof (none unit) (found buffer-info)))
  (lambda (bs file)
    (cond ((null? bs) (sum none #u))
          ((string=? (extract (car bs) file) file) (sum found (car bs)))
          (else (find-file-buffer (cdr bs) file)))))

"A name for a buffer of `base` no other has: base, base<2>, …"
(define* unique-name (subr spin (buffer-infos string) string)
  (lambda (bs base)
    (loop go spin ((n int 1)) string
      (let ((name (if (= n 1) base (string-append base "<" (int->string n) ">"))))
        (tagcase (find-buffer bs name) (none u name) (found b (go (+ n 1))))))))

"Message for the frame: buffer `b` made (a file read, a listing), to be
known by name and shown in the selected window."
(define* buffer-made (subr pure ((actor frame) string string (actor buffer)) (msg frame))
  (lambda (fr name file b)
    (lambda ((f frame))
      (let* ((f2 (frame-of f (extract f windows) (extract f selected)
                           (append (extract f buffers) (list (product (name name) (file file) (actor b))))
                           (extract f next-id) (extract f echo) (extract f prefix) (extract f mini)))
             (r (show-buffer fr f2 b)))
        (reply-with (extract r state)
                    (append (attach-syntax b name) (append (attach-flow b file) (append (index-directory-of file) (extract r cmds)))))))))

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
(define* file-text (subr (maxeff (io fs-read) spin) (string) (productof (text rope) (found bool)))
  (lambda (file)
    (tagcase (read-file file)
      (data d (tagcase (bytes->utf8 d)
                (text s (product (text (string->rope (utf8->string s))) (found #t)))
                (else y (product (text empty-rope) (found #t)))))
      (else y (product (text empty-rope) (found #f))))))

"Directory `dir` (ending in `/`) with `..` and `.` steps taken out."
(define* simplify-directory (subr spin (string) string)
  (lambda (dir)
    (letrec ((parts (subr spin (int int strings) strings)
                    ;; The names between slashes, from `i`, the current from `start`, last first.
                    (lambda (i start acc)
                      (cond ((>= i (string-length dir)) acc)
                            ((char=? (string-ref dir i) #\/)
                             (let ((p (substring dir start i)))
                               (parts (+ i 1) (+ i 1)
                                      (cond ((or (string=? p "") (string=? p ".")) acc)
                                            ((and (string=? p "..") (pair? acc) (not (string=? (car acc) ".."))) (cdr acc))
                                            (else (cons p acc))))))
                            (else (parts (+ i 1) start acc)))))
             (join (subr spin (strings string) string)
                   (lambda (l s) (if (null? l) s (join (cdr l) (string-append (car l) "/" s))))))
      (string-append (if (and (> (string-length dir) 0) (char=? (string-ref dir 0) #\/)) "/" "")
                     (join (parts 0 0 nil) "")))))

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

(define-type file-kind (sumof (file unit) (directory unit) (symlink unit) (other unit)))
(define-type file-facts (productof (kind file-kind) (size int) (modified int) (mode int)))

"The kind and permission bits of a file, as `ls -l` writes them."
(hide (define* mode-string (subr pure (file-kind int) string)
  (lambda (kind mode)
    (let ((bit (lambda ((k int) (c string)) (if (= (bitwise-and mode k) 0) "-" c))))
      (string-append (tagcase kind (file u "-") (directory u "d") (symlink u "l") (other u "?"))
                     (bit 256 "r") (bit 128 "w") (bit 64 "x") (bit 32 "r") (bit 16 "w") (bit 8 "x")
                     (bit 4 "r") (bit 2 "w") (bit 1 "x"))))))

"`s` right-aligned in `n` columns."
(hide (define* pad-left (subr spin (string int) string)
  (lambda (s n) (if (>= (string-length s) n) s (pad-left (string-append " " s) n)))))

"The listing's line for `name` in `dir` (no newline), its mark `mark`."
(hide (define* listing-line (subr (maxeff (io fs-read) spin) (string string char) string)
  (lambda (dir name mark)
    (let ((path (string-append dir name)))
      (tagcase (the (sumof (info file-facts) (failed io-error)) (file-info path))
        (info i (let ((kind (extract i kind)))
                  (string-append (char->string mark) " " (mode-string kind (extract i mode)) " "
                                 (pad-left (tagcase kind (directory u "") (else y (int->string (extract i size)))) 8) " "
                                 (utc-time-string (extract i modified)) " "
                                 name
                                 (tagcase kind
                                   (directory u (if (string=? name "..") "" "/"))
                                   (symlink u (tagcase (read-symlink path) (target t (string-append " -> " t)) (failed e "")))
                                   (else y "")))))
        (failed e (string-append (char->string mark) " " (pad-left "" (- listing-name-column 2)) name
                                 "  (" (extract e detail) ")")))))))

"The name on listing line `s`, if it has one: without a directory's `/`
or a link's ` -> target`."
(define* listing-name (subr spin (string) (sumof (none unit) (some string)))
  (lambda (s)
    (let ((n (string-length s)))
      (if (<= n listing-name-column)
          (sum none #u)
          (let* ((rest (substring s listing-name-column n))
                 (arrow (if (char=? (string-ref s 2) #\l) (string-search rest " -> " 0) -1))
                 (name (if (>= arrow 0) (substring rest 0 arrow) rest))
                 (m (string-length name)))
            (cond ((string=? name "../") (sum some ".."))
                  ((and (> m 1) (char=? (string-ref name (- m 1)) #\/)) (sum some (substring name 0 (- m 1))))
                  (else (sum some name))))))))

"The listing of directory `dir` (ending in `/`): marks kept on the names
`marks` gives them; and the line `at` is on, its first file's if it is
not there."
(define* listing-of (subr (maxeff (io fs-read) (read @pf) (alloc @pf) spin) (string (listof (productof (name string) (mark char)) acyclic) string)
                          (productof (text string) (line int)))
  (lambda (dir marks at)
    (tagcase (the (sumof (names (listof string @pf)) (failed io-error)) (list-dir dir))
      (names ns
        (letrec ((mark-of (subr spin ((listof (productof (name string) (mark char)) acyclic) string) char)
                   (lambda (ms n) (cond ((null? ms) #\space) ((string=? (extract (car ms) name) n) (extract (car ms) mark))
                                        (else (mark-of (cdr ms) n)))))
                 (go (subr (maxeff (io fs-read) (read @pf) spin) ((listof string @pf) int int) (productof (lines strings) (line int)))
                   (lambda (l i found)
                     (if (null? l) (product (lines nil) (line found))
                         (let ((rest (go (cdr l) (+ i 1) (if (string=? (car l) at) i found))))
                           (product (lines (cons (string-append (listing-line dir (car l) (mark-of marks (car l))) "\n")
                                                 (extract rest lines)))
                                    (line (extract rest line))))))))
          (let ((files (go ns 2 (if (string=? at "..") 1 -1))))
            (product (text (apply string-append
                                  (the strings (cons (string-append "  " dir ":\n" (listing-line dir ".." #\space) "\n")
                                                     (extract files lines)))))
                     (line (if (< (extract files line) 0) (if (null? ns) 1 2) (extract files line)))))))
      (failed e (product (text (string-append "  " dir ":\n  " (extract e detail) "\n")) (line 0))))))

"The listing of directory `dir`, no marks."
(define* listing-text (subr (maxeff (io fs-read) (read @pf) (alloc @pf) spin) (string) string)
  (lambda (dir) (extract (listing-of dir nil "") text)))

"Visit `file`: the buffer that visits it, shown; else, in a command, the
file read into a new buffer -- or, if it is a directory, its listing."
(define* visit-file (subr turn-eff ((actor frame) frame string) (reply frame))
  (lambda (fr f file)
    (tagcase (find-file-buffer (extract f buffers) file)
      (found info (show-buffer fr f (extract info actor)))
      (none u
        (tagcase (find-file-buffer (extract f buffers) (string-append file "/"))
          (found info (show-buffer fr f (extract info actor)))
          (none u2
            (reply-with f
                        (list (lambda ()
                                (if (tagcase (the (sumof (names (listof string @pf)) (failed io-error)) (list-dir file))
                                      (names ns #t) (failed e #f))
                                    (let* ((dir (simplify-directory (string-append file "/")))
                                           (name (string-append (base-name (substring dir 0 (- (string-length dir) 1))) "/"))
                                           (t (string->rope (listing-text dir)))
                                           ;; Point at the first name after `../`.
                                           (b (spawn-actor name (with-point (new-buffer name dir t)
                                                                            (min (rope-line-end t (min 2 (- (rope-line-count t) 1)))
                                                                                 (+ listing-name-column (rope-line-start t (min 2 (- (rope-line-count t) 1)))))))))
                                      (tell! fr (buffer-made fr name dir b)))
                                    (let* ((name (unique-name (extract f buffers) (base-name file)))
                                           (got (file-text file))
                                           (b (spawn-actor name (new-buffer name file (extract got text)))))
                                      (begin
                                        (tell! fr (buffer-made fr name file b))
                                        (if (extract got found) #u (tell! fr (echo "(New file)")))))))))))))))

(define-frame-command (find-file) (fr f)
  (let ((dir (let ((b (selected-window f)))
               (loop dir-of spin ((bs buffer-infos (extract f buffers))) string
                 (cond ((null? bs) "")
                       ((same-actor? (extract (car bs) actor) (extract b buffer))
                        (directory-of (extract (car bs) file)))
                       (else (dir-of (cdr bs))))))))
    (read-completing f "Find file: " dir (sum files #u)
                 (lambda ((fr (actor frame)) (f frame) (typed string))
                   (let* ((file (expand-file-name typed dir))
                          (n (string-length file)))
                     ;; A directory's name with or without its last `/`.
                     (visit-file fr f (if (and (> n 1) (char=? (string-ref file (- n 1)) #\/))
                                          (substring file 0 (- n 1))
                                          file)))))))

(define-frame-command (switch-to-buffer) (fr f)
  (let* ((current (extract (selected-window f) buffer))
         (other (loop go spin ((bs buffer-infos (extract f buffers))) string
                  (cond ((null? bs) "")
                        ((same-actor? (extract (car bs) actor) current) (go (cdr bs)))
                        (else (extract (car bs) name))))))
    (read-completing f (string-append "Switch to buffer" (if (string=? other "") "" (string-append " (default " other ")")) ": ")
                 ""
                 (sum names (loop go spin ((bs buffer-infos (extract f buffers))) strings
                              (if (null? bs) nil (cons (extract (car bs) name) (go (cdr bs))))))
                 (lambda ((fr (actor frame)) (f frame) (name string))
                   (let ((name (if (string=? name "") other name)))
                     (tagcase (find-buffer (extract f buffers) name)
                       (found info (show-buffer fr f (extract info actor)))
                       (none u
                         (let ((b (spawn-actor name (new-buffer name "" empty-rope))))
                           (reply-with f (list (lambda () (tell! fr (buffer-made fr name "" b)))))))))))))

"Message for a buffer: its text replaced, as one change."
(define* replace-text (subr pure (rope) (msg buffer))
  (lambda (t)
    (lambda ((b buffer))
      (let ((b2 (buffer-of b t 0 -1 (+ 1 (extract b revision)) #f (extract b undo) (extract b subscribers))))
        (reply-with b2 (notify b2))))))

"*Buffer List*: each buffer's name, whether modified, and its file."
(define* list-buffers (subr (maxeff (read @globals) spin) () frame-action) (lambda () (list-buffers-saving nil)))

"*Buffer List*, with the buffers `saving` (being saved now, by x in it)
shown as not modified."
(define-frame-command (list-buffers-saving (saving (listof (actor buffer) acyclic))) (fr f)
  (let* ((lines (loop go turn-eff ((bs buffer-infos (extract f buffers))) strings
                  (if (null? bs)
                      nil
                      (let* ((info (car bs))
                             (st (actor-state (extract info actor)))
                             (name (extract info name)))
                        (cons (string-append (if (and (extract st modified)
                                                      (not (member? (extract info actor) saving same-actor?)))
                                                 " * " "   ")
                                             name
                                             (if (< (string-length name) 24)
                                                 (substring "                        " 0 (- 24 (string-length name)))
                                                 " ")
                                             (let ((size (int->string (rope-length (extract st text)))))
                                               (string-append size (if (< (string-length size) 8)
                                                                       (substring "        " 0 (- 8 (string-length size)))
                                                                       " ")))
                                             (extract info file) "\n")
                              (go (cdr bs)))))))
         (text (string->rope (apply string-append (the strings (cons " M Name                    Size    File\n" lines)))))
         (name "*Buffer List*"))
    (tagcase (find-buffer (extract f buffers) name)
      (found info (reply-with f (list (tell (extract info actor) (replace-text text))
                                      (tell fr (lambda ((f frame)) (show-buffer fr f (extract info actor)))))))
      (none u (let ((b (spawn-actor name (new-buffer name "" text))))
                (reply-with f (list (lambda () (tell! fr (buffer-made fr name "" b))))))))))

"C-x C-c: the editor ended -- after asking, if a buffer visiting a file
has changes not saved."
(hide (define-frame-command (save-buffers-kill-editor) (fr f)
  (let ((unsaved (loop go turn-eff ((bs buffer-infos (extract f buffers))) strings
                   (cond ((null? bs) nil)
                         ((and (not (string=? (extract (car bs) file) ""))
                               (extract (actor-state (extract (car bs) actor)) modified))
                          (cons (extract (car bs) name) (go (cdr bs))))
                         (else (go (cdr bs)))))))
    (if (null? unsaved)
        (reply-with f (list (lambda () (set running #f))))
        (read-string f (string-append "Modified buffers exist (" (car unsaved)
                                      (if (pair? (cdr unsaved)) ", …" "") "); exit anyway? (yes or no) ")
                     ""
                     (lambda ((fr (actor frame)) (f frame) (answer string))
                       (if (string=? answer "yes")
                           (reply-with f (list (lambda () (set running #f))))
                           (draw (with-echo f "")))))))))

;;; ------------------------------------------------------------ definitions

"Where M-. has been from, newest first: a buffer and its point, for M-,."
(define-type place (productof (buffer (actor buffer)) (point int)))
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
(define* find-definition (subr turn-eff (frame (actor buffer) string) (sumof (none unit) (found place)))
  (lambda (f current name)
    (letrec ((in (subr spin (definitions) int)
               (lambda (ds) (cond ((null? ds) -1)
                                  ((string=? (extract (car ds) name) name) (extract (car ds) start))
                                  (else (in (cdr ds))))))
             (look (subr turn-eff ((actor buffer)) int)
               (lambda (b) (in (extract (extract (actor-state b) annotation) definitions))))
             (others (subr turn-eff (buffer-infos) (sumof (none unit) (found place)))
               (lambda (bs)
                 (if (null? bs)
                     (sum none #u)
                     (let ((at (look (extract (car bs) actor))))
                       (if (>= at 0)
                           (sum found (product (buffer (extract (car bs) actor)) (point at)))
                           (others (cdr bs))))))))
      (let ((here (look current)))
        (if (>= here 0)
            (sum found (product (buffer current) (point here)))
            (others (extract f buffers)))))))

"Go to place `pl`: its buffer shown in the selected window (if it is not),
and point there."
(define* go-to-place (subr turn-eff ((actor frame) frame place) (reply frame))
  (lambda (fr f pl)
    (let* ((b (extract pl buffer))
           (r (if (same-actor? b (extract (selected-window f) buffer)) (same f) (show-buffer fr f b))))
      (reply-with (extract r state)
                  (append (extract r cmds) (list (tell b (in-buffer fr (goto-position (extract pl point))))))))))

"Where Fixpt's built-in module files are, from the editor's directory:
`fx26:name` is this directory's `name`."
(define fixpt-sources string "../fixpt/crates/fixpt-fx26/src/")

"The file a `load-module` in `from` names as `f`: a built-in one in Fixpt's
sources, another beside `from`."
(hide (define* linked-file (subr spin (string string) string)
  (lambda (from f)
    (if (and (> (string-length f) 5) (string=? (substring f 0 5) "fx26:"))
        (string-append fixpt-sources (substring f 5 (string-length f)))
        (string-append (directory-of from) f)))))

(hide (define* definition-in (subr spin (definitions string) int)
  (lambda (ds name)
    (cond ((null? ds) -1)
          ((string=? (extract (car ds) name) name) (extract (car ds) start))
          (else (definition-in (cdr ds) name))))))

"Visit `file` at the definition of `name` there (its start if there is
none): in the buffer that visits it, or, read and analysed in a command,
in a new one."
(hide (define* visit-definition (subr turn-eff ((actor frame) frame string string) (reply frame))
  (lambda (fr f file name)
    (tagcase (find-file-buffer (extract f buffers) file)
      (found info
        (let ((st (actor-state (extract info actor))))
          (go-to-place fr f (product (buffer (extract info actor))
                                     (point (max 0 (definition-in (extract (extract st annotation) definitions) name)))))))
      (none u
        (let ((bname (unique-name (extract f buffers) (base-name file))))
          (reply-with f
                      (list (lambda ()
                              (let* ((got (file-text file))
                                     (at (if (extract got found)
                                             (definition-in (extract (analyze (rope->string (extract got text)) 0) definitions) name)
                                             -1))
                                     (b (spawn-actor bname (new-buffer bname file (extract got text)))))
                                (begin
                                  (tell! fr (buffer-made fr bname file b))
                                  (tell! b (in-buffer fr (goto-position (max 0 at))))
                                  (if (extract got found) #u
                                      (tell! fr (echo (string-append "No file " file)))))))))))))))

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
      (let ((r (tagcase (find-file-buffer (extract f buffers) file)
                 (found info (go-to-place fr f (product (buffer (extract info actor)) (point at))))
                 (none u (let* ((bname (unique-name (extract f buffers) (base-name file)))
                                (b (spawn-actor bname (with-point (new-buffer bname file t) at))))
                           (reply-with f (list (lambda () (tell! fr (buffer-made fr bname file b))))))))))
        (reply-with (extract r state) (cons (lambda () (set places (cons from (get places)))) (extract r cmds))))))))

"Where FX-26's own documents are, from the editor's directory."
(define fixpt-docs string "../fixpt/docs/")

"File `file`, read: its text, and where in it the first of `needles` is
found, at the start of its line; -1 if none is, or the file is not."
(hide (define* place-in-file (subr (maxeff (io fs-read) spin) (string strings) (productof (text rope) (at int)))
  (lambda (file needles)
    (let* ((got (file-text file))
           (t (extract got text))
           (s (rope->string t))
           (at (loop go spin ((ns strings needles)) int
                 (if (null? ns) -1
                     (let ((k (string-search s (car ns) 0))) (if (>= k 0) k (go (cdr ns))))))))
      (product (text t) (at (if (< at 0) -1 (rope-line-start t (rope-line-of t at)))))))))

"M-. on a name the program does not define, read in a command. A special
form or type syntax of FX-26: its production in Fixpt's grammar
(fx26-grammar.md) visited. One of FX-26's standard names: its row in
fx26.md's tables, else its entry in Fixpt's table of them (standard.rs,
where the checker learns their types), visited, and its type said. Else
that no definition was found. M-, comes back to `from`."
(hide (define* say-standard (subr pure ((actor frame) string place) cmd)
  (lambda (fr name from)
    (lambda ()
      (let ((kind (cond ((member? name special-forms string=?) "a special form")
                        ((member? name type-syntax string=?) "type syntax")
                        (else ""))))
        (if (not (string=? kind ""))
            (let* ((file (string-append fixpt-docs "fx26-grammar.md"))
                   (p (place-in-file file (list (string-append "\"(\" \"" name "\"") (string-append "\"" name "\"")))))
              (begin
                (if (>= (extract p at) 0) (tell! fr (visited-at fr file (extract p at) (extract p text) from)) #u)
                (tell! fr (echo (string-append name " is " kind " of FX-26"
                                               (if (>= (extract p at) 0) ": its grammar (M-, goes back)" ", so has no definition here"))))))
            (let* ((std-file (string-append fixpt-sources "standard.rs"))
                   (std (place-in-file std-file (list (string-append "(\"" name "\", \""))))
                   (s (rope->string (extract std text)))
                   (key (string-append "(\"" name "\", \""))
                   (k (string-search s key 0))
                   (e (if (< k 0) -1 (string-search s "\")," (+ k (string-length key)))))
                   (type (if (< e 0) "" (substring s (+ k (string-length key)) e)))
                   (doc-file (string-append fixpt-docs "fx26.md"))
                   (doc (place-in-file doc-file (list (string-append "| `" name "` ") (string-append "| `" name "`|")))))
              (cond ((>= (extract doc at) 0)
                     (begin (tell! fr (visited-at fr doc-file (extract doc at) (extract doc text) from))
                            (tell! fr (echo (string-append name " is built in to FX-26"
                                                           (if (string=? type "") "" (string-append ": " type)))))))
                    ((>= (extract std at) 0)
                     (begin (tell! fr (visited-at fr std-file (extract std at) (extract std text) from))
                            (tell! fr (echo (string-append name " is built in to FX-26: " type)))))
                    (else (tell! fr (echo (string-append "No definition of " name " found"))))))))))))

"Go to place `pl`; or, if a name imported from a file is there, on to its
definition in that file."
(hide (define* land (subr turn-eff ((actor frame) frame place) (reply frame))
  (lambda (fr f pl)
    (let* ((st (actor-state (extract pl buffer)))
           (lk (loop go spin ((ls links (extract (extract st annotation) links))) string
                 (cond ((null? ls) "")
                       ((= (extract (car ls) start) (extract pl point)) (extract (car ls) file))
                       (else (go (cdr ls)))))))
      (if (string=? lk "")
          (go-to-place fr f pl)
          (visit-definition fr f (linked-file (extract st file) lk) (symbol-at (extract st text) (+ 1 (extract pl point)))))))))

"What M-. says of a name a Scheme buffer defines nowhere (scheme.fx sets
it: what s7st knows of it)."
(define scheme-no-definition (ref (listof (subr pure ((actor frame) string) cmd) acyclic) @ed) (new nil))

"Where the symbol point is in or just after starts, in `t`."
(hide (define* symbol-start (subr spin (rope int) int)
  (lambda (t p) (if (and (> p 0) (symbol-char? (rope-ref t (- p 1)))) (symbol-start t (- p 1)) p))))

"The string literal point is in, on its line, in `t`: its text, or \"\"
if point is in none."
(hide (define* string-at (subr spin (rope int) string)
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
              (else (go (+ j 1) open))))))))

"Whether string `s` names a file M-. may visit: an FX-26, Scheme or
Markdown file, or one of Fixpt's (`fx26:`)."
(hide (define* file-name? (subr spin (string) bool)
  (lambda (s)
    (let ((n (string-length s))
          (ends (lambda ((x string)) (and (>= (string-length s) (string-length x))
                                          (string=? (substring s (- (string-length s) (string-length x)) (string-length s)) x)))))
      (and (> n 0) (not (char-in? #\space s))
           (or (ends ".fx") (ends ".scm") (ends ".sld") (ends ".md") (string-prefix? "fx26:" s)))))))

"The file the module named `m` is loaded from, as a link of a buffer's or
of the index says it (resolve.fx's `import-links`), resolved from the
file that names it; \"\" if none says. This buffer first."
(hide (define* module-file (subr turn-eff (frame (actor buffer) string) string)
  (lambda (f current m)
    (let ((in (lambda ((b (actor buffer)))
                (let ((st (actor-state b)))
                  (loop go spin ((ls links (extract (extract st annotation) links))) string
                    (cond ((null? ls) "")
                          ((string=? (extract (car ls) name) m) (linked-file (extract st file) (extract (car ls) file)))
                          (else (go (cdr ls)))))))))
      (let ((here (in current)))
        (if (not (string=? here "")) here
            (let ((other (loop go turn-eff ((bs buffer-infos (extract f buffers))) string
                           (if (null? bs) ""
                               (let ((x (in (extract (car bs) actor)))) (if (string=? x "") (go (cdr bs)) x))))))
              (if (not (string=? other "")) other
                  (tagcase (index-lookup m)
                    (found hit (if (string=? (extract hit link) "") "" (linked-file (extract hit file) (extract hit link))))
                    (none u ""))))))))))

"M-.: the definition of the name at point. A file named in a string (a
`load-module`'s), visited. In `m::x`, `x` in the file module `m` is loaded
from, or, point in `m`, that file. Else the name's binder in this text, if
it is here; else a definition in a buffer, else in the index; through an
`import`, or a module's name, on to the file it comes from; else a
standard name's documentation (`say-standard`)."
(hide (define-frame-command (find-definition-at-point) (fr f)
  (let* ((current (extract (selected-window f) buffer))
         (st (actor-state current))
         (name (symbol-at (extract st text) (extract st point)))
         (bound (tagcase (reference-at st) (found r (extract r binder-start)) (none u -1)))
         (from (lambda ((r (reply frame)))
                 ;; Where M-. was from, kept for M-,.
                 (reply-with (extract r state)
                             (cons (lambda () (set places (cons (product (buffer current) (point (extract st point)))
                                                                (get places))))
                                   (extract r cmds))))))
    (cond
      ((file-name? (string-at (extract st text) (extract st point)))
       (let ((file (linked-file (extract st file) (string-at (extract st text) (extract st point)))))
         (from (visit-definition fr f file ""))))
      ((string=? name "") (draw (with-echo f "No name at point")))
      ((>= (string-search name "::" 0) 0)
       (let* ((k (string-search name "::" 0))
              (in-module (<= (- (extract st point) (symbol-start (extract st text) (extract st point))) k))
              (m (substring name 0 k))
              (x (substring name (+ k 2) (string-length name)))
              (file (module-file f current m)))
         (cond ((string=? file "") (draw (with-echo f (string-append "No file found for module " m))))
               (in-module (from (visit-definition fr f file "")))
               (else (from (visit-definition fr f file x))))))
      ((>= bound 0) (from (land fr f (product (buffer current) (point bound)))))
      (else
       (tagcase (find-definition f current name)
         (found pl (from (land fr f pl)))
         (none u
           (tagcase (index-lookup name)
             (found hit
               (from (visit-definition fr f
                                       (if (string=? (extract hit link) "")
                                           (extract hit file)
                                           (linked-file (extract hit file) (extract hit link)))
                                       name)))
             (none u2 (reply-with f (list (if (and (string=? (extract st kind) "<scheme>") (pair? (get scheme-no-definition)))
                                              ((car (get scheme-no-definition)) fr name)
                                              (say-standard fr name (product (buffer current) (point (extract st point))))))))))))))))

"M-,: back to where the last M-. was from."
(hide (define-frame-command (pop-definition) (fr f)
  (let ((ps (get places)))
    (if (null? ps)
        (draw (with-echo f "No previous location"))
        (let ((r (go-to-place fr f (car ps))))
          (reply-with (extract r state) (cons (lambda () (set places (cdr (get places)))) (extract r cmds))))))))

;;; ------------------------------------------------------------ searching

"Message for the frame: the search's prompt, or that it is over."
(hide (define* isearch-status (subr pure ((sumof (prompt string) (over unit))) (msg frame))
  (lambda (st)
    (lambda ((f frame))
      (tagcase (extract f mini)
        (searching i (tagcase st
                       (prompt p (draw (with-mini f (sum searching (isearch-but i (prompt p))))))
                       (over u (draw (with-mini f no-mini)))))
        (else y (same f)))))))

(hide (define* search-reporter (subr pure ((actor frame)) search-report)
  (lambda (fr) (lambda ((st (sumof (prompt string) (over unit)))) (tell fr (isearch-status st))))))

"C-s, C-r: a search begun, in the selected window's buffer; C-M-s, C-M-r,
one for a regexp."
(define-frame-command (isearch (forward bool) (regexp bool)) (fr f)
  (let ((r (draw (with-mini (with-echo f "")
                            (sum searching (product (prompt (string-append (if regexp "Regexp I-search" "I-search")
                                                                           (if forward ": " " backward: ")))
                                                    (esc #f)))))))
    (reply-with (extract r state)
                (cons (tell (extract (selected-window f) buffer) (in-buffer fr (isearch-begin forward regexp (search-reporter fr))))
                      (extract r cmds)))))

;;; ------------------------------------------------------------ commands by name, and keys

"Message for buffer `self`: its text written to its file, in a command;
then the buffer marked saved and the frame told so -- or, if the write
failed, told why, and the buffer left modified."
(define* save-buffer-to (subr pure ((actor frame) (actor buffer)) (msg buffer))
  (lambda (fr self)
    (lambda ((b buffer))
      (let ((file (extract b file)) (rev (extract b revision)) (text (rope->string (extract b text))))
        (if (string=? file "")
            (reply-with b (list (tell fr (echo "This buffer has no file"))))
            (reply-with b (list (lambda ()
                                  (tagcase (write-file file (utf8->bytes (string->utf8 text)))
                                    (done u (begin (tell! self (marked-saved rev))
                                              (tell! fr (echo (string-append "Wrote " file)))))
                                    (failed e (tell! fr (echo (string-append "Could not write " file ": "
                                                                             (extract e detail))))))))))))))

"C-x C-s: the selected buffer saved."
(define-frame-command (save-buffer) (fr f)
  (let ((b (extract (selected-window f) buffer))) (reply-with f (list (tell b (save-buffer-to fr b))))))

(define-type named (productof (name string) (action action)))
"Commands and keys that files after this one add (`define-command!`,
`define-key!`), looked up after the built-in ones: how the editor is
extended, as Emacs's is, by tables it consults each time."
(define more-commands (ref (listof named acyclic) @ed) (new nil))
(define more-keys (ref (listof (productof (keys string) (command string)) acyclic) @ed) (new nil))
"Keys bound in buffers of one name only (*xref*'s RET), or of one kind
(its `kind`, from its file: base.fx's `file-kind`), looked up first."
(define buffer-keys (ref (listof (productof (buffer string) (keys string) (command string)) acyclic) @ed) (new nil))

"What C-h k does with the keys it read (as `keys->string` writes them)
and the name of their command (\"\": none): help.fx makes it show a
description; until then, the echo area says the name."
(define key-describer (ref (subr pure (string string) frame-action) @ed)
  (new (lambda ((ks string) (name string))
         (frame-lambda (fr f)
           (draw (with-echo f (if (string=? name "") (string-append ks " is undefined")
                                  (string-append ks " runs the command " name))))))))

(hide (define* buffer-command (subr pure (string command) named)
  (lambda (name c) (product (name name) (action (sum on-buffer c))))))
(hide (define* frame-command (subr pure (string frame-action) named)
  (lambda (name g) (product (name name) (action (sum on-frame g))))))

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
            (buffer-command "newline" (newline-and-indent))
            (buffer-command "indent-for-tab-command" (indent-for-tab))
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
            (frame-command "xref-find-definitions" (find-definition-at-point))
            (frame-command "xref-go-back" (pop-definition))
            (buffer-command "xref-mark-references" (show-uses))
            (buffer-command "next-use" (next-mark 1))
            (buffer-command "previous-use" (next-mark -1))
            (frame-command "find-file" (find-file))
            (frame-command "switch-to-buffer" (switch-to-buffer))
            (frame-command "list-buffers" (list-buffers))
            (frame-command "split-window-below" (split-window))
            (frame-command "other-window" (other-window))
            (frame-command "delete-other-windows" (delete-other-windows))
            (frame-command "delete-window" (delete-window))
            (frame-command "execute-extended-command" (execute-extended-command))
            (frame-command "save-buffers-kill-terminal" (save-buffers-kill-editor)))))

  (command-named (->* (string) (sumof (none unit) (found action)))
    (lambda (name)
      (loop go spin ((cs (listof named acyclic) (append (commands) (get more-commands)))) (sumof (none unit) (found action))
        (cond ((null? cs) (sum none #u))
              ((string=? (extract (car cs) name) name) (sum found (extract (car cs) action)))
              (else (go (cdr cs)))))))
  (execute-extended-command (subr (maxeff (read @globals) spin) () frame-action)
    (lambda ()
      (frame-lambda (fr f)
        (read-completing f "M-x " ""
                     (sum names (loop go spin ((cs (listof named acyclic) (append (commands) (get more-commands)))) strings
                                  (if (null? cs) nil (cons (extract (car cs) name) (go (cdr cs))))))
                     (lambda ((fr (actor frame)) (f frame) (name string))
                       (tagcase (command-named name)
                         (found a (run-action fr f a))
                         (none u (draw (with-echo f (string-append "No command named " name)))))))))))

"The global keymap: key sequences, as `keys->string` writes them, and the
names of their commands."
(define keymap (listof (productof (keys string) (command string)) acyclic)
  (list (product (keys "C-f") (command "forward-char")) (product (keys "<right>") (command "forward-char"))
        (product (keys "C-b") (command "backward-char")) (product (keys "<left>") (command "backward-char"))
        (product (keys "C-n") (command "next-line")) (product (keys "<down>") (command "next-line"))
        (product (keys "C-p") (command "previous-line")) (product (keys "<up>") (command "previous-line"))
        (product (keys "C-a") (command "move-beginning-of-line")) (product (keys "<home>") (command "move-beginning-of-line"))
        (product (keys "C-e") (command "move-end-of-line")) (product (keys "<end>") (command "move-end-of-line"))
        (product (keys "M-f") (command "forward-word")) (product (keys "M-b") (command "backward-word"))
        (product (keys "M-<") (command "beginning-of-buffer")) (product (keys "M->") (command "end-of-buffer"))
        (product (keys "C-v") (command "scroll-up-command")) (product (keys "<next>") (command "scroll-up-command"))
        (product (keys "M-v") (command "scroll-down-command")) (product (keys "<prior>") (command "scroll-down-command"))
        (product (keys "DEL") (command "delete-backward-char"))
        (product (keys "C-d") (command "delete-char")) (product (keys "<delete>") (command "delete-char"))
        (product (keys "RET") (command "newline")) (product (keys "TAB") (command "indent-for-tab-command"))
        (product (keys "C-SPC") (command "set-mark-command"))
        (product (keys "C-x C-x") (command "exchange-point-and-mark"))
        (product (keys "C-w") (command "kill-region")) (product (keys "M-w") (command "kill-ring-save"))
        (product (keys "C-k") (command "kill-line")) (product (keys "C-y") (command "yank")) (product (keys "M-y") (command "yank-pop"))
        (product (keys "C-_") (command "undo")) (product (keys "C-/") (command "undo"))
        (product (keys "C-x u") (command "undo"))
        (product (keys "C-g") (command "keyboard-quit"))
        (product (keys "M-.") (command "xref-find-definitions")) (product (keys "M-,") (command "xref-go-back"))
        (product (keys "M-n") (command "next-use")) (product (keys "M-p") (command "previous-use"))
        (product (keys "C-s") (command "isearch-forward")) (product (keys "C-r") (command "isearch-backward"))
        (product (keys "C-M-s") (command "isearch-forward-regexp")) (product (keys "C-M-r") (command "isearch-backward-regexp"))
        (product (keys "C-x C-s") (command "save-buffer"))
        (product (keys "C-x C-f") (command "find-file"))
        (product (keys "C-x b") (command "switch-to-buffer"))
        (product (keys "C-x C-b") (command "list-buffers"))
        (product (keys "C-x 2") (command "split-window-below"))
        (product (keys "C-x o") (command "other-window"))
        (product (keys "C-x 1") (command "delete-other-windows"))
        (product (keys "C-x 0") (command "delete-window"))
        (product (keys "M-x") (command "execute-extended-command"))
        (product (keys "C-x C-c") (command "save-buffers-kill-terminal"))
        (product (keys "C-c !") (command "fail-on-purpose"))))

"Paredit's keys, while M-x paredit-mode has it on."
(hide (define paredit-keys (listof (productof (keys string) (command string)) acyclic)
  (list (product (keys "(") (command "paredit-open-round"))
        (product (keys ")") (command "paredit-close-round"))
        (product (keys "\"") (command "paredit-doublequote"))
        (product (keys "DEL") (command "paredit-backward-delete"))
        (product (keys "C-d") (command "paredit-forward-delete"))
        (product (keys "C-k") (command "paredit-kill")))))

"The prefixes: key sequences that are the start of longer bindings."
(define prefixes strings (list "C-x" "C-c" "M-g" "C-h" "ESC" "C-x ESC" "C-c ESC" "C-h ESC"))

"The name of the command `ks` is bound to in buffer `buffer-name`, or \"\"."
(define* binding-name (subr (maxeff (read @ed) spin) (keys string string) string)
  (lambda (ks buffer-name kind)
    (let ((s (keys->string ks)))
      (letrec ((bound (subr spin ((listof (productof (keys string) (command string)) acyclic)) string)
                 (lambda (m) (cond ((null? m) "")
                                   ((string=? (extract (car m) keys) s) (extract (car m) command))
                                   (else (bound (cdr m)))))))
        (let ((n (loop local spin ((m (listof (productof (buffer string) (keys string) (command string)) acyclic) (get buffer-keys))) string
                   (cond ((null? m) "")
                         ((and (or (string=? (extract (car m) buffer) buffer-name)
                                   (string=? (extract (car m) buffer) kind))
                               (string=? (extract (car m) keys) s))
                          (extract (car m) command))
                         (else (local (cdr m)))))))
          (cond ((not (string=? n "")) n)
                ;; Paredit's keys, while it is on, in FX-26 and Scheme buffers.
                ((and (get paredit-on) (or (string=? kind "<fx26>") (string=? kind "<scheme>"))
                      (not (string=? (bound paredit-keys) "")))
                 (bound paredit-keys))
                ((not (string=? (bound keymap) "")) (bound keymap))
                (else (bound (get more-keys)))))))))

"What `ks` does: a command, more keys to come, or nothing."
(define* binding (subr (maxeff (read @ed) spin) (keys string string) (sumof (command action) (prefix unit) (undefined unit)))
  (lambda (ks buffer-name kind)
    (let ((s (keys->string ks)) (name (binding-name ks buffer-name kind)))
      (letrec ((prefix? (subr spin (strings) bool)
                 (lambda (ps) (and (pair? ps) (or (string=? (car ps) s) (prefix? (cdr ps)))))))
        (cond ((not (string=? name ""))
               (tagcase (command-named name) (found a (sum command a)) (none u (sum undefined #u))))
              ((prefix? prefixes) (sum prefix #u))
              ((and (pair? ks) (null? (cdr ks)))
               (typecase (car ks)
                 (char c (sum command (sum on-buffer (self-insert c))))
                 (else y (sum undefined #u))))
              (else (sum undefined #u)))))))

;;; ------------------------------------------------------------ keys

"`m` with text `t`, point at `q`, and hint `h`."
(hide (define* mini-with (subr pure (minibuffer string int string) minibuffer)
  (lambda (m t q h)
    (minibuffer-but m (text t) (point q) (hint h)))))

"TAB on `typed`, among `names`: the longest start that all the names
starting with it share, and what to say after it -- nothing, or no
match, the sole completion, or the names it could be."
(hide (define* complete-among (subr spin (string strings) (productof (text string) (hint string)))
  (lambda (typed names)
    (let ((ms (loop go spin ((l strings names)) strings
                (cond ((null? l) nil)
                      ((string-prefix? typed (car l)) (cons (car l) (go (cdr l))))
                      (else (go (cdr l)))))))
      (if (null? ms)
          (product (text typed) (hint " [No match]"))
          (let ((shared (loop common spin ((pre string (car ms)) (l strings (cdr ms))) string
                          (if (null? l) pre
                              (let ((s (car l)))
                                (letrec ((upto (subr spin (int) int)
                                           (lambda (i) (if (and (< i (string-length pre)) (< i (string-length s))
                                                                (char=? (string-ref pre i) (string-ref s i)))
                                                           (upto (+ i 1)) i))))
                                  (common (substring pre 0 (upto 0)) (cdr l))))))))
            (cond ((> (string-length shared) (string-length typed)) (product (text shared) (hint "")))
                  ((null? (cdr ms)) (product (text typed) (hint " [Sole completion]")))
                  (else (product (text typed)
                                 (hint (string-append " {" (loop join spin ((l strings ms)) string
                                                             (if (null? (cdr l)) (car l)
                                                                 (string-append (car l) " | " (join (cdr l)))))
                                                      "}")))))))))))

"Message for the frame: TAB's completion of `typed` in the minibuffer,
`text` and `hint`, if it still reads `typed`."
(hide (define* mini-completed (subr pure (string string string) (msg frame))
  (lambda (typed text hint)
    (lambda ((f frame))
      (tagcase (extract f mini)
        (reading m (if (string=? (extract m text) typed)
                       (draw (with-mini f (sum reading (mini-with m text (string-length text) hint))))
                       (same f)))
        (else y (same f)))))))

"TAB on file name `typed`: completed among the names in its directory,
in a command; a sole completion that is a directory gets a `/`."
(hide (define* complete-file (subr pure ((actor frame) string) cmd)
  (lambda (fr typed)
    (lambda ()
      (let* ((dir (directory-of typed))
             (base (substring typed (string-length dir) (string-length typed)))
             (names (tagcase (the (sumof (names (listof string @pf)) (failed io-error)) (list-dir (if (string=? dir "") "." dir)))
                      (names ns (letrec ((copy (->* ((listof string @pf)) strings)
                                           (lambda (l) (if (null? l) nil (cons (car l) (copy (cdr l)))))))
                                  (copy ns)))
                      (failed e nil)))
             (c (complete-among base names))
             (text (string-append dir (extract c text)))
             (dir? (and (member? (extract c text) names string=?)
                        (tagcase (the (sumof (names (listof string @pf)) (failed io-error)) (list-dir text))
                          (names ns #t) (failed e #f)))))
        (tell! fr (mini-completed typed (if dir? (string-append text "/") text)
                                  (if dir? "" (extract c hint)))))))))

"A key typed while the minibuffer reads."
(hide (define* minibuffer-key (subr turn-eff ((actor frame) frame minibuffer key) (reply frame))
  (lambda (fr f m k)
    (let* ((text (extract m text)) (p (extract m point)) (n (string-length text))
           (edit (lambda ((t string) (q int)) (draw (with-mini f (sum reading (mini-with m t q ""))))))
           (name (key->string k)))
      (typecase k
        (char c (edit (string-append (substring text 0 p) (char->string c) (substring text p n)) (+ p 1)))
        (else y
          (case name
            (("RET") ((extract m then) fr (with-mini f no-mini) text))
            (("C-g") (draw (with-echo (with-mini f no-mini) "Quit")))
            (("DEL") (if (= p 0) (same f) (edit (string-append (substring text 0 (- p 1)) (substring text p n)) (- p 1))))
            (("C-d") (if (= p n) (same f) (edit (string-append (substring text 0 p) (substring text (+ p 1) n)) p)))
            (("C-a" "<home>") (edit text 0))
            (("C-e" "<end>") (edit text n))
            (("C-b" "<left>") (edit text (max 0 (- p 1))))
            (("C-f" "<right>") (edit text (min n (+ p 1))))
            (("C-k") (edit (substring text 0 p) p))
            (("TAB")
             (tagcase (extract m complete)
               (nothing u (same f))
               (files u (reply-with f (list (complete-file fr text))))
               (names ns (let ((c (complete-among text ns)))
                           (draw (with-mini f (sum reading (mini-with m (extract c text) (string-length (extract c text))
                                                                      (extract c hint)))))))))
            (else (same f)))))))))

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
    (let* ((ks (keys-then (extract f prefix) k))
           (cleared (with-echo (with-prefix f nil) ""))
           (bst (actor-state (extract (selected-window f) buffer)))
           (bname (extract bst name))
           (bkind (extract bst kind)))
      (if (describing? ks)
          (let* ((rest (cdr (cdr ks)))
                 (describe (lambda ((name string))
                             (run-action fr cleared (sum on-frame ((get key-describer) (keys->string rest) name))))))
            (tagcase (binding rest bname bkind)
              (prefix u (draw (with-echo (with-prefix f ks) (string-append "Describe key: " (keys->string rest) "-"))))
              (command a (let ((n (binding-name rest bname bkind)))
                           (describe (if (string=? n "") "self-insert-command" n))))
              (undefined u (describe ""))))
        (tagcase (binding ks bname bkind)
          (command a (let ((r (run-action fr cleared a)))
                       ;; The echo area cleared, and shown so, if it said something.
                       (if (string=? (extract f echo) "")
                           r
                           (reply-with (extract r state)
                                       (append (extract r cmds) (extract (draw (extract r state)) cmds))))))
          (prefix u (draw (with-echo (with-prefix f ks) (string-append (keys->string ks) "-"))))
          (undefined u (draw (with-echo (with-prefix f nil)
                                        (string-append (keys->string ks) " is undefined")))))))))

"A key typed while searching: one the search takes, told to the buffer;
RET, the search ended; any other, the search ended, and then the key does
what it does."
(hide (define* isearch-key (subr turn-eff ((actor frame) frame isearch key) (reply frame))
  (lambda (fr f i k0)
    (let* ((k (if (extract i esc) (meta-key k0) k0))
           (f (if (extract i esc) (with-mini f (sum searching (isearch-but i (esc #f)))) f))
           (b (extract (selected-window f) buffer))
           (report (search-reporter fr))
           (take (lambda ((sk search-key)) (reply-with f (list (tell b (in-buffer fr (isearch-key-in sk report)))))))
           (leave (lambda ()
                    (let ((r (draw (with-mini f no-mini))))
                      (reply-with (extract r state) (cons (tell b (in-buffer fr (isearch-exit report))) (extract r cmds)))))))
      (typecase k
        (char c (take (sum add (char->string c))))
        (else y
          (case (key->string k)
            (("TAB") (take (sum add "\t")))
            (("C-s" "C-M-s") (take (sum again #t)))
            (("C-r" "C-M-r") (take (sum again #f)))
            (("M-r") (take (sum toggle-regexp #u)))
            (("ESC") (same (with-mini f (sum searching (isearch-but i (esc #t))))))
            (("DEL") (take (sum back #u)))
            (("C-w") (take (sum word #u)))
            (("C-g") (take (sum quit #u)))
            (("RET") (leave))
            (else
             (let* ((ended (leave))
                    (r (dispatch-key fr (extract ended state) k)))
               (reply-with (extract r state) (append (extract ended cmds) (extract r cmds))))))))))))

"Message for the frame: a key typed."
(define* key-typed (subr pure ((actor frame) key) (msg frame))
  (lambda (fr k)
    (lambda ((f frame))
      (tagcase (extract f mini)
        (reading m (minibuffer-key fr f m k))
        (searching i (isearch-key fr f i k))
        (none u (dispatch-key fr f k))))))

"Message for the frame: the terminal is now `h` rows by `w`."
(define* resized (subr pure (int int) (msg frame))
  (lambda (h w)
    (lambda ((f frame))
      (let* ((f2 (frame-but f (height h) (width w)))
             (laid (relayout f2 (extract f windows)))
             (f3 (frame-of f2 (extract laid windows) (extract f selected) (extract f buffers) (extract f next-id)
                           (extract f echo) (extract f prefix) (extract f mini))))
        (reply-with f3 (append (extract laid cmds) (extract (draw f3) cmds)))))))

"Message for the frame: its first window, on buffer `b`."
(define* first-window (subr pure ((actor frame) string string (actor buffer)) (msg frame))
  (lambda (fr name file b)
    (lambda ((f frame))
      (let* ((made (new-window fr f b (extract f next-id) (- (extract f height) 1)))
             (id (extract f next-id))
             (f2 (frame-of f (list (extract made window)) id
                           (cons (product (name name) (file file) (actor b)) (extract f buffers))
                           (+ id 1) (extract f echo) (extract f prefix) (extract f mini))))
        (reply-with f2 (append (attach-syntax b name) (append (attach-flow b file) (append (index-directory-of file) (extract made cmds)))))))))

"A command added by name, for M-x and keys."
(define* define-command! (subr (maxeff (read @ed) (write @ed)) (string action) unit)
  (lambda (name a) (set more-commands (cons (product (name name) (action a)) (get more-commands)))))

"Keys bound to a command's name."
(define* define-key! (subr (maxeff (read @ed) (write @ed)) (string string) unit)
  (lambda (ks name) (set more-keys (cons (product (keys ks) (command name)) (get more-keys)))))

"Keys bound in buffers named `buffer` only."
(define* define-buffer-key! (subr (maxeff (read @ed) (write @ed)) (string string string) unit)
  (lambda (buffer ks name)
    (set buffer-keys (cons (product (buffer buffer) (keys ks) (command name)) (get buffer-keys)))))

;;; ------------------------------------------------------------ sexps and paredit (sexp.fx)

(define-frame-command (paredit-mode) (fr f)
  (let ((on (not (get paredit-on))))
    (reply-with (extract (draw (with-echo f (if on "Paredit mode enabled (in FX-26 and Scheme buffers)" "Paredit mode disabled"))) state)
                (cons (lambda () (set paredit-on on))
                      (extract (draw (with-echo f (if on "Paredit mode enabled (in FX-26 and Scheme buffers)" "Paredit mode disabled"))) cmds)))))

"M-x toggle-truncate-lines: the selected window's buffer's long lines
wrapped onto the rows below, or cut at the window's edge again."
(define-frame-command (toggle-truncate-lines) (fr f)
  (let* ((b (extract (selected-window f) buffer))
         (name (extract (actor-state b) name))
         (wrap (not (wraps? name)))
         (r (draw (with-echo f (if wrap "Truncate long lines disabled" "Truncate long lines enabled")))))
    (reply-with (extract r state)
                (cons (lambda () (begin (set-wrap! name wrap)
                                   ;; Its views laid out again.
                                   (tell! b (lambda ((b buffer)) (reply-with b (notify b))))))
                      (extract r cmds)))))
(define-command! "paredit-mode" (sum on-frame (paredit-mode)))
(define-command! "toggle-truncate-lines" (sum on-frame (toggle-truncate-lines)))
(define-command! "forward-sexp" (sum on-buffer (sexp-motion forward-sexp "No sexp after point")))
(define-command! "backward-sexp" (sum on-buffer (sexp-motion backward-sexp "No sexp before point")))
(define-command! "backward-up-list" (sum on-buffer (sexp-motion up-list "Not in a list")))
(define-command! "down-list" (sum on-buffer (sexp-motion down-list "No list after point")))
(define-command! "kill-sexp" (sum on-buffer (kill-sexp)))
(define-command! "paredit-open-round" (sum on-buffer (paredit-open)))
(define-command! "paredit-close-round" (sum on-buffer (paredit-close)))
(define-command! "paredit-doublequote" (sum on-buffer (paredit-doublequote)))
(define-command! "paredit-backward-delete" (sum on-buffer (paredit-backward-delete)))
(define-command! "paredit-forward-delete" (sum on-buffer (paredit-forward-delete)))
(define-command! "paredit-kill" (sum on-buffer (paredit-kill)))
(define-command! "paredit-forward-slurp-sexp" (sum on-buffer (slurp-forward)))
(define-command! "paredit-forward-barf-sexp" (sum on-buffer (barf-forward)))
(define-command! "paredit-splice-sexp" (sum on-buffer (splice-sexp)))
(define-command! "paredit-raise-sexp" (sum on-buffer (raise-sexp)))
(define-command! "paredit-wrap-round" (sum on-buffer (wrap-round)))
(define-key! "C-M-f" "forward-sexp")
(define-key! "C-M-b" "backward-sexp")
(define-key! "C-M-u" "backward-up-list")
(define-key! "C-M-d" "down-list")
(define-key! "C-M-k" "kill-sexp")
(define-key! "C-<right>" "paredit-forward-slurp-sexp")
(define-key! "C-<left>" "paredit-forward-barf-sexp")
(define-key! "M-s" "paredit-splice-sexp")
(define-key! "M-r" "paredit-raise-sexp")
(define-key! "M-(" "paredit-wrap-round")

;;; ------------------------------------------------------------ lines, files, buffers

"The number `s` writes in decimal, or -1 (FX-26 has no string->int yet:
Fixpt's TODO §75)."
(hide (define* digits-value (subr spin (string) int)
  (lambda (s)
    (letrec ((go (subr spin (int int) int)
               (lambda (i acc)
                 (cond ((>= i (string-length s)) acc)
                       ((char-numeric? (string-ref s i)) (go (+ i 1) (+ (* 10 acc) (- (char->integer (string-ref s i)) 48))))
                       (else -1)))))
      (if (= (string-length s) 0) -1 (go 0 0))))))

(hide (define-frame-command (goto-line-command) (fr f)
  (read-string f "Goto line: " ""
               (lambda ((fr (actor frame)) (f frame) (s string))
                 (let ((n (digits-value s)))
                   (if (< n 1)
                       (draw (with-echo f "Not a line number"))
                       (reply-with f (list (tell (extract (selected-window f) buffer) (in-buffer fr (goto-line n)))))))))))

"C-x C-w: the buffer written to another file, which it visits from then on,
its kind the new file's."
(hide (define-frame-command (write-file-command) (fr f)
  (let ((b (extract (selected-window f) buffer)))
    (read-completing f "Write file: " (directory-of (extract (actor-state b) file)) (sum files #u)
                 (lambda ((fr (actor frame)) (f frame) (typed string))
                   (let ((file (expand-file-name typed (directory-of (extract (actor-state b) file)))))
                     (reply-with (frame-of f (extract f windows) (extract f selected)
                                           (loop go spin ((bs buffer-infos (extract f buffers))) buffer-infos
                                             (cond ((null? bs) nil)
                                                   ((same-actor? (extract (car bs) actor) b)
                                                    (cons (product (name (base-name file)) (file file) (actor b)) (cdr bs)))
                                                   (else (cons (car bs) (go (cdr bs))))))
                                           (extract f next-id) (extract f echo) (extract f prefix) (extract f mini))
                                 (append
                                  (list (tell b (in-buffer fr (set-visited-file file)))
                                        (tell b (save-buffer-to fr b)))
                                  ;; Of a kind it was not (a.txt written as a.fx): its
                                  ;; analyses attached, once its kind is the new one.
                                  (if (or (string=? (file-kind file) (extract (actor-state b) kind))
                                          (string=? (file-kind file) ""))
                                      nil
                                      (list (tell b (lambda ((st buffer))
                                                      (reply-with st (append (attach-syntax b (base-name file))
                                                                             (attach-flow b file)))))))))))))))

"A buffer killed: no longer listed, and the windows that showed it
showing another, or *scratch* made anew."
(define* kill-buffer-info (subr turn-eff ((actor frame) frame buffer-info) (reply frame))
  (lambda (fr f info)
    (let ((name (extract info name)))
      (let* ((gone (extract info actor))
             (rest (loop go spin ((bs buffer-infos (extract f buffers))) buffer-infos
                     (cond ((null? bs) nil)
                           ((same-actor? (extract (car bs) actor) gone) (go (cdr bs)))
                           (else (cons (car bs) (go (cdr bs)))))))
             (f2 (frame-of f (extract f windows) (extract f selected) rest (extract f next-id)
                           (string-append "Killed " name) (extract f prefix) (extract f mini))))
        (if (null? rest)
            ;; The last: *scratch* made, then shown where it was.
            (let ((b (spawn-actor "*scratch*" (new-buffer "*scratch*" "" empty-rope))))
              (reply-with f2 (list (lambda () (tell! fr (buffer-made fr "*scratch*" "" b))))))
            ;; Each window that showed it shows the first other buffer.
            (let ((other (extract (car rest) actor)))
              (loop swap turn-eff ((f frame f2) (ws windows (extract f2 windows))) (reply frame)
                (cond ((null? ws) (draw f))
                      ((same-actor? (extract (car ws) buffer) gone)
                       (let* ((sel (frame-of f (extract f windows) (extract (car ws) id) (extract f buffers)
                                             (extract f next-id) (extract f echo) (extract f prefix) (extract f mini)))
                              (r (show-buffer fr sel other))
                              (back (frame-of (extract r state) (extract (extract r state) windows)
                                              (if (= (extract (car ws) id) (extract f selected))
                                                  (extract (extract r state) selected) (extract f selected))
                                              (extract f buffers) (extract (extract r state) next-id)
                                              (extract f echo) (extract f prefix) (extract f mini)))
                              (more (swap back (cdr ws))))
                         (reply-with (extract more state) (append (extract r cmds) (extract more cmds)))))
                      (else (swap f (cdr ws)))))))))))

"C-x k: a buffer killed (the selected one, by default): no longer listed,
and the windows that show it showing another, or *scratch* made anew."
(hide (define-frame-command (kill-buffer-command) (fr f)
  (let ((current (extract (actor-state (extract (selected-window f) buffer)) name)))
    (read-string f (string-append "Kill buffer (default " current "): ") ""
                 (lambda ((fr (actor frame)) (f frame) (name string))
                   (let ((name (if (string=? name "") current name)))
                     (tagcase (find-buffer (extract f buffers) name)
                       (none u (draw (with-echo f (string-append "No buffer named " name))))
                       (found info (kill-buffer-info fr f info)))))))))

(define-command! "kill-word" (sum on-buffer (kill-word 1)))
(define-command! "backward-kill-word" (sum on-buffer (kill-word -1)))
(define-command! "open-line" (sum on-buffer (open-line)))
(define-command! "goto-line" (sum on-frame (goto-line-command)))
(define-command! "write-file" (sum on-frame (write-file-command)))
(define-command! "kill-buffer" (sum on-frame (kill-buffer-command)))
(define-command! "quit-window" (sum on-frame (quit-window)))
(define-key! "M-d" "kill-word")
(define-key! "M-DEL" "backward-kill-word")
(define-key! "C-o" "open-line")
(define-key! "M-g g" "goto-line")
(define-key! "M-g M-g" "goto-line")
(define-key! "C-x C-w" "write-file")
(define-key! "C-x k" "kill-buffer")
