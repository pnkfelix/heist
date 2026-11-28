;;; buffer.fx: buffers, and the commands that edit them (cahoots'
;;; `(yank actor buffer)` and `(yank actor commands)`, c337e2a).
;;;
;;; A buffer is an actor whose state is a value: its text a persistent
;;; rope, its point and mark, and its undo history -- the texts it had,
;;; which share most of themselves with the text it has. A command is code
;;; run in a turn of the buffer's: a procedure from the buffer to the
;;; buffer after it, what to do, and a message for the echo area.
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)))
(hide (import m-base same reply-with rope->string rope-length rope-insert rope-delete rope-ref
              rope-substring rope-line-start rope-line-end rope-line-of rope-line-count
              make-regexp regexp-search regexp-fold-case? file-kind base-name
              (type actor msg cmd cmds rope face strings rows syn image-places) (effect turn-eff reader-eff)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-records (load-module "../kit/records.fx"))
      (import-with-syntax kit-records (only define-updater)))
(define-updater buffer-but (name file kind text point mark revision modified undo subscribers highlight-start highlight-end origin annotation marks))
(define-updater search-state-but (text start end failing forward wrapped regexp invalid))
(define-updater snapshot-but (name kind text point mark revision modified highlight-start highlight-end annotation marks))
(define-updater undo-entry-but (text point modified run-end run-count))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists list-ref member?))
(hide (define kit-literals (load-module "../kit/literals.fx"))
      (import kit-literals literals-in (type literal-span)))

"What a party outside the text (the syntax actor) knows of a revision of
it: faces for stretches of the text, the definitions it makes, and a
problem (a read error), each by position in the text."
(define-type text-face (productof (#:start int) (#:end int) (#:face face)))
(define-type text-faces (listof text-face acyclic))
(define-type definition (productof (#:name string) (#:start int) (#:end int)))
(define-type definitions (listof definition acyclic))
"A binder: a name and where it is."
(define-type binder (productof (#:name string) (#:start int) (#:end int)))
(define-type binders (listof binder acyclic))
"A use of a name, and where its binder is (-1: not in this text)."
(define-type reference (productof (#:start int) (#:end int) (#:binder-start int) (#:binder-end int)))
(define-type references (listof reference acyclic))
"A name imported from a module loaded from a file: where the name is in
the `import`, and the file (as `load-module` names it)."
(define-type link (productof (#:name string) (#:start int) (#:end int) (#:file string)))
(define-type links (listof link acyclic))
;; A macro's signature (docs/macros.md): `(macro PATTERN RESULT FACT …)`,
;; the form as the defining text has it; and the macros of a file, as the
;; index has them.
(define-type macro-sig (productof (#:name string) (#:form syn)))
(define-type macro-sigs (listof macro-sig acyclic))
(define-type file-macros (productof (#:file string) (#:macros macro-sigs)))
(define-type files-macros (listof file-macros acyclic))
(define-type annotation
  (productof (#:revision int) (#:faces text-faces) (#:definitions definitions)
             (#:references references) (#:links links) (#:macros macro-sigs) (#:problem string) (#:problem-at int)))
(hide (define no-annotation annotation
  (product (#:revision -1) (#:faces nil) (#:definitions nil) (#:references nil) (#:links nil) (#:macros nil) (#:problem "") (#:problem-at -1))))

"The macros of the files the index has read (index.fx sets it, so that the
syntax actors, which colour a macro's binders by its signature, need no
index of their own); none until then."
(define macro-source (ref (listof (subr turn-eff () files-macros) acyclic) @ed) (new nil))
(define* set-macro-source! (subr (maxeff (read @ed) (write @ed)) ((subr turn-eff () files-macros)) unit)
  (lambda (f) (set macro-source (list f))))
(define* known-macros (subr turn-eff () files-macros)
  (lambda () (if (null? (get macro-source)) nil ((car (get macro-source))))))

"What the index runs when it has read a file that defines macros: the
buffers read again, their macros' binders found (syntax.fx sets it)."
(define macros-learned (ref cmds @ed) (new nil))
(define* set-macros-learned! (subr (maxeff (read @ed) (write @ed)) (cmd) unit)
  (lambda (c) (set macros-learned (list c))))

"Path `p` with each `d/../` and `./` taken out, so that two names of one
file are one string: `editor/../kit/m.fx` is `kit/m.fx`."
(define* clean-path (subr spin (string) string)
  (lambda (p)
    (let ((n (string-length p)))
      (loop go spin ((i int 0) (start int 0) (segs strings nil)) string
        (if (or (= i n) (char=? (string-ref p i) #\/))
            (let* ((seg (substring p start i))
                   (segs (cond ((and (string=? seg "..") (pair? segs) (not (string=? (car segs) "..")) (not (string=? (car segs) "")))
                                (cdr segs))
                               ((and (string=? seg ".") (< i n)) segs)
                               (else (cons seg segs)))))
              (if (= i n)
                  (loop join spin ((l strings segs) (acc string "")) string
                    (cond ((null? l) acc)
                          ((string=? acc "") (join (cdr l) (car l)))
                          (else (join (cdr l) (string-append (car l) "/" acc)))))
                  (go (+ i 1) (+ i 1) segs)))
            (go (+ i 1) start segs))))))
"How a file's text is analysed for what it defines and links to, for the
index (index.fx), which keeps those of the files around: syntax.fx's
`analyze`, which it sets as it is made, so that the index needs no
syntax of its own. The empty annotation until then."
(define text-analyzer (ref (listof (subr (maxeff reader-eff spin (read @globals)) (string int) annotation) acyclic) @ed) (new nil))
(define* set-text-analyzer! (subr (maxeff (read @ed) (write @ed)) ((subr (maxeff reader-eff spin (read @globals)) (string int) annotation)) unit)
  (lambda (a) (set text-analyzer (list a))))
(define* analyze-text (subr (maxeff reader-eff spin (read @ed) (read @globals)) (string) annotation)
  (lambda (t) (if (null? (get text-analyzer)) no-annotation ((car (get text-analyzer)) t 0))))

"What a buffer's subscribers (its views) are sent after each command."
(define-type snapshot
  (productof (#:name string) (#:kind string) (#:text rope) (#:point int) (#:mark int) (#:revision int) (#:modified bool)
             (#:highlight-start int) (#:highlight-end int)
             (#:annotation annotation)
             (#:marks text-faces)))
(define-type subscriber (subr turn-eff (snapshot) cmd))
(define-type subscription (productof (#:id int) (#:send subscriber)))

"Whether a buffer's lines too long for its window go on in the rows below
(Emacs's `truncate-lines` off), by the buffer's name: as set for it
(M-x toggle-truncate-lines, frame.fx; claude.fx for *claude*; read by view.fx as it lays out), else not:
cut at the window's edge, the window scrolled sideways to show point."
(hide (define wrapping (ref (listof (productof (#:name string) (#:wrap bool)) acyclic) @ed) (new nil)))
(define* set-wrap! (subr (maxeff (read @ed) (write @ed) spin) (string bool) unit)
  (lambda (name wrap)
    (set wrapping (cons (product (#:name name) (#:wrap wrap))
                        (loop go spin ((l (listof (productof (#:name string) (#:wrap bool)) acyclic) (get wrapping)))
                              (listof (productof (#:name string) (#:wrap bool)) acyclic)
                          (cond ((null? l) nil)
                                ((string=? (extract (car l) #:name) name) (go (cdr l)))
                                (else (cons (car l) (go (cdr l))))))))))
(define* wraps? (subr (maxeff (read @ed) spin) (string) bool)
  (lambda (name)
    (loop go spin ((l (listof (productof (#:name string) (#:wrap bool)) acyclic) (get wrapping))) bool
      (cond ((null? l) #f)
            ((string=? (extract (car l) #:name) name) (extract (car l) #:wrap))
            (else (go (cdr l)))))))

"What a view of window `id` reports to: the frame (frame.fx's
`reporter-for`), told what the view shows -- its rows, its mode line's
text, and the cursor's row and column."
(define-type reporter (subr turn-eff (int rows string int int image-places) cmd))
"A window's view as the frame holds it: what gives it its window's new
size, `resize` rows by columns; what the buffer sends it, `watch`, as a
subscriber; and what makes it ready, `start`. view.fx makes them
(`set-view-maker!`), so that the frame needs no view.fx of its own."
(define-type view-handle
  (productof (#:resize (subr pure (int int) cmd)) (#:watch subscriber) (#:start cmds)
             ;; (click r1 c1 r2 c2 then): the positions shown at two cells of the window (row, column), given to `then`.
             (#:click (subr pure (int int int int (subr pure (int int) cmd)) cmd))))
(define view-maker (ref (listof (subr (maxeff (alloc @ed) (read @globals) spin) (int reporter int int) view-handle) acyclic) @ed) (new nil))
(define* set-view-maker! (subr (maxeff (read @ed) (write @ed)) ((subr (maxeff (alloc @ed) (read @globals) spin) (int reporter int int) view-handle)) unit)
  (lambda (mk) (set view-maker (list mk))))
"Where the delimiter matching the one next to point is, for a view to
show: before point a close, its open; at point an open, its close; -1
if neither. A language's: sexp.fx's (`set-paren-matcher!`), so that the
view needs no reader of a language of its own. -1 until one is set."
(define paren-matcher (ref (listof (subr spin (rope int) int) acyclic) @ed) (new nil))
(define* set-paren-matcher! (subr (maxeff (read @ed) (write @ed)) ((subr spin (rope int) int)) unit)
  (lambda (m) (set paren-matcher (list m))))
(define* matching-paren (subr (maxeff (read @ed) spin) (rope int) int)
  (lambda (t p) (if (null? (get paren-matcher)) -1 ((car (get paren-matcher)) t p))))
"A view of window `id`, reporting to `report`, `h` rows by `w`: view.fx's."
(define* make-window-view (subr (maxeff (alloc @ed) (read @ed) (read @globals) spin) (int reporter int int) view-handle)
  (lambda (id report h w) ((car (get view-maker)) id report h w)))

"A text the buffer had, its point then, and whether it was modified then
(undoing back to the text saved is not modified, as in Emacs). For a run
of characters typed (undone as one, as Emacs does, up to `run-limit` of
them): where the run ends now, and how long it is; -1 and 0 for any other
change."
(define-type undo-entry
  (productof (#:text rope) (#:point int) (#:modified bool) (#:run-end int) (#:run-count int)))
(hide (define run-limit int 20))
(define-type buffer
  (productof (#:name string) (#:file string)
             (#:kind string)                              ; "<fx26>", "<scheme>", "<listing>", "": base.fx's file-kind
             (#:text rope) (#:point int)
             (#:mark int)                                 ; -1: none set
             (#:revision int) (#:modified bool)
             (#:undo (listof undo-entry acyclic))
             (#:subscribers (listof subscription acyclic))
             (#:highlight-start int) (#:highlight-end int)  ; a match shown (C-s); -1: none
             (#:origin int)                               ; where a search began
             (#:annotation annotation)                    ; the latest a party outside sent
             (#:marks text-faces)))                       ; the uses M-? shows
"What a command gives: the buffer after it, what to do, and a message for
the echo area (\"\" for none)."
(define-type outcome (productof (#:buffer buffer) (#:cmds cmds) (#:message string)))
(define-type command (subr turn-eff (buffer) outcome))
"`(define-buffer-command (name (x T) ...) (b) body)`: `name`, a command of
arguments `x ...`, which runs `body` with `b` the buffer."
(define-syntax define-buffer-command
  (macro (_ (name @ bvar (x @ bvar desc) ...) (b @ bvar) body @ expr) (defn name)
    (bind name (x ...) b in body))
  (syntax-rules
    ((_ (name (x t) ...) (b) body)
     (define* name (subr pure (t ...) command) (lambda (x ...) (lambda ((b buffer)) body))))))
"`(define-buffer-msg (name (x T) ...) (b) body)`: `name`, a message for a
buffer of arguments `x ...`, which runs `body` with `b` the buffer."
(define-syntax define-buffer-msg
  (macro (_ (name @ bvar (x @ bvar desc) ...) (b @ bvar) body @ expr) (defn name)
    (bind name (x ...) b in body))
  (syntax-rules
    ((_ (name (x t) ...) (b) body)
     (define* name (subr pure (t ...) (msg buffer)) (lambda (x ...) (lambda ((b buffer)) body))))))

"What a buffer of a file is given as it is shown first (`new` true: read,
or a listing made) or as its file becomes another kind (`new` false: C-x
C-w of a.txt as a.fx): each attacher's commands, in the order they were
added. syntax.fx adds its syntax actor and the flow analysis's, index.fx
the indexing of a new buffer's directory, as each is made, so that
frame.fx, which shows buffers, needs neither."
(define buffer-attachers (ref (listof (subr turn-eff ((actor buffer) string string bool) cmds) acyclic) @ed) (new nil))
(define* add-buffer-attacher! (subr (maxeff (read @ed) (write @ed)) ((subr turn-eff ((actor buffer) string string bool) cmds)) unit)
  (lambda (a) (set buffer-attachers (append (get buffer-attachers) (list a)))))
"For buffer `b`, named `name`, of file `file`: what the attachers give."
(define* attach-to-buffer (subr turn-eff ((actor buffer) string string bool) cmds)
  (lambda (b name file new)
    (loop go turn-eff ((as (listof (subr turn-eff ((actor buffer) string string bool) cmds) acyclic) (get buffer-attachers))) cmds
      (if (null? as) nil (append ((car as) b name file new) (go (cdr as)))))))

;;; ------------------------------------------------------------ the editor's own files
;;;
;;; The files the running editor is made of: `editor.fx`, and each file a
;;; `load-module` or `load-moduleof` in one of them names, Fixpt's own
;;; (`fx26:`) aside -- the editor's files and kit's. Code in one of them is
;;; the editor's: a buffer of it says so in its mode line (files.fx), and a
;;; definition in it may be made the running editor's (eval.fx's C-M-x).
;;; Any other FX-26 file is only text the editor shows.
;;;
;;; What is running: each own file's text is kept as the editor runs it.
;;; The files are read when a buffer of a file is first made, as they are
;;; then (the editor was made of them as they were when it started, or
;;; when its heap dump was made: a dump out of date is not resumed,
;;; bin/heist-dump). A definition made the running editor's while it runs
;;; (eval.fx) takes its place in that text (`now-running!`). So a buffer's
;;; text is what runs just when it equals the text kept (`runs-as`).
;;;
;;; Where they are: `$HEIST_DIR/editor/` (bin/heist-edit sets HEIST_DIR). If
;;; it is not set, no file is the editor's.

"Each own file, and its text as the editor runs it; none or one list, made
once. And the root, `$HEIST_DIR/` (\"\": not known)."
(define-type own-file (productof (#:file string) (#:text (ref rope @ed))))
(hide (define own-files (ref (listof (listof own-file acyclic) acyclic) @ed) (new nil)))
(hide (define own-root (ref string @ed) (new "")))

"The files `text` loads as modules: each string after `(load-module ` or
`(load-moduleof `."
(hide (define* loads-of (subr spin (string) (listof string acyclic))
  (lambda (text)
    (loop go spin ((i int 0) (acc (listof string acyclic) nil)) (listof string acyclic)
      (let ((at (string-search text "(load-module" i)))
        (if (< at 0) acc
            (let* ((q (string-search text "\"" at))
                   (e (if (< q 0) -1 (string-search text "\"" (+ q 1)))))
              ;; The string is the form's first argument: `(load-module "` or `(load-moduleof "`.
              (if (or (< e 0) (> (- q at) 15)) (go (+ at 1) acc)
                  (go e (cons (substring text (+ q 1) e) acc))))))))))

(hide (define* file-string (subr (maxeff (io fs-read) spin) (string) string)
  (lambda (f)
    (tagcase (read-file f)
      (#:data d (tagcase (bytes->utf8 d) (#:text u (utf8->string u)) (else y "")))
      (else y "")))))

(hide (define* directory-part (subr spin (string) string)
  (lambda (file)
    (loop go spin ((i int (- (string-length file) 1))) string
      (cond ((< i 0) "")
            ((char=? (string-ref file i) #\/) (substring file 0 (+ i 1)))
            (else (go (- i 1))))))))

"The editor's own files, by their paths from the root: found once."
(hide (define* find-own-files (subr (maxeff (io fs-read) (io env-read) spin) () (listof string acyclic))
  (lambda ()
    (tagcase (get-environment-variable "HEIST_DIR")
      (#:value root
        (loop go (maxeff (io fs-read) spin) ((todo (listof string acyclic) (list (clean-path (string-append root "/editor/editor.fx"))))
                                             (seen (listof string acyclic) nil)) (listof string acyclic)
          (cond ((null? todo) seen)
                ((member? (car todo) seen string=?) (go (cdr todo) seen))
                (else
                 (let* ((f (car todo))
                        (dir (directory-part f)))
                   (go (loop add spin ((ls (listof string acyclic) (loads-of (file-string f))) (todo (listof string acyclic) (cdr todo))) (listof string acyclic)
                         (cond ((null? ls) todo)
                               ((and (> (string-length (car ls)) 5) (string=? (substring (car ls) 0 5) "fx26:")) (add (cdr ls) todo))
                               (else (add (cdr ls) (cons (clean-path (string-append dir (car ls))) todo)))))
                       (cons f seen)))))))
      (else y nil)))))

(hide (define-effect own-eff (maxeff (io fs-read) (io env-read) (read @ed) (write @ed) (alloc @ed) spin)))

"The own files, found and read the first time."
(hide (define* the-own-files (subr own-eff () (listof own-file acyclic))
  (lambda ()
    (begin
      (if (null? (get own-files))
          (begin
            (tagcase (get-environment-variable "HEIST_DIR") (#:value root (set own-root (string-append root "/"))) (else y #u))
            (set own-files
                 (list (loop go own-eff ((fs (listof string acyclic) (find-own-files))) (listof own-file acyclic)
                         (if (null? fs) nil
                             (cons (product (#:file (car fs)) (#:text (the (ref rope @ed) (new (m-base::string->rope (file-string (car fs)))))))
                                   (go (cdr fs))))))))
          #u)
      (car (get own-files))))))

(hide (define* find-own (subr own-eff (string) (listof own-file acyclic))
  (lambda (file)
    (let ((file (clean-path file)))
      (loop go spin ((fs (listof own-file acyclic) (the-own-files))) (listof own-file acyclic)
        (cond ((null? fs) nil)
              ((string=? (extract (car fs) #:file) file) (list (car fs)))
              (else (go (cdr fs)))))))))

"Whether `file` (a whole path) is one the running editor is made of."
(define* own-file? (subr own-eff (string) bool)
  (lambda (file) (pair? (find-own file))))

"For `file` and a text of it: 'other if the file is not the editor's own,
'running if the text is what the editor runs, 'differs if it is not."
(define* runs-as (subr own-eff (string rope) symbol)
  (lambda (file text)
    (let ((o (find-own file)))
      (if (null? o) 'other
          (let ((running (get (extract (car o) #:text))))
            (if (and (= (rope-length running) (rope-length text))
                     (string=? (rope->string running) (rope->string text)))
                'running 'differs))))))

"Definition `form` (its whole text, from its `(`) is now what runs in
place of the top-level form of own file `path` (from Heist's root:
`editor/view.fx`) that begins as `form` does up to `name`: that form's text
replaced in the text kept. `end-of` gives where the form starting at a
place ends (sexp.fx's, which this file is under). Nothing, if there is no
such form."
(define* now-running! (subr (maxeff own-eff (read @globals)) (string string string (subr spin (rope int) int)) unit)
  (lambda (path name form end-of)
    (begin
      (the-own-files)
      (let ((o (find-own (string-append (get own-root) path)))
            (at (string-search form (string-append " " name) 0)))
        (if (or (null? o) (< at 0)) #u
            (let* ((head (substring form 0 (+ (+ at 1) (string-length name))))
                   (cell (extract (car o) #:text))
                   (text (rope->string (get cell)))
                   (start (loop go spin ((i int 0)) int
                            (let ((k (string-search text head i)))
                              (cond ((< k 0) -1)
                                    ((or (= k 0) (char=? (string-ref text (- k 1)) #\newline)) k)
                                    (else (go (+ k 1)))))))
                   (end (if (< start 0) -1 (end-of (get cell) start))))
              (if (or (< start 0) (< end 0)) #u
                  (set cell (rope-insert (rope-delete (get cell) start end) start form)))))))))

(define* new-buffer (subr pure (string string rope) buffer)
  (lambda (name file text)
    (product (#:name name) (#:file file) (#:kind (file-kind file)) (#:text text) (#:point 0) (#:mark -1) (#:revision 0) (#:modified #f)
             (#:undo nil) (#:subscribers nil) (#:highlight-start -1) (#:highlight-end -1) (#:origin 0)
             (#:annotation no-annotation) (#:marks nil))))

(define* snapshot-of (subr pure (buffer) snapshot)
  (lambda (b)
    (snapshot-but b)))

;;; ------------------------------------------------------------ tagged literals
;;;
;;; A tagged literal, `#Ltag"text"` (kit/literals.fx), is one thing in a
;;; buffer whose language reads them (Scheme, and s7st's REPL): point does
;;; not rest inside one, and a command that takes away part of one takes
;;; all of it (`settle-literals`, by which the frame runs a command). The
;;; view shows an image's as the picture (view.fx). M-x toggle-literals
;;; makes them plain text everywhere, to be edited by hand, and back.

"How a page (the editor in a browser) shows a literal that is SVG or HTML
text, which may have a script in it: the user's choice, made when the
literal is already there to be seen, and the same for every literal.
  0  as an image: an SVG drawn, its script not run and no mouse given it;
     an HTML page not shown at all, only that it is there. Where it starts.
  1  in a frame of its own, its script run but kept from the editor (it
     cannot see the page, its address or its token).
  2  in the page itself, cleaned first: scripts and what would run one
     taken out.
  3  in the page itself as it is: its script runs as the editor's own
     does, and can do all the editor's page can.
(M-x literals-as-images, literals-in-frames, literals-cleaned, literals-direct.)"
(define literal-policy (ref int @ed) (new 0))
"Whether tagged literals are plain text everywhere (M-x toggle-literals)."
(define literals-raw (ref bool @ed) (new #f))
"Whether a buffer of kind `kind`, named `name`, has its tagged literals
as things, not text: its language reads them, and they are not plain text
everywhere."
(define* literals-shown? (subr (read @ed) (string string) bool)
  (lambda (kind name)
    (and (not (get literals-raw)) (or (string=? kind "<scheme>") (string=? kind "<fx26>") (string=? name "*s7st*") (string=? name "*fxpt*")))))

"Buffer `b2`, what a command made of `b`, with its literals whole:
  - point moved, the text the same, to inside a literal: put after it if
    it moved forward, at its start if back;
  - a line edited (the text has as many lines) so that part of a literal
    of it went: the rest of that literal taken too, as one change of `b`.
Else `b2`."
(define* settle-literals (subr (maxeff (read @ed) spin) (buffer buffer) buffer)
  (lambda (b b2)
    (if (not (literals-shown? (extract b2 #:kind) (extract b2 #:name))) b2
        (let* ((t (extract b #:text)) (t2 (extract b2 #:text))
               (p (extract b #:point)) (p2 (extract b2 #:point))
               (line (rope-line-of t2 p2))
               (ls (rope-line-start t2 line))
               (new (rope-substring t2 ls (rope-line-end t2 line))))
          (cond ((= (extract b #:revision) (extract b2 #:revision))
                 (if (= p p2) b2
                     (loop go spin ((l (listof literal-span acyclic) (literals-in new))) buffer
                       (cond ((null? l) b2)
                             ((and (< (extract (car l) #:start) (- p2 ls)) (< (- p2 ls) (extract (car l) #:end)))
                              (with-point b2 (+ ls (if (> p2 p) (extract (car l) #:end) (extract (car l) #:start)))))
                             (else (go (cdr l)))))))
                ((or (not (= (rope-line-count t) (rope-line-count t2))) (>= line (rope-line-count t))) b2)
                (else
                 (let* ((old (rope-substring t (rope-line-start t line) (rope-line-end t line)))
                        (n (string-length old)) (m (string-length new))
                        ;; What changed: old's [a, oe) became new's [a, ne).
                        (a (loop go spin ((i int 0)) int
                             (if (and (< i n) (< i m) (char=? (string-ref old i) (string-ref new i))) (go (+ i 1)) i)))
                        (z (loop go spin ((k int 0)) int
                             (if (and (< (+ a k) n) (< (+ a k) m) (char=? (string-ref old (- (- n k) 1)) (string-ref new (- (- m k) 1)))) (go (+ k 1)) k)))
                        (oe (- n z)) (ne (- m z)))
                   (if (>= a oe) b2
                       (loop go spin ((l (listof literal-span acyclic) (literals-in old))) buffer
                         (if (null? l) b2
                             (let ((s (extract (car l) #:start)) (e (extract (car l) #:end)))
                               ;; Part of it went, and not all.
                               (if (and (< a e) (> oe s) (not (and (<= a s) (>= oe e))))
                                   (let* ((right (if (< oe e) (rope-delete t2 (+ ls ne) (+ (+ ls ne) (- e oe))) t2))
                                          (left (if (< s a) (rope-delete right (+ ls s) (+ ls a)) right)))
                                     (with-text b left (if (< s a) (max (+ ls s) (- p2 (- a s))) p2)))
                                   (go (cdr l))))))))))))))

"`b` with all its fields given."
(define* buffer-of
  (subr pure (buffer rope int int int bool (listof undo-entry acyclic) (listof subscription acyclic)) buffer)
  (lambda (b text point mark revision modified undo subs)
    (buffer-but b (text text) (point point) (mark mark)
                  (revision revision) (modified modified) (undo undo) (subscribers subs))))

"`b` with a match shown from `hs` to `he` (-1: none), and a search's origin."
(hide (define* with-search (subr pure (buffer int int int) buffer)
  (lambda (b hs he origin)
    (buffer-but b (highlight-start hs) (highlight-end he) (origin origin)))))

"How many texts the undo history keeps."
(hide (define undo-limit int 1000))

(define* take (subr pure (int (listof undo-entry acyclic)) (listof undo-entry acyclic))
  (lambda (n l)
    (loop go pure ((n int n) (l (listof undo-entry acyclic) l)) (listof undo-entry acyclic)
      (if (or (<= n 0) (null? l)) nil (cons (car l) (go (- n 1) (cdr l)))))))

"`b` with text `t` and point `p`, its old text kept for undo."
(define* with-text (subr pure (buffer rope int) buffer)
  (lambda (b t p)
    (let-fields b ((mark #:mark) (revision #:revision) (undo #:undo) (subscribers #:subscribers)) (buffer-of b t (max 0 (min p (rope-length t)))
               (min mark (rope-length t))
               (+ 1 revision) #t
               (cons (undo-entry-but b (run-end -1) (run-count 0))
                     (take undo-limit undo))
               subscribers))))

(define* with-point (subr pure (buffer int) buffer)
  (lambda (b p)
    (let-fields b ((text #:text) (mark #:mark) (revision #:revision) (modified #:modified) (undo #:undo) (subscribers #:subscribers)) (buffer-of b text (max 0 (min p (rope-length text))) mark
               revision modified undo subscribers))))

(define* with-mark (subr pure (buffer int) buffer)
  (lambda (b m)
    (let-fields b ((text #:text) (point #:point) (revision #:revision) (modified #:modified) (undo #:undo) (subscribers #:subscribers)) (buffer-of b text point m revision modified
               undo subscribers))))

"`b` with uses `ms` marked."
(define* with-marks (subr pure (buffer text-faces) buffer)
  (lambda (b ms)
    (buffer-but b (marks ms))))

(define* done (subr pure (buffer) outcome)
  (lambda (b) (product (#:buffer b) (#:cmds nil) (#:message ""))))

(define* say (subr pure (buffer string) outcome)
  (lambda (b m) (product (#:buffer b) (#:cmds nil) (#:message m))))

;;; ------------------------------------------------------------ the kill ring

"The kill ring, newest first. Kills push onto it after their turn; yanks
read it in theirs."
(hide (define kill-ring (ref strings @ed) (new nil)))

"Where the last kill (or yank) left its buffer: its name, revision and
point. A kill that finds its buffer as the last one left it -- nothing
changed, point not moved -- adds to that kill's entry, as Yank's kills in
a row do; M-y finds it as the last yank left it."
(define-type left (productof (#:name string) (#:revision int) (#:point int)))
(hide (define last-kill (ref left @ed) (new (product (#:name "") (#:revision -1) (#:point -1)))))
"The last yank: where it left its buffer, where its text starts, and how
far back in the ring that text was."
(hide (define last-yank (ref (productof (#:left left) (#:start int) (#:index int)) @ed)
  (new (product (#:left (product (#:name "") (#:revision -1) (#:point -1))) (#:start 0) (#:index 0)))))

(hide (define* left-as? (subr pure (left buffer) bool)
  (lambda (l b) (let-fields b ((b-name #:name) (b-revision #:revision) (b-point #:point)) (let-fields l ((name #:name) (revision #:revision) (point #:point)) (and (string=? name b-name) (= revision b-revision)
                     (= point b-point)))))))
(hide (define* left-by (subr pure (buffer) left)
  (lambda (b) (let-fields b ((name #:name) (revision #:revision) (point #:point)) (product (#:name name) (#:revision revision) (#:point point))))))

"Text `s` killed from `b`, leaving `b2`: a new entry on the kill ring, or,
right after another kill, added to its entry (before it, if `before`: a
kill backward)."
(define* kill-push (subr turn-eff (buffer buffer string bool) cmd)
  (lambda (b b2 s before)
    (let ((join (left-as? (get last-kill) b)))
      (lambda ()
        (let ((ring (get kill-ring)))
          (begin
            (set kill-ring (if (and join (pair? ring))
                               (cons (if before (string-append s (car ring)) (string-append (car ring) s)) (cdr ring))
                               (cons s ring)))
            (set last-kill (left-by b2))))))))

"Text `s` put on the kill ring as a new entry, not a kill (M-w)."
(hide (define* kill-new (subr pure (string) cmd)
  (lambda (s) (lambda () (set kill-ring (cons s (get kill-ring)))))))

;;; ------------------------------------------------------------ commands

(define* insert-string (subr spin (string) command)
  (lambda (s)
    (lambda ((b buffer))
      (let-fields b ((text #:text) (point #:point)) (done (with-text b (rope-insert text point s)
                       (+ point (string-length s))))))))

"A character typed: one more of the run of them before it, if it ends
here, so that one undo takes back the run; else a change of its own."
(define* self-insert (subr spin (char) command)
  (lambda (c)
    (lambda ((b buffer))
      (let-fields b ((mark #:mark) (revision #:revision) (subscribers #:subscribers) (b-point #:point) (text #:text) (undo #:undo)) (let* ((p b-point)
             (t (rope-insert text p (char->string c)))
             (u undo)
             (continues (and (pair? u) (= (extract (car u) #:run-end) p)
                             (< (extract (car u) #:run-count) run-limit)
                             (not (char=? c #\newline)))))
        (done (buffer-of b t (+ p 1) mark (+ 1 revision) #t
                         (if continues
                             (cons (product (#:text (extract (car u) #:text)) (#:point (extract (car u) #:point))
                                            (#:modified (extract (car u) #:modified))
                                            (#:run-end (+ p 1)) (#:run-count (+ 1 (extract (car u) #:run-count))))
                                   (cdr u))
                             (cons (undo-entry-but b (point p) (run-end (+ p 1)) (run-count 1))
                                   (take undo-limit u)))
                         subscribers)))))))

(define-buffer-command (delete-backward) (b)
  (let-fields b ((text #:text) (point #:point)) (let ((p point))
    (if (= p 0)
        (say b "Beginning of buffer")
        (done (with-text b (rope-delete text (- p 1) p) (- p 1)))))))

(define-buffer-command (delete-forward) (b)
  (let-fields b ((text #:text) (point #:point)) (let ((p point))
    (if (>= p (rope-length text))
        (say b "End of buffer")
        (done (with-text b (rope-delete text p (+ p 1)) p))))))

(define-buffer-command (move-by (n int)) (b)
  (let-fields b ((text #:text) (point #:point)) (let ((p (+ point n)))
    (cond ((< p 0) (say (with-point b 0) "Beginning of buffer"))
          ((> p (rope-length text)) (say (with-point b p) "End of buffer"))
          (else (done (with-point b p)))))))

(define-buffer-command (line-start) (b)
  (let-fields b ((point #:point) (text #:text)) (let ((t text))
    (done (with-point b (rope-line-start t (rope-line-of t point)))))))

(define-buffer-command (line-end) (b)
  (let-fields b ((point #:point) (text #:text)) (let ((t text))
    (done (with-point b (rope-line-end t (rope-line-of t point)))))))

(define-buffer-command (buffer-start) (b)
  (done (with-mark (with-point b 0) (extract b #:point))))

(define-buffer-command (buffer-end) (b)
  (let-fields b ((text #:text) (point #:point)) (done (with-mark (with-point b (rope-length text)) point))))

"Down `n` lines (up, if negative), keeping the column where the line is
long enough."
(define-buffer-command (move-lines (n int)) (b)
  (let-fields b ((text #:text) (point #:point)) (let* ((t text)
         (p point)
         (line (rope-line-of t p))
         (column (- p (rope-line-start t line)))
         (target (max 0 (min (- (rope-line-count t) 1) (+ line n)))))
    (if (= target line)
        (say b (if (< n 0) "Beginning of buffer" "End of buffer"))
        (done (with-point b (min (+ (rope-line-start t target) column) (rope-line-end t target))))))))

(define* word-char? (subr pure (char) bool)
  (lambda (c) (or (char-alphabetic? c) (char-numeric? c))))

"Over the next word (the one before, if `dir` is -1)."
"Where the next word ends from `p` (the one before begins, if `dir` is -1)."
(hide (define* word-from (subr spin (rope int int) int)
  (lambda (t p dir)
    (let ((n (rope-length t)))
      (letrec ((at (subr spin (int) bool)                   ; a word character at the step from q?
                 (lambda (q) (let ((i (if (> dir 0) q (- q 1))))
                               (and (>= i 0) (< i n) (word-char? (rope-ref t i))))))
               (in-range (subr pure (int) bool)
                 (lambda (q) (if (> dir 0) (< q n) (> q 0))))
               (skip-non (subr spin (int) int)
                 (lambda (q) (if (and (in-range q) (not (at q))) (skip-non (+ q dir)) q)))
               (skip-word (subr spin (int) int)
                 (lambda (q) (if (and (in-range q) (at q)) (skip-word (+ q dir)) q))))
        (skip-word (skip-non p)))))))

(define-buffer-command (move-word (dir int)) (b)
  (let-fields b ((text #:text) (point #:point)) (done (with-point b (word-from text point dir)))))

"M-d, M-DEL: the word after point (before it, `dir` -1) killed."
(define-buffer-command (kill-word (dir int)) (b)
  (let-fields b ((text #:text) (point #:point)) (let* ((t text) (p point) (q (word-from t p dir))
         (from (min p q)) (to (max p q)))
    (if (= from to)
        (say b (if (> dir 0) "End of buffer" "Beginning of buffer"))
        (let ((b2 (with-text b (rope-delete t from to) from)))
          (product (#:buffer b2) (#:cmds (list (kill-push b b2 (rope-substring t from to) (< dir 0)))) (#:message "")))))))

"C-o: a newline after point, point staying."
(define-buffer-command (open-line) (b)
  (let-fields b ((text #:text) (point #:point)) (let ((p point))
    (done (with-text b (rope-insert text p "\n") p)))))

"M-g g: point to the start of line `n` (from 1)."
(define-buffer-command (goto-line (n int)) (b)
  (let ((t (extract b #:text)))
    (done (with-point b (rope-line-start t (max 0 (min (- n 1) (- (rope-line-count t) 1))))))))

"`b` visiting `file` from now on: its name and file changed (C-x C-w)."
(define* set-visited-file (subr spin (string) command)
  (lambda (file)
    (lambda ((b buffer))
      (done (buffer-but b (name (base-name file)) (file file) (kind (file-kind file)) (modified #t))))))

"Set the mark at point."
(define-buffer-command (set-mark) (b)
  (say (with-mark b (extract b #:point)) "Mark set"))

"Point and mark swapped."
(define-buffer-command (exchange-point-and-mark) (b)
  (let-fields b ((mark #:mark) (point #:point)) (if (< mark 0)
      (say b "No mark set in this buffer")
      (done (with-mark (with-point b mark) point)))))

"The region's text killed: taken out, and put on the kill ring."
(define-buffer-command (kill-region) (b)
  (let-fields b ((text #:text) (mark #:mark) (point #:point)) (let ((m mark) (p point))
    (if (< m 0)
        (say b "The mark is not set now, so there is no region")
        (let ((from (min m p)) (to (max m p)))
          (let ((b2 (with-mark (with-text b (rope-delete text from to) from) from)))
            (product (#:buffer b2) (#:cmds (list (kill-push b b2 (rope-substring text from to) #f))) (#:message ""))))))))

"The region's text copied to the kill ring."
(define-buffer-command (copy-region) (b)
  (let-fields b ((text #:text) (mark #:mark) (point #:point)) (let ((m mark) (p point))
    (if (< m 0)
        (say b "The mark is not set now, so there is no region")
        (product (#:buffer b)
                 (#:cmds (list (kill-new (rope-substring text (min m p) (max m p)))))
                 (#:message "Copied"))))))

"The rest of the line killed, or the newline if at its end."
(define-buffer-command (kill-line) (b)
  (let-fields b ((text #:text) (point #:point)) (let* ((t text)
         (p point)
         (end (rope-line-end t (rope-line-of t p)))
         (to (if (= p end) (min (rope-length t) (+ p 1)) end)))
    (if (= p to)
        (say b "End of buffer")
        (let ((b2 (with-text b (rope-delete t p to) p)))
          (product (#:buffer b2) (#:cmds (list (kill-push b b2 (rope-substring t p to) #f))) (#:message "")))))))

"The newest kill inserted at point, the mark left before it."
(define-buffer-command (yank) (b)
  (let-fields b ((point #:point) (text #:text)) (let ((ring (get kill-ring)))
    (if (null? ring)
        (say b "Kill ring is empty")
        (let* ((p point) (s (car ring))
               (b2 (with-mark (with-text b (rope-insert text p s) (+ p (string-length s))) p)))
          (product (#:buffer b2)
                   (#:cmds (list (lambda () (set last-yank (product (#:left (left-by b2)) (#:start p) (#:index 0))))))
                   (#:message "")))))))

"M-y, right after a yank (C-y or M-y): what it inserted replaced by the
kill before it in the ring, round to the newest after the oldest."
(define-buffer-command (yank-pop) (b)
  (let-fields b ((text #:text) (point #:point)) (let ((ring (get kill-ring)) (ly (get last-yank)))
    (let-fields ly ((left #:left) (ly-index #:index) (ly-start #:start)) (if (not (left-as? left b))
        (say b "Previous command was not a yank")
        (let* ((index (remainder (+ ly-index 1) (length ring)))
               (s (list-ref ring index))
               (start ly-start)
               (t (rope-delete text start point))
               (b2 (with-mark (with-text b (rope-insert t start s) (+ start (string-length s))) start)))
          (product (#:buffer b2)
                   (#:cmds (list (lambda () (set last-yank (product (#:left (left-by b2)) (#:start start) (#:index index))))))
                   (#:message ""))))))))

"The text as it was before the last change."
(define-buffer-command (undo) (b)
  (let-fields b ((mark #:mark) (revision #:revision) (subscribers #:subscribers) (undo #:undo)) (let ((u undo))
    (if (null? u)
        (say b "No further undo information")
        (say (buffer-of b (extract (car u) #:text) (extract (car u) #:point) mark
                        (+ 1 revision) (extract (car u) #:modified) (cdr u) subscribers)
             "Undo")))))

(define-buffer-command (keyboard-quit) (b)
  (say (with-marks (with-mark b -1) nil) "Quit"))

"For trying a failing command: takes the car of the empty list."
(define-buffer-command (fail-on-purpose) (b)
  (done (with-point b (car (the (listof int acyclic) nil)))))

;;; ------------------------------------------------------------ searching

"Where `needle` is next in `hay` from `from` on, or -1."
(hide (define* search-forward-in (subr pure (string string int) int)
  (lambda (hay needle from)
    (if (> from (string-length hay)) -1 (string-search hay needle from)))))

"Where `needle` is last in `hay` ending at or before `limit`, or -1."
(hide (define* search-backward-in (subr spin (string string int) int)
  (lambda (hay needle limit)
    (loop go spin ((from int 0) (best int -1)) int
      (let ((i (search-forward-in hay needle from)))
        (if (or (< i 0) (> (+ i (string-length needle)) limit)) best (go (+ i 1) i)))))))

"Where a search stands (Yank's isearch): its text, where its match starts
and ends (or where the last one did, if it is failing), its direction,
whether it has wrapped around the buffer, whether its text is a regexp,
and why that regexp is not yet a whole one (\"\" if it is)."
(define-type search-state (productof (#:text string) (#:start int) (#:end int) (#:failing bool) (#:forward bool) (#:wrapped bool)
                                     (#:regexp bool) (#:invalid string)))
"A key the search takes: text added; C-s (#t) or C-r (#f); DEL, the last
key taken back; C-w, the word after the match added; M-r, a regexp search
made a plain one, or the other way; C-g."
(define-type search-key (sumof (#:add string) (#:again bool) (#:back unit) (#:word unit) (#:toggle-regexp unit) (#:quit unit)))
"What a search tells the frame: its prompt, or that it is over."
(define-type search-report (subr turn-eff ((sumof (#:prompt string) (#:over unit))) cmd))

"The search going on (in one buffer: any key but a search's ends it), the
states before it, newest first, for DEL and C-g; where it began; and the
text last searched for, which C-s C-s searches for again."
(hide (define isearch-now (ref search-state @ed)
  (new (product (#:text "") (#:start 0) (#:end 0) (#:failing #f) (#:forward #t) (#:wrapped #f) (#:regexp #f) (#:invalid "")))))
(hide (define isearch-history (ref (listof search-state acyclic) @ed) (new nil)))
(hide (define isearch-origin (ref int @ed) (new 0)))
(hide (define last-search (ref string @ed) (new "")))
(hide (define last-regexp (ref string @ed) (new "")))

"Whether a search for `needle` ignores case: unless it has an upper-case
letter."
(define* fold-case? (subr spin (string) bool)
  (lambda (needle)
    (loop go spin ((i int 0)) bool
      (cond ((>= i (string-length needle)) #t)
            ((char=? (string-ref needle i) (char-downcase (string-ref needle i))) (go (+ i 1)))
            (else #f)))))

"Where `needle` starts in `hay` at or after `pos` (before, if not
`forward`: the last start at or before `pos`), or -1. Case is ignored
unless `needle` has an upper-case letter."
(hide (define* search-text (subr spin (string string int bool) int)
  (lambda (hay0 needle0 pos forward)
    (let* ((fold (fold-case? needle0))
           (hay (if fold (string-downcase hay0) hay0))
           (needle (if fold (string-downcase needle0) needle0))
           (n (string-length needle))
           (h (string-length hay)))
      (if forward
          (if (> (max pos 0) h) -1 (string-search hay needle (max pos 0)))
          (letrec ((at? (subr spin (int int) bool)
                     (lambda (p i) (or (>= i n) (and (char=? (string-ref hay (+ p i)) (string-ref needle i)) (at? p (+ i 1))))))
                   (go (subr spin (int) int)
                     (lambda (p) (cond ((< p 0) -1) ((at? p 0) p) (else (go (- p 1)))))))
            (go (min pos (- h n)))))))))

"`s` searching for `text` from `pos` (a regexp, if `s` is a regexp
search): matched, or failing where it was; a regexp not yet a whole one,
failing for that."
(hide (define* search-from (subr spin (search-state string string int bool bool) search-state)
  (lambda (s hay text pos forward wrapped)
    (let* ((re (extract s #:regexp))
           (failed (lambda ((why string))
                     (search-state-but s (text text) (failing #t) (forward forward)
                                         (wrapped wrapped) (regexp re) (invalid why))))
           (found (lambda ((a int) (e int))
                    (product (#:text text) (#:start a) (#:end e) (#:failing #f) (#:forward forward) (#:wrapped wrapped) (#:regexp re) (#:invalid "")))))
      (if re
          (tagcase (make-regexp text (regexp-fold-case? text))
            (#:ok rx (tagcase (regexp-search rx hay pos forward)
                     (#:some m (let-fields m ((start #:start) (end #:end)) (found start end)))
                     (#:none u (failed ""))))
            (#:bad why (failed why)))
          (let ((i (search-text hay text pos forward)))
            (if (< i 0) (failed "") (found i (+ i (string-length text))))))))))

"The state after C-s (`forward`) or C-r: the next match; C-s C-s, the text
last searched for; after a failure the same way, around the buffer."
(hide (define* search-again (subr (maxeff spin (read @ed)) (search-state string bool) search-state)
  (lambda (s hay forward)
    (let-fields s ((s-text #:text) (start #:start) (failing #:failing) (s-forward #:forward) (wrapped #:wrapped) (regexp #:regexp)) (let ((text (if (string=? s-text "") (get (if regexp last-regexp last-search)) s-text)))
      (cond ((string=? text "") s)
            ((string=? s-text "") (search-from s hay text start forward #f))
            ((and failing (bool=? forward s-forward))
             (search-from s hay text (if forward 0 (string-length hay)) forward #t))
            (else (search-from s hay text (if forward (+ start 1) (- start 1)) forward wrapped))))))))

"The rest of the word after the match, or, at a word's end, the next word."
(hide (define* word-after (subr spin (string search-state) string)
  (lambda (hay s)
    (let* ((n (string-length hay))
           (from (extract s #:end)))
      (letrec ((skip (subr spin ((subr pure (char) bool) int) int)
                 (lambda (keep? i) (if (and (< i n) (keep? (string-ref hay i))) (skip keep? (+ i 1)) i))))
        (let* ((start (skip (lambda ((c char)) (not (word-char? c))) from))
               (end (skip word-char? start)))
          (substring hay from end)))))))

"The prompt for `s`."
(hide (define* search-prompt (subr pure (search-state) string)
  (lambda (s)
    (let-fields s ((failing #:failing) (invalid #:invalid) (wrapped #:wrapped) (regexp #:regexp) (forward #:forward) (text #:text)) (string-append (if (and failing (string=? invalid "")) "Failing " "")
                   (if wrapped "Wrapped " "")
                   (if regexp "Regexp I-search" "I-search")
                   (if forward ": " " backward: ") text
                   (if (string=? invalid "") "" (string-append " [" invalid "]")))))))

"`b` showing `s`: point at the match (its end, going forward), the match
highlighted; failing, as it was."
(hide (define* show-search (subr pure (buffer search-state) buffer)
  (lambda (b s)
    (let-fields s ((failing #:failing) (text #:text) (start #:start) (forward #:forward) (end #:end)) (cond (failing (with-search b -1 -1 0))
          ((string=? text "") (with-search (with-point b start) -1 -1 0))
          (else (with-search (with-point b (if forward end start))
                             start end 0)))))))

"A search begun at point, forward or back, for text or a regexp."
(define-buffer-command (isearch-begin (forward bool) (regexp bool) (report search-report)) (b)
  (let* ((p (extract b #:point))
         (s (product (#:text "") (#:start p) (#:end p) (#:failing #f) (#:forward forward) (#:wrapped #f) (#:regexp regexp) (#:invalid ""))))
    (product (#:buffer (with-search b -1 -1 0))
             (#:cmds (list (lambda () (begin (set isearch-now s) (set isearch-history nil) (set isearch-origin p)))
                         (report (sum #:prompt (search-prompt s)))))
             (#:message ""))))

"The search moved to state `s`, with `history` the states before it."
(hide (define* search-to (subr turn-eff (buffer search-state (listof search-state acyclic) search-report) outcome)
  (lambda (b s history report)
    (product (#:buffer (show-search b s))
             (#:cmds (list (lambda () (begin (set isearch-now s) (set isearch-history history)))
                         (report (sum #:prompt (search-prompt s)))))
             (#:message "")))))

"A key taken by the search going on."
(define-buffer-command (isearch-key-in (k search-key) (report search-report)) (b)
  (let* ((s (get isearch-now))
         (history (get isearch-history))
         (pushed (the (listof search-state acyclic) (cons s history)))
         (hay (rope->string (extract b #:text))))
    (let-fields s ((s-text #:text) (s-start #:start) (s-forward #:forward) (s-wrapped #:wrapped) (s-regexp #:regexp) (s-failing #:failing)) (tagcase k
      (#:add t (search-to b (search-from s hay (string-append s-text t) s-start s-forward #f) pushed report))
      (#:again forward (search-to b (search-again s hay forward) pushed report))
      (#:word u (search-to b (search-from s hay (string-append s-text (word-after hay s)) s-start
                                        s-forward s-wrapped)
                         pushed report))
      (#:toggle-regexp u
        (let ((flipped (search-state-but s (regexp (not s-regexp))
                                           (invalid ""))))
          (search-to b (search-from flipped hay s-text s-start s-forward s-wrapped) pushed report)))
      (#:back u (if (null? history) (search-to b s history report) (search-to b (car history) (cdr history) report)))
      (#:quit u
        (if s-failing
            ;; The part that fails taken back.
            (loop go turn-eff ((h (listof search-state acyclic) history)) outcome
              (cond ((null? h)
                     (search-to b (search-state-but s (text "") (start (get isearch-origin)) (end (get isearch-origin)) (failing #f) (wrapped #f) (invalid ""))
                                nil report))
                    ((extract (car h) #:failing) (go (cdr h)))
                    (else (search-to b (car h) (cdr h) report))))
            (product (#:buffer (with-point (with-search b -1 -1 0) (get isearch-origin)))
                     (#:cmds (list (report (sum #:over #u))))
                     (#:message "Quit"))))))))

"The search ended where it is: its text kept for C-s C-s, the mark set
where it began, if point moved."
(define-buffer-command (isearch-exit (report search-report)) (b)
  (let* ((s (get isearch-now))
         (origin (get isearch-origin))
         (moved (not (= (extract b #:point) origin))))
    (let-fields s ((text #:text) (regexp #:regexp)) (product (#:buffer (let ((c (with-search b -1 -1 0))) (if moved (with-mark c origin) c)))
             (#:cmds (list (lambda () (cond ((string=? text "") #u)
                                          (regexp (set last-regexp text))
                                          (else (set last-search text))))
                         (report (sum #:over #u))))
             (#:message (if moved "Mark saved where search started" ""))))))

;;; ------------------------------------------------------------ names

"The reference point is in or just after, if the annotation has one."
(define* reference-at (subr spin (buffer) (sumof (#:none unit) (#:found reference)))
  (lambda (b)
    (let-fields b ((annotation #:annotation) (point #:point)) (let ((p point))
      (loop go spin ((rs references (extract annotation #:references))) (sumof (#:none unit) (#:found reference))
        (cond ((null? rs) (sum #:none #u))
              ((and (<= (extract (car rs) #:start) p) (<= p (extract (car rs) #:end))) (sum #:found (car rs)))
              ((> (extract (car rs) #:start) p) (sum #:none #u))
              (else (go (cdr rs)))))))))

"The binder at point: of the reference there, or the binder itself (a
definition's name, a parameter). Its start, or -1."
(define* binder-at (subr spin (buffer) int)
  (lambda (b)
    (let-fields b ((annotation #:annotation) (point #:point)) (tagcase (reference-at b)
      (#:found r (extract r #:binder-start))
      (#:none u
        ;; Point on a binder: some reference names it.
        (let ((p point))
          (loop go spin ((rs references (extract annotation #:references))) int
            (cond ((null? rs) -1)
                  ((and (>= (extract (car rs) #:binder-start) 0)
                        (<= (extract (car rs) #:binder-start) p) (<= p (extract (car rs) #:binder-end)))
                   (extract (car rs) #:binder-start))
                  (else (go (cdr rs)))))))))))

(hide (define* merge-uses (subr spin (text-faces text-faces) text-faces)
  (lambda (a b)
    (cond ((null? a) b)
          ((null? b) a)
          ((<= (extract (car a) #:start) (extract (car b) #:start)) (cons (car a) (merge-uses (cdr a) b)))
          (else (cons (car b) (merge-uses a (cdr b))))))))

"The binder at `start`, and every use of it, as faces, in order."
(define* uses-of (subr spin (buffer int) text-faces)
  (lambda (b start)
    (let ((rs (extract (extract b #:annotation) #:references)))
      (letrec ((end-of (subr spin (references) int)
                 (lambda (rs) (cond ((null? rs) start)
                                    ((= (extract (car rs) #:binder-start) start) (extract (car rs) #:binder-end))
                                    (else (end-of (cdr rs))))))
               (go (subr spin (references) text-faces)
                 (lambda (rs)
                   (cond ((null? rs) nil)
                         ;; Each use, not the binder's own reference (resolve.fx's `introduced`).
                         ((and (= (extract (car rs) #:binder-start) start) (not (= (extract (car rs) #:start) start)))
                          (cons (product (#:start (extract (car rs) #:start)) (#:end (extract (car rs) #:end)) (#:face 'use))
                                (go (cdr rs))))
                         (else (go (cdr rs)))))))
        (merge-uses (list (product (#:start start) (#:end (end-of rs)) (#:face 'binder))) (go rs))))))

"M-?: the binder at point and its uses marked, and how many said."
(define-buffer-command (show-uses) (b)
  (let ((at (binder-at b)))
    (if (< at 0)
        (say (with-marks b nil) "No binder here in this file")
        (let ((ms (uses-of b at)))
          (say (with-marks b ms)
               (string-append (int->string (- (length ms) 1)) " uses here; M-n, M-p to move among them"))))))

"M-n, M-p: point to the next mark after point (`dir` 1) or the last
before it (-1)."
(define-buffer-command (next-mark (dir int)) (b)
  (let-fields b ((point #:point) (marks #:marks)) (let ((p point) (ms marks))
    (letrec ((after (subr spin (text-faces) int)
               (lambda (ms) (cond ((null? ms) -1) ((> (extract (car ms) #:start) p) (extract (car ms) #:start)) (else (after (cdr ms))))))
             (before (subr spin (text-faces int) int)
               (lambda (ms best) (cond ((null? ms) best)
                                       ((< (extract (car ms) #:end) p) (before (cdr ms) (extract (car ms) #:start)))
                                       ((and (< (extract (car ms) #:start) p) (not (<= p (extract (car ms) #:end))))
                                        (before (cdr ms) (extract (car ms) #:start)))
                                       (else best)))))
      (if (null? ms)
          (say b "No uses marked (M-? marks them)")
          (let ((to (if (> dir 0) (after ms) (before ms -1))))
            (if (< to 0) (say b "No more") (done (with-point b to)))))))))

;;; ------------------------------------------------------------ messages to a buffer

"Point put at `p`, and the mark at `m` (-1: none): a mouse's click, or
its drag from `m` to `p`."
(define-buffer-msg (point-set (p int) (m int)) (b)
  (let ((b2 (with-mark (with-point b p) m)))
    (reply-with b2 (notify b2))))

"A subscriber added, and sent a snapshot now."
(define-buffer-msg (subscribe (id int) (s subscriber)) (b)
  (let-fields b ((text #:text) (point #:point) (mark #:mark) (revision #:revision) (modified #:modified) (undo #:undo) (subscribers #:subscribers)) (reply-with (buffer-of b text point mark revision
                         modified undo
                         (cons (product (#:id id) (#:send s)) subscribers))
              (list (s (snapshot-of b))))))

"The subscriber `id` taken off."
(define-buffer-msg (unsubscribe (id int)) (b)
  (let-fields b ((text #:text) (point #:point) (mark #:mark) (revision #:revision) (modified #:modified) (undo #:undo) (subscribers #:subscribers)) (same (buffer-of b text point mark revision
                   modified undo
                   (loop go spin ((ss (listof subscription acyclic) subscribers)) (listof subscription acyclic)
                     (cond ((null? ss) nil)
                           ((= (extract (car ss) #:id) id) (go (cdr ss)))
                           (else (cons (car ss) (go (cdr ss))))))))))

"Each subscriber's command, sent `b`'s snapshot."
(define* notify (subr turn-eff (buffer) cmds)
  (lambda (b)
    (let ((snap (snapshot-of b)))
      (loop go turn-eff ((ss (listof subscription acyclic) (extract b #:subscribers))) cmds
        (if (null? ss) nil (cons ((extract (car ss) #:send) snap) (go (cdr ss))))))))

"`a`, from a party outside, kept if it is of the text as it is now, and
the subscribers sent a snapshot that has it; else dropped (the text
changed since, and the party will be sent the new text)."
(define-buffer-msg (annotate (a annotation)) (b)
  (if (= (extract a #:revision) (extract b #:revision))
      (let ((b2 (buffer-but b (annotation a))))
        (reply-with b2 (notify b2)))
      (same b)))

"Undo history `u` with each text marked modified: none is the file's
text now (after a save, or a revert)."
(define* all-modified (subr spin ((listof undo-entry acyclic)) (listof undo-entry acyclic))
  (lambda (u)
    (if (null? u) nil
        (let ((e (car u)))
          (cons (undo-entry-but e (modified #t))
                (all-modified (cdr u)))))))

"Message for a buffer: its text as of revision `rev` is in its file now;
not modified, if it has not changed since."
(define-buffer-msg (marked-saved (rev int)) (b)
  (let-fields b ((revision #:revision) (text #:text) (point #:point) (mark #:mark) (undo #:undo) (subscribers #:subscribers)) (if (= revision rev)
      (let ((b2 (buffer-of b text point mark rev #f
                           (all-modified undo) subscribers)))
        (reply-with b2 (notify b2)))
      (same b))))
