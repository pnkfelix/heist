;;; files.fx: working across several files and buffers.
;;;
;;;   C-x d, C-x C-f DIR   a listing of a directory (Yank's dired): each
;;;                        name's kind and permissions, size, time (UTC)
;;;   RET, f, e, o, ^      in a listing: the file on this line visited (o:
;;;                        in another window); ^ the directory above
;;;   m, u, DEL, U, d      marked *, unmarked (DEL: up a line first), all
;;;                        unmarked; flagged D
;;;   x, D                 those flagged D deleted; D: those marked, or
;;;                        this line's -- after asking; a directory whole
;;;   R, C, +              those marked, or this line's, renamed (moved) or
;;;                        copied; a directory made, and its parents
;;;                        (as Yank's: by `rm -r`, `mv`, `cp -R`, `mkdir -p`)
;;;   g in a listing       the listing read again, marks and point kept
;;;   RET in *Buffer List* the buffer on this line, shown
;;;   C-x s                each file changed and not saved, saved if you say so
;;;   M-x revert-buffer    the buffer's file read again
;;;   C-x d, M-x dired     a directory read, and its listing visited
;;;   C-x C-d              a directory's names (`ls -F`), shown in *Directory*
;;;   C-x C-f, C-x b       a file visited (a directory: its listing), a buffer
;;;                        switched to (from frame.fx, with those below)
;;;   C-x C-b              *Buffer List*
;;;   C-x C-w, C-x k       the buffer written to a file named; a buffer killed
;;;   M-g g, C-x C-c       a line gone to; the editor left, unsaved files asked of
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)
                    (m-process (load-moduleof "process.fx" m-lower m-mid) #:qualified)))
(hide (import m-lower m-base m-buffer m-keymap))
(hide (import m-mid m-frame))
(hide (import m-keymap define-key! define-buffer-key!))
(hide (import m-base file-kind empty-rope directory-of spawn-actor tell tell! actor-state reply-with string->rope rope-length rope-insert
              rope-delete rope-ref rope-substring rope-line-start rope-line-end rope-line-of
              rope-line-count base-name (type actor reply cmds rope strings)
              (effect turn-eff cmd-eff)))
(hide (import m-buffer insert-string add-buffer-attacher! own-file? runs-as subscribe attach-to-buffer set-visited-file new-buffer buffer-of with-text with-point done goto-line notify all-modified
              (type buffer command snapshot)))

(hide (import m-frame start-directory frame-of running replace-text find-buffer same-actor? unique-name buffer-made find-file-buffer with-echo selected-window draw echo in-buffer show-buffer and-then
 other-window-or-split show-other-window read-completing read-string
 expand-file-name file-text listing-name-column 
 listing-of listing-text save-buffer-to
 define-command! 
 (type windows buffer-info buffer-infos frame frame-action file-facts)))
(hide (import m-process run-command! run-in-buffer selected-directory))
(hide (define kit-images (load-module "../kit/images.fx"))
      (import kit-images base64-encode image-dimensions svg? svg-literal bytes->text))

"What a buffer's mode line says after its line number when its file is one
the running editor is made of (buffer.fx's own files): `[heist]` if its
text is what the editor runs, `[heist: differs]` if not (edited since, or
a definition of it made the editor's from elsewhere). Nothing for any
other file: text the editor only shows."
(define* own-file-note (subr cmd-eff (string rope) string)
  (lambda (file text)
    (let ((r (runs-as file text)))
      (cond ((eq? r 'running) "   [heist]")
            ((eq? r 'differs) "   [heist: differs]")
            (else "")))))

;; Each buffer of a file, as it is made: its mode line's note set (or
;; cleared: its name may have been another file's), and for an own file,
;; set again at each revision, before its views lay it out.
(add-buffer-attacher!
 (lambda ((b (actor buffer)) (name string) (file string) (new bool))
   (if (string=? file "") nil
       (list (lambda ()
               (begin
                 (m-mid::m-view::set-mode-note! name (own-file-note file (extract (actor-state b) #:text)))
                 (if (own-file? file)
                     (tell! b (subscribe -1 (lambda ((s snapshot))
                                              (lambda () (m-mid::m-view::set-mode-note! (extract s #:name) (own-file-note file (extract s #:text)))))))
                     #u)))))))

(hide (import-with-syntax m-lower::m-buffer (only define-buffer-command define-buffer-msg)))
(hide (import-with-syntax m-mid::m-frame (only define-frame-command frame-lambda)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-prefix?)
      (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member? map any))

"The text of the line point is on in `st`, and its number."
(hide (define* point-line (subr spin (buffer) (productof (#:text string) (#:line int)))
  (lambda (st)
    (let-fields st ((text #:text) (point #:point)) (let* ((t text) (i (rope-line-of t point)))
      (product (#:text (rope-substring t (rope-line-start t i) (rope-line-end t i))) (#:line i)))))))

"RET, f, e in a listing: the name on this line visited, relative to the
directory the listing is of; o, in another window."
(hide (define-frame-command (listing-visit (other bool)) (fr f)
  (let* ((st (actor-state (extract (selected-window f) #:buffer)))
         (l (point-line st))
         (s (extract l #:text))
         (dir (extract st #:file)))
    (tagcase (if (= (extract l #:line) 0) (sum #:none #u) (listing-name s))
      (#:none u (draw (with-echo f "No file on this line")))
      (#:some name
        (let ((file (if (string=? name "..") (simplify-directory (string-append dir "../")) (string-append dir name))))
          (if other
              (and-then fr ((other-window-or-split) fr f) (frame-lambda (fr f) (visit-file fr f file)))
              (visit-file fr f file))))))))

"^ in a listing: the directory above listed."
(hide (define-frame-command (listing-up) (fr f)
  (let ((dir (extract (actor-state (extract (selected-window f) #:buffer)) #:file)))
    (if (string=? dir "/")
        (draw (with-echo f "No directory above /"))
        (visit-file fr f (simplify-directory (string-append dir "../")))))))

"A listing's names and their marks: those of its lines with a mark."
(hide (define* listing-marks (subr spin (rope) (listof (productof (#:name string) (#:mark char)) acyclic))
  (lambda (t)
    (loop go spin ((line int 2)) (listof (productof (#:name string) (#:mark char)) acyclic)
      (if (>= line (- (rope-line-count t) 1)) nil
          (let ((s (rope-substring t (rope-line-start t line) (rope-line-end t line))))
            (tagcase (listing-name s)
              (#:some name (if (and (> (string-length s) 0) (not (char=? (string-ref s 0) #\space)) (not (string=? name "..")))
                             (cons (product (#:name name) (#:mark (string-ref s 0))) (go (+ line 1)))
                             (go (+ line 1))))
              (#:none u (go (+ line 1))))))))))

"Message for a listing: its text made `t`, point on line `line`, at its
name. Not a change: not modified, not undone."
(hide (define-buffer-msg (listing-refilled (t rope) (line int)) (b)
  (let-fields b ((revision #:revision) (undo #:undo) (subscribers #:subscribers)) (let* ((n (max 0 (min line (- (rope-line-count t) 1))))
         (b2 (buffer-of b t (min (rope-line-end t n) (+ (rope-line-start t n) listing-name-column)) -1
                        (+ 1 revision) #f undo subscribers)))
    (reply-with b2 (notify b2))))))

"In a command: listing buffer `b` (of `dir`) made again, its marks kept
(`marks`), point at the file `at`, else at the first."
(hide (define* listing-refill! (subr cmd-eff ((actor buffer) string (listof (productof (#:name string) (#:mark char)) acyclic) string) unit)
  (lambda (b dir marks at)
    (let ((l (listing-of dir marks at)))
      (let-fields l ((text #:text) (line #:line)) (tell! b (listing-refilled (string->rope text) line)))))))

"g in a listing (Yank's dired-revert): the directory listed again, its
marks kept on the files still there, point at the file it was at."
(define-frame-command (dired-revert) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (st (actor-state b))
         (here (tagcase (listing-name (extract (point-line st) #:text)) (#:some n n) (#:none u "")))
         (marks (listing-marks (extract st #:text))))
    (reply-with f (list (lambda () (listing-refill! b (extract st #:file) marks here))))))

"U in a listing: every mark and flag taken off."
(hide (define-buffer-command (dired-unmark-all) (b)
  (let-fields b ((point #:point) (mark #:mark) (revision #:revision) (modified #:modified) (undo #:undo) (subscribers #:subscribers) (text #:text)) (let* ((t text)
         (t2 (loop go spin ((t rope t) (line int 2)) rope
               (if (>= line (- (rope-line-count t) 1)) t
                   (let ((ls (rope-line-start t line)))
                     (go (if (and (< ls (rope-length t)) (not (char=? (rope-ref t ls) #\space)))
                             (rope-insert (rope-delete t ls (+ ls 1)) ls " ")
                             t)
                         (+ line 1)))))))
    (done (buffer-of b t2 point mark (+ 1 revision) modified
                     undo subscribers))))))

"The names a listing's command acts on: those marked *, else the one on
point's line."
(hide (define* listing-targets (subr spin (buffer) strings)
  (lambda (st)
    (let ((marked (loop go spin ((ms (listof (productof (#:name string) (#:mark char)) acyclic) (listing-marks (extract st #:text)))) strings
                    (cond ((null? ms) nil)
                          ((char=? (extract (car ms) #:mark) #\*) (cons (extract (car ms) #:name) (go (cdr ms))))
                          (else (go (cdr ms)))))))
      (if (pair? marked) marked
          (let ((l (point-line st)))
            (let-fields l ((line #:line) (text #:text)) (tagcase (if (< line 2) (sum #:none #u) (listing-name text))
              (#:some n (if (string=? n "..") nil (list n)))
              (#:none u nil)))))))))

"Names `ns` said: the one, or how many."
(hide (define* describe-names (subr spin (strings) string)
  (lambda (ns) (if (and (pair? ns) (null? (cdr ns))) (car ns) (string-append (int->string (length ns)) " files")))))

"What a file operation gave: done, or why not."
(define-type fs-outcome (sumof (#:done unit) (#:failed string)))
(hide (define* directory? (subr (io fs-read) (string) bool)
  (lambda (path) (tagcase (the (sumof (#:info file-facts) (#:failed io-error)) (file-info path))
                   (#:info i (tagcase (extract i #:kind) (#:directory u #t) (else y #f)))
                   (#:failed e #f)))))

"After a listing's operation: the listing of `dir` made again, marks
`marks` kept, and `said` (or the failure) in the echo area."
(hide (define* after-listing-op! (subr cmd-eff ((actor frame) (actor buffer) string (listof (productof (#:name string) (#:mark char)) acyclic) string fs-outcome string) unit)
  (lambda (fr b dir marks at outcome said)
    (begin (listing-refill! b dir marks at)
      (tell! fr (echo (tagcase outcome (#:done u said) (#:failed m m))))))))

"A question answered y or n, then `yes` done."
(hide (define* if-yes (subr turn-eff (frame string frame-action) (reply frame))
  (lambda (f question yes)
    (read-string f (string-append question "(y or n) ") ""
                 (lambda ((fr (actor frame)) (f frame) (answer string))
                   (if (string=? answer "y") (yes fr f) (draw (with-echo f ""))))))))

"D in a listing: the files marked deleted, or the one on point's line,
after asking; x, those flagged D. A directory with what is in it."
(hide (define-frame-command (dired-delete (flagged bool)) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (st (actor-state b))
         (dir (extract st #:file))
         (marks (listing-marks (extract st #:text)))
         (ns (if flagged
                 (loop go spin ((ms (listof (productof (#:name string) (#:mark char)) acyclic) marks)) strings
                   (cond ((null? ms) nil)
                         ((char=? (extract (car ms) #:mark) #\D) (cons (extract (car ms) #:name) (go (cdr ms))))
                         (else (go (cdr ms)))))
                 (listing-targets st))))
    (cond ((and flagged (null? ns)) (draw (with-echo f "(No deletions requested)")))
          ((null? ns) (draw (with-echo f "No file on this line")))
          (else
           (if-yes f (string-append "Delete " (describe-names ns) (if flagged " flagged? " "? "))
                   (frame-lambda (fr f)
                     (reply-with f (list (lambda ()
                                           (after-listing-op! fr b dir marks ""
                                                              (run-command! (append (list "rm" "-r" "--") ns) dir)
                                                              (string-append "Deleted " (describe-names ns)))))))))))))

"R (`copy` #f) and C (#t) in a listing: the files marked, or the one on
point's line, renamed (moved) or copied to a name read: one, to it (into
it, if a directory); several, into the directory read."
(hide (define-frame-command (dired-move-or-copy (copy bool)) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (st (actor-state b))
         (dir (extract st #:file))
         (marks (listing-marks (extract st #:text)))
         (ns (listing-targets st)))
    (if (null? ns)
        (draw (with-echo f "No file on this line"))
        (read-completing f (string-append (if copy "Copy " "Rename ") (describe-names ns) " to: ") dir (sum #:files #u)
                         (lambda ((fr (actor frame)) (f frame) (typed string))
                           (let ((to (if (and (> (string-length typed) 0) (char=? (string-ref typed 0) #\/)) typed (string-append dir typed))))
                             (reply-with f (list (lambda ()
                                                   (let* ((into (directory? to))
                                                          (target (lambda ((n string))
                                                                    (if into (string-append to (if (char=? (string-ref to (- (string-length to) 1)) #\/) "" "/") n) to)))
                                                          ;; A directory into itself, or below itself, would
                                                          ;; never end (cp -R makes z/z/z/...).
                                                          (inside (lambda ((n string))
                                                                    (let ((src (simplify-directory (string-append dir n "/")))
                                                                          (dst (simplify-directory (string-append (target n) "/"))))
                                                                      (and (>= (string-length dst) (string-length src))
                                                                           (string=? (substring dst 0 (string-length src)) src)))))
                                                          (outcome (cond ((and (pair? (cdr ns)) (not into))
                                                                          (sum #:failed (string-append to " is not a directory")))
                                                                         ((any inside ns)
                                                                          (sum #:failed (string-append "Cannot " (if copy "copy " "move ")
                                                                                                     (describe-names ns)
                                                                                                     " into itself")))
                                                                         (else
                                                                          (run-command! (append (if copy (list "cp" "-R" "--") (list "mv" "--"))
                                                                                                (append ns (list to)))
                                                                                        dir)))))
                                                     (after-listing-op! fr b dir marks "" outcome
                                                                        (string-append (if copy "Copied " "Moved ") (describe-names ns))))))))))))))

"+ in a listing: a directory made, and its parents if need be."
(define-frame-command (dired-create-directory) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (st (actor-state b))
         (dir (extract st #:file))
         (marks (listing-marks (extract st #:text))))
    (read-completing f "Create directory: " dir (sum #:files #u)
                     (lambda ((fr (actor frame)) (f frame) (typed string))
                       (let ((path (if (and (> (string-length typed) 0) (char=? (string-ref typed 0) #\/)) typed (string-append dir typed))))
                         (reply-with f (list (lambda ()
                                               (after-listing-op! fr b dir marks (base-name path) (run-command! (list "mkdir" "-p" "--" path) dir)
                                                                  (string-append "Created " path))))))))))

"The buffer *Buffer List* names on line `s` (line `line` of it) -- the
longest name the line has after its flags -- if there is one."
(hide (define* buffer-named-on (subr spin (buffer-infos string int) (sumof (#:none unit) (#:found buffer-info)))
  (lambda (bs s line)
    (let ((rest (if (< (string-length s) 3) "" (substring s 3 (string-length s)))))
      (letrec ((go (subr spin (buffer-infos (sumof (#:none unit) (#:found buffer-info))) (sumof (#:none unit) (#:found buffer-info)))
                 (lambda (bs best)
                   (if (null? bs) best
                       (let ((name (extract (car bs) #:name)))
                         (go (cdr bs)
                             (if (and (string-prefix? (string-append name " ") rest)
                                      (tagcase best
                                        (#:found b (> (string-length name) (string-length (extract b #:name))))
                                        (#:none u #t)))
                                 (sum #:found (car bs))
                                 best)))))))
        (if (= line 0) (sum #:none #u) (go bs (sum #:none #u))))))))

"RET (and f) in *Buffer List*: the buffer on this line shown in this
window; o, in another."
(hide (define-frame-command (buffer-list-visit (other bool)) (fr f)
  (let ((l (point-line (actor-state (extract (selected-window f) #:buffer)))))
    (let-fields l ((text #:text) (line #:line)) (tagcase (buffer-named-on (extract f #:buffers) text line)
      (#:found info (let-fields info ((actor #:actor)) (if other (show-other-window fr f actor) (show-buffer fr f actor))))
      (#:none u (draw (with-echo f "No buffer on this line"))))))))

"In a list whose items start on line `first` (*Buffer List*'s 1, a
listing's 2): this line's flag (column 0) made `c` -- in *Buffer List*
D, to be killed by x, S, to be saved; in a listing * marked, D flagged to
delete; a space, neither -- then point moved `move` lines, to column
`column`; or, if `before`, moved up a line first (DEL). Not a change of
the buffer's: not modified, not undone."
(hide (define-buffer-command (line-flag (first int) (column int) (c char) (move int) (before bool)) (b)
  (let-fields b ((mark #:mark) (revision #:revision) (modified #:modified) (undo #:undo) (subscribers #:subscribers) (text #:text) (point #:point)) (let* ((t text)
         (last (- (rope-line-count t) 2))         ; the last item's line (the text ends with a newline)
         (here (rope-line-of t point))
         (line (if before (max first (- here 1)) here))
         (at (lambda ((t2 rope) (n int)) (min (rope-line-end t2 n) (+ (rope-line-start t2 n) column)))))
    (if (or (< line first) (> line last))
        (done (with-point b (at t (max first (min last line)))))
        (let* ((ls (rope-line-start t line))
               (t2 (rope-insert (rope-delete t ls (+ ls 1)) ls (char->string c)))
               (to (if before line (max first (min last (+ line move))))))
          (done (buffer-of b t2 (at t2 to) mark (+ 1 revision) modified
                           undo subscribers))))))))
(hide (define* buffer-list-flag (subr pure (char int bool) command)
  (lambda (c move before) (line-flag 1 0 c move before))))

"x in *Buffer List*: each buffer flagged S saved, each flagged D killed;
then the list made again."
(hide (define-frame-command (buffer-list-execute) (fr f)
  (let* ((t (extract (actor-state (extract (selected-window f) #:buffer)) #:text))
         (flagged (lambda ((flag char))
                    (loop go spin ((line int 1) (acc buffer-infos nil)) buffer-infos
                      (if (>= line (rope-line-count t)) acc
                          (let ((s (rope-substring t (rope-line-start t line) (rope-line-end t line))))
                            (go (+ line 1)
                                (if (and (> (string-length s) 0) (char=? (string-ref s 0) flag))
                                    (tagcase (buffer-named-on (extract f #:buffers) s line)
                                      (#:found info (cons info acc))
                                      (#:none u acc))
                                    acc)))))))
         (to-save (flagged #\S))
         (saves (loop go turn-eff ((bs buffer-infos to-save)) cmds
                  (if (null? bs) nil
                      (cons (tell (extract (car bs) #:actor) (save-buffer-to fr (extract (car bs) #:actor)))
                            (go (cdr bs))))))
         (killed (loop go turn-eff ((f frame f) (bs buffer-infos (flagged #\D))) (reply frame)
                   (if (null? bs) (draw f)
                       (and-then fr (kill-buffer-info fr f (car bs))
                                 (frame-lambda (fr f) (go f (cdr bs)))))))
         (listed ((list-buffers-saving (map (lambda ((i buffer-info)) (extract i #:actor)) to-save)) fr (extract killed #:state))))
    (let-fields listed ((state #:state) (cmds #:cmds)) (reply-with state (append saves (append (extract killed #:cmds) cmds)))))))

"g in *Buffer List*: the list made again, point on the same line."
(hide (define-frame-command (buffer-list-refresh) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (line (extract (point-line (actor-state b)) #:line))
         (r ((list-buffers) fr f)))
    (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (append cmds (list (tell b (in-buffer fr (goto-line (+ line 1)))))))))))

"Message for a buffer: its text replaced by `t`, read again from its file:
point kept where it can be, not modified, the old text kept for undo."
(hide (define-buffer-msg (reverted (t rope)) (b)
  (let* ((b1 (with-text b t (extract b #:point)))
         (b2 (buffer-of b1 t (extract b1 #:point) (extract b1 #:mark) (extract b1 #:revision) #f
                        (all-modified (extract b1 #:undo)) (extract b1 #:subscribers))))
    (reply-with b2 (notify b2)))))

"M-x revert-buffer, g in a listing: the selected buffer's file (or
directory) read again."
(define-frame-command (revert-buffer) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (file (extract (actor-state b) #:file))
         (n (string-length file)))
    (cond ((= n 0) (draw (with-echo f "Buffer does not visit a file")))
          ((char=? (string-ref file (- n 1)) #\/)
           (reply-with f (list (lambda () (tell! b (reverted (string->rope (listing-text file))))))))
          (else
           (reply-with f (list (lambda ()
                                 (let ((got (file-text file)))
                                   (let-fields got ((found #:found) (text #:text)) (if found
                                       (begin (tell! b (reverted text))
                                         (tell! fr (echo (string-append "Reverted " file))))
                                       (tell! fr (echo (string-append "No file " file)))))))))))))

"The buffers visiting files (not listings) changed and not saved."
(hide (define* unsaved-buffers (subr turn-eff (buffer-infos) buffer-infos)
  (lambda (bs)
    (cond ((null? bs) nil)
          ((let* ((file (extract (car bs) #:file)) (n (string-length file)))
             (and (> n 0) (not (char=? (string-ref file (- n 1)) #\/))
                  (extract (actor-state (extract (car bs) #:actor)) #:modified)))
           (cons (car bs) (unsaved-buffers (cdr bs))))
          (else (unsaved-buffers (cdr bs)))))))

"C-x s: each of `todo` asked about, and saved if the answer is y; ! saves
it and the rest, q the rest not. `saved`: how many so far."
(hide (define* save-some (subr turn-eff ((actor frame) frame buffer-infos int) (reply frame))
  (lambda (fr f todo saved)
    (let ((save (lambda ((info buffer-info)) (let-fields info ((actor #:actor)) (tell actor (save-buffer-to fr actor))))))
      (if (null? todo)
          (draw (with-echo f (if (= saved 0) "(No files need saving)"
                                 (string-append "Saved " (int->string saved) (if (= saved 1) " file" " files")))))
          (read-string f (string-append "Save file " (extract (car todo) #:file) "? (y, n, !, q) ") ""
                       (lambda ((fr (actor frame)) (f frame) (answer string))
                         (cond ((string=? answer "y")
                                (let ((r (save-some fr f (cdr todo) (+ saved 1))))
                                  (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (cons (save (car todo)) cmds)))))
                               ((string=? answer "!")
                                (let ((r (save-some fr f nil (+ saved (length todo)))))
                                  (let-fields r ((state #:state) (r-cmds #:cmds)) (reply-with state
                                              (append (loop go turn-eff ((bs buffer-infos todo)) cmds
                                                        (if (null? bs) nil (cons (save (car bs)) (go (cdr bs)))))
                                                      r-cmds)))))
                               ((string=? answer "q") (save-some fr f nil saved))
                               (else (save-some fr f (cdr todo) saved))))))))))

(define-frame-command (save-some-buffers) (fr f)
  (save-some fr f (unsaved-buffers (extract f #:buffers)) 0))

"Directory name `typed`, absolute, without its last `/`."
(hide (define* typed-directory (subr spin (string string) string)
  (lambda (typed dir)
    (let* ((d (expand-file-name typed dir)) (n (string-length d)))
      (if (and (> n 1) (char=? (string-ref d (- n 1)) #\/)) (substring d 0 (- n 1)) d)))))

"C-x d: a directory read, and its listing visited."
(define-frame-command (dired) (fr f)
  (let ((dir (selected-directory f)))
    (read-completing f "Dired (directory): " dir (sum #:files #u)
                     (lambda ((fr (actor frame)) (f frame) (typed string))
                       (visit-file fr f (typed-directory typed dir))))))

"C-x C-d: a directory read, and its names (`ls -F`) shown in *Directory*,
the selected window staying selected."
(define-frame-command (list-directory) (fr f)
  (let ((dir (selected-directory f)))
    (read-completing f "List directory: " dir (sum #:files #u)
                     (lambda ((fr (actor frame)) (f frame) (typed string))
                       (let ((d (string-append (typed-directory typed dir) "/")))
                         (run-in-buffer fr f "*Directory*" "command" (list "ls" "-F" d) d
                                        (string-append "Directory " d "\n") #f))))))

;;; ------------------------------------------------------------ visiting, writing and killing (from frame.fx)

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

"The name on listing line `s`, if it has one: without a directory's `/`
or a link's ` -> target`."
(define* listing-name (subr spin (string) (sumof (#:none unit) (#:some string)))
  (lambda (s)
    (let ((n (string-length s)))
      (if (<= n listing-name-column)
          (sum #:none #u)
          (let* ((rest (substring s listing-name-column n))
                 (arrow (if (char=? (string-ref s 2) #\l) (string-search rest " -> " 0) -1))
                 (name (if (>= arrow 0) (substring rest 0 arrow) rest))
                 (m (string-length name)))
            (cond ((string=? name "../") (sum #:some ".."))
                  ((and (> m 1) (char=? (string-ref name (- m 1)) #\/)) (sum #:some (substring name 0 (- m 1))))
                  (else (sum #:some name))))))))

"Visit `file`: the buffer that visits it, shown; else, in a command, the
file read into a new buffer -- or, if it is a directory, its listing."
(define* visit-file (subr turn-eff ((actor frame) frame string) (reply frame))
  (lambda (fr f file)
    (let-fields f ((buffers #:buffers)) (tagcase (find-file-buffer buffers file)
      (#:found info (show-buffer fr f (extract info #:actor)))
      (#:none u
        (tagcase (find-file-buffer buffers (string-append file "/"))
          (#:found info (show-buffer fr f (extract info #:actor)))
          (#:none u2
            (reply-with f
                        (list (lambda ()
                                (if (tagcase (the (sumof (#:names (listof string @pf)) (#:failed io-error)) (list-dir file))
                                      (#:names ns #t) (#:failed e #f))
                                    (let* ((dir (let ((d (simplify-directory (string-append file "/"))))
                                                  ;; `.` alone, where no directory is known: itself.
                                                  (if (string=? d "") "./" d)))
                                           (name (string-append (base-name (substring dir 0 (- (string-length dir) 1))) "/"))
                                           (t (string->rope (listing-text dir)))
                                           ;; Point at the first name after `../`.
                                           (b (spawn-actor name (with-point (new-buffer name dir t)
                                                                            (min (rope-line-end t (min 2 (- (rope-line-count t) 1)))
                                                                                 (+ listing-name-column (rope-line-start t (min 2 (- (rope-line-count t) 1)))))))))
                                      (tell! fr (buffer-made fr name dir b)))
                                    (let* ((name (unique-name buffers (base-name file)))
                                           (got (file-text file))
                                           (b (spawn-actor name (new-buffer name file (extract got #:text)))))
                                      (begin
                                        (tell! fr (buffer-made fr name file b))
                                        (if (extract got #:found) #u (tell! fr (echo "(New file)"))))))))))))))))

(define-frame-command (find-file) (fr f)
  (let ((dir (let ((b (selected-window f)))
               (loop dir-of (maxeff spin (read @ed)) ((bs buffer-infos (extract f #:buffers))) string
                 (cond ((null? bs) (get start-directory))
                       ((same-actor? (extract (car bs) #:actor) (extract b #:buffer))
                        (let ((d (directory-of (extract (car bs) #:file)))) (if (string=? d "") (get start-directory) d)))
                       (else (dir-of (cdr bs))))))))
    (read-completing f "Find file: " dir (sum #:files #u)
                 (lambda ((fr (actor frame)) (f frame) (typed string))
                   (let* ((file (expand-file-name typed dir))
                          (n (string-length file)))
                     ;; A directory's name with or without its last `/`.
                     (visit-file fr f (if (and (> n 1) (char=? (string-ref file (- n 1)) #\/))
                                          (substring file 0 (- n 1))
                                          file)))))))

(define-frame-command (switch-to-buffer) (fr f)
  (let-fields f ((buffers #:buffers)) (let* ((current (extract (selected-window f) #:buffer))
         (other (loop go spin ((bs buffer-infos buffers)) string
                  (cond ((null? bs) "")
                        ((same-actor? (extract (car bs) #:actor) current) (go (cdr bs)))
                        (else (extract (car bs) #:name))))))
    (read-completing f (string-append "Switch to buffer" (if (string=? other "") "" (string-append " (default " other ")")) ": ")
                 ""
                 (sum #:names (loop go spin ((bs buffer-infos buffers)) strings
                              (if (null? bs) nil (cons (extract (car bs) #:name) (go (cdr bs))))))
                 (lambda ((fr (actor frame)) (f frame) (name string))
                   (let ((name (if (string=? name "") other name)))
                     (tagcase (find-buffer (extract f #:buffers) name)
                       (#:found info (show-buffer fr f (extract info #:actor)))
                       (#:none u
                         (let ((b (spawn-actor name (new-buffer name "" empty-rope))))
                           (reply-with f (list (lambda () (tell! fr (buffer-made fr name "" b))))))))))))))

"*Buffer List*: each buffer's name, whether modified, and its file."
(define* list-buffers (subr (maxeff (read @globals) spin) () frame-action) (lambda () (list-buffers-saving nil)))

"*Buffer List*, with the buffers `saving` (being saved now, by x in it)
shown as not modified."
(define-frame-command (list-buffers-saving (saving (listof (actor buffer) acyclic))) (fr f)
  (let-fields f ((buffers #:buffers)) (let* ((lines (loop go turn-eff ((bs buffer-infos buffers)) strings
                  (if (null? bs)
                      nil
                      (let* ((info (car bs))
                             (st (actor-state (extract info #:actor)))
                             (name (extract info #:name)))
                        (let-fields info ((actor #:actor) (file #:file)) (let-fields st ((modified #:modified) (text #:text)) (cons (string-append (if (and modified
                                                      (not (member? actor saving same-actor?)))
                                                 " * " "   ")
                                             name
                                             (if (< (string-length name) 24)
                                                 (substring "                        " 0 (- 24 (string-length name)))
                                                 " ")
                                             (let ((size (int->string (rope-length text))))
                                               (string-append size (if (< (string-length size) 8)
                                                                       (substring "        " 0 (- 8 (string-length size)))
                                                                       " ")))
                                             file "\n")
                              (go (cdr bs)))))))))
         (text (string->rope (apply string-append (the strings (cons " M Name                    Size    File\n" lines)))))
         (name "*Buffer List*"))
    (tagcase (find-buffer buffers name)
      (#:found info (let-fields info ((actor #:actor)) (reply-with f (list (tell actor (replace-text text))
                                      (tell fr (lambda ((f frame)) (show-buffer fr f actor)))))))
      (#:none u (let ((b (spawn-actor name (new-buffer name "" text))))
                (reply-with f (list (lambda () (tell! fr (buffer-made fr name "" b)))))))))))

"C-x C-c: the editor ended -- after asking, if a buffer visiting a file
has changes not saved."
(hide (define-frame-command (save-buffers-kill-editor) (fr f)
  (let ((unsaved (loop go turn-eff ((bs buffer-infos (extract f #:buffers))) strings
                   (cond ((null? bs) nil)
                         ((and (not (string=? (extract (car bs) #:file) ""))
                               (extract (actor-state (extract (car bs) #:actor)) #:modified))
                          (cons (extract (car bs) #:name) (go (cdr bs))))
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
                       (reply-with f (list (tell (extract (selected-window f) #:buffer) (in-buffer fr (goto-line n)))))))))))

"C-x C-w: the buffer written to another file, which it visits from then on,
its kind the new file's."
"M-x insert-image: a file name read, and the image inserted at point as an
tagged literal (kit/literals.fx), which s7st reads as the image and the
editor shows as the picture (view.fx): `#Limg\"…\"`, the base64 of the
file; or, of an SVG, `#Lsvg\"…\"`, its text."
(hide (define-frame-command (insert-image) (fr f)
  (let ((b (extract (selected-window f) #:buffer)))
    (read-completing f "Insert image (file): " (selected-directory f) (sum #:files #u)
                 (lambda ((fr (actor frame)) (f frame) (typed string))
                   (let ((file (expand-file-name typed (selected-directory f))))
                     (reply-with f (list (lambda ()
                                           (tagcase (the (sumof (#:data (bytevectorof @ed)) (#:failed io-error)) (read-file file))
                                             (#:data d
                                               (let* ((n (bytevector-length d))
                                                      (bytes (list->string
                                                              (loop go (maxeff (read @ed) spin) ((i int (- n 1)) (acc (listof char acyclic) nil)) (listof char acyclic)
                                                                (if (< i 0) acc (go (- i 1) (cons (integer->char (u8->int (bytevector-u8-ref d i))) acc))))))
                                                      (size (image-dimensions bytes)))
                                                 (cond ((> (extract size #:width) 0)
                                                        (tell! b (in-buffer fr (insert-string (string-append "#Limg\"" (base64-encode bytes) "\"")))))
                                                       ;; An SVG: its text, readable where the file is read as text.
                                                       ((svg? bytes) (tell! b (in-buffer fr (insert-string (svg-literal (bytes->text bytes))))))
                                                       (else (tell! fr (echo (string-append file " is not an image (PNG, JPEG, GIF, BMP, WebP, SVG)")))))))
                                             (#:failed e (tell! fr (echo (string-append "Could not read " file ": " (extract e #:detail)))))))))))))))
(define-command! "insert-image" (sum #:on-frame (insert-image)))

(hide (define-frame-command (write-file-command) (fr f)
  (let ((b (extract (selected-window f) #:buffer)))
    (read-completing f "Write file: " (directory-of (extract (actor-state b) #:file)) (sum #:files #u)
                 (lambda ((fr (actor frame)) (f frame) (typed string))
                   (let-fields f ((windows #:windows) (selected #:selected) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini)) (let ((file (expand-file-name typed (directory-of (extract (actor-state b) #:file)))))
                     (reply-with (frame-of f windows selected
                                           (loop go spin ((bs buffer-infos buffers)) buffer-infos
                                             (cond ((null? bs) nil)
                                                   ((same-actor? (extract (car bs) #:actor) b)
                                                    (cons (product (#:name (base-name file)) (#:file file) (#:actor b)) (cdr bs)))
                                                   (else (cons (car bs) (go (cdr bs))))))
                                           next-id echo prefix mini)
                                 (append
                                  (list (tell b (in-buffer fr (set-visited-file file)))
                                        (tell b (save-buffer-to fr b)))
                                  ;; Of a kind it was not (a.txt written as a.fx): its
                                  ;; analyses attached, once its kind is the new one.
                                  (if (or (string=? (file-kind file) (extract (actor-state b) #:kind))
                                          (string=? (file-kind file) ""))
                                      nil
                                      (list (tell b (lambda ((st buffer))
                                                      (reply-with st (attach-to-buffer b (base-name file) file #f)))))))))))))))

"A buffer killed: no longer listed, and the windows that showed it
showing another, or *scratch* made anew."
(define* kill-buffer-info (subr turn-eff ((actor frame) frame buffer-info) (reply frame))
  (lambda (fr f info)
    (let-fields f ((f-buffers #:buffers) (f-windows #:windows) (f-selected #:selected) (f-next-id #:next-id) (f-prefix #:prefix) (f-mini #:mini)) (let-fields info ((actor #:actor) (info-name #:name)) (let ((name info-name))
      (let* ((gone actor)
             (rest (loop go spin ((bs buffer-infos f-buffers)) buffer-infos
                     (cond ((null? bs) nil)
                           ((same-actor? (extract (car bs) #:actor) gone) (go (cdr bs)))
                           (else (cons (car bs) (go (cdr bs)))))))
             (f2 (frame-of f f-windows f-selected rest f-next-id
                           (string-append "Killed " name) f-prefix f-mini)))
        (if (null? rest)
            ;; The last: *scratch* made, then shown where it was.
            (let ((b (spawn-actor "*scratch*" (new-buffer "*scratch*" "" empty-rope))))
              (reply-with f2 (list (lambda () (tell! fr (buffer-made fr "*scratch*" "" b))))))
            ;; Each window that showed it shows the first other buffer.
            (let ((other (extract (car rest) #:actor)))
              (loop swap turn-eff ((f frame f2) (ws windows (extract f2 #:windows))) (reply frame)
                (let-fields f ((windows #:windows) (buffers #:buffers) (next-id #:next-id) (echo #:echo) (prefix #:prefix) (mini #:mini) (selected #:selected)) (cond ((null? ws) (draw f))
                      ((same-actor? (extract (car ws) #:buffer) gone)
                       (let* ((sel (frame-of f windows (extract (car ws) #:id) buffers
                                             next-id echo prefix mini))
                              (r (show-buffer fr sel other))
                              (back (frame-of (extract r #:state) (extract (extract r #:state) #:windows)
                                              (if (= (extract (car ws) #:id) selected)
                                                  (extract (extract r #:state) #:selected) selected)
                                              buffers (extract (extract r #:state) #:next-id)
                                              echo prefix mini))
                              (more (swap back (cdr ws))))
                         (let-fields more ((state #:state) (cmds #:cmds)) (reply-with state (append (extract r #:cmds) cmds)))))
                      (else (swap f (cdr ws))))))))))))))

"C-x k: a buffer killed (the selected one, by default): no longer listed,
and the windows that show it showing another, or *scratch* made anew."
(hide (define-frame-command (kill-buffer-command) (fr f)
  (let ((current (extract (actor-state (extract (selected-window f) #:buffer)) #:name)))
    (read-string f (string-append "Kill buffer (default " current "): ") ""
                 (lambda ((fr (actor frame)) (f frame) (name string))
                   (let ((name (if (string=? name "") current name)))
                     (tagcase (find-buffer (extract f #:buffers) name)
                       (#:none u (draw (with-echo f (string-append "No buffer named " name))))
                       (#:found info (kill-buffer-info fr f info)))))))))


(define-command! "dired" (sum #:on-frame (dired)))
(define-command! "list-directory" (sum #:on-frame (list-directory)))
(define-key! "C-x d" "dired")
(define-key! "C-x C-d" "list-directory")
(define-command! "dired-find-file" (sum #:on-frame (listing-visit #f)))
(define-command! "dired-find-file-other-window" (sum #:on-frame (listing-visit #t)))
(define-command! "dired-up-directory" (sum #:on-frame (listing-up)))
(define-command! "dired-mark" (sum #:on-buffer (line-flag 2 listing-name-column #\* 1 #f)))
(define-command! "dired-unmark" (sum #:on-buffer (line-flag 2 listing-name-column #\space 1 #f)))
(define-command! "dired-unmark-backward" (sum #:on-buffer (line-flag 2 listing-name-column #\space -1 #t)))
(define-command! "dired-unmark-all-marks" (sum #:on-buffer (dired-unmark-all)))
(define-command! "dired-flag-file-deletion" (sum #:on-buffer (line-flag 2 listing-name-column #\D 1 #f)))
(define-command! "dired-do-flagged-delete" (sum #:on-frame (dired-delete #t)))
(define-command! "dired-do-delete" (sum #:on-frame (dired-delete #f)))
(define-command! "dired-do-rename" (sum #:on-frame (dired-move-or-copy #f)))
(define-command! "dired-do-copy" (sum #:on-frame (dired-move-or-copy #t)))
(define-command! "dired-create-directory" (sum #:on-frame (dired-create-directory)))
(define-command! "dired-revert" (sum #:on-frame (dired-revert)))
(define-command! "Buffer-menu-this-window" (sum #:on-frame (buffer-list-visit #f)))
(define-command! "Buffer-menu-other-window" (sum #:on-frame (buffer-list-visit #t)))
(define-command! "Buffer-menu-delete" (sum #:on-buffer (buffer-list-flag #\D 1 #f)))
(define-command! "Buffer-menu-delete-backwards" (sum #:on-buffer (buffer-list-flag #\D -1 #f)))
(define-command! "Buffer-menu-save" (sum #:on-buffer (buffer-list-flag #\S 1 #f)))
(define-command! "Buffer-menu-unmark" (sum #:on-buffer (buffer-list-flag #\space 1 #f)))
(define-command! "Buffer-menu-backup-unmark" (sum #:on-buffer (buffer-list-flag #\space -1 #t)))
(define-command! "Buffer-menu-execute" (sum #:on-frame (buffer-list-execute)))
(define-command! "Buffer-menu-refresh" (sum #:on-frame (buffer-list-refresh)))
(define-command! "revert-buffer" (sum #:on-frame (revert-buffer)))
(define-command! "save-some-buffers" (sum #:on-frame (save-some-buffers)))
(define-buffer-key! "<listing>" "RET" "dired-find-file")
(define-buffer-key! "<listing>" "g" "dired-revert")
(define-buffer-key! "<listing>" "m" "dired-mark")
(define-buffer-key! "<listing>" "u" "dired-unmark")
(define-buffer-key! "<listing>" "DEL" "dired-unmark-backward")
(define-buffer-key! "<listing>" "U" "dired-unmark-all-marks")
(define-buffer-key! "<listing>" "d" "dired-flag-file-deletion")
(define-buffer-key! "<listing>" "x" "dired-do-flagged-delete")
(define-buffer-key! "<listing>" "D" "dired-do-delete")
(define-buffer-key! "<listing>" "R" "dired-do-rename")
(define-buffer-key! "<listing>" "C" "dired-do-copy")
(define-buffer-key! "<listing>" "+" "dired-create-directory")
(define-buffer-key! "<listing>" "f" "dired-find-file")
(define-buffer-key! "<listing>" "e" "dired-find-file")
(define-buffer-key! "<listing>" "o" "dired-find-file-other-window")
(define-buffer-key! "<listing>" "^" "dired-up-directory")
(define-buffer-key! "<listing>" "n" "next-line")
(define-buffer-key! "<listing>" "SPC" "next-line")
(define-buffer-key! "<listing>" "p" "previous-line")
(define-buffer-key! "<listing>" "q" "quit-window")
(define-buffer-key! "*Buffer List*" "RET" "Buffer-menu-this-window")
(define-buffer-key! "*Buffer List*" "f" "Buffer-menu-this-window")
(define-buffer-key! "*Buffer List*" "o" "Buffer-menu-other-window")
(define-buffer-key! "*Buffer List*" "d" "Buffer-menu-delete")
(define-buffer-key! "*Buffer List*" "k" "Buffer-menu-delete")
(define-buffer-key! "*Buffer List*" "C-d" "Buffer-menu-delete-backwards")
(define-buffer-key! "*Buffer List*" "s" "Buffer-menu-save")
(define-buffer-key! "*Buffer List*" "u" "Buffer-menu-unmark")
(define-buffer-key! "*Buffer List*" "DEL" "Buffer-menu-backup-unmark")
(define-buffer-key! "*Buffer List*" "x" "Buffer-menu-execute")
(define-buffer-key! "*Buffer List*" "g" "Buffer-menu-refresh")
(define-buffer-key! "*Buffer List*" "n" "next-line")
(define-buffer-key! "*Buffer List*" "SPC" "next-line")
(define-buffer-key! "*Buffer List*" "p" "previous-line")
(define-buffer-key! "*Buffer List*" "q" "quit-window")
(define-key! "C-x s" "save-some-buffers")

;; Visiting, writing and killing, by name.
(define-command! "find-file" (sum #:on-frame (find-file)))
(define-command! "switch-to-buffer" (sum #:on-frame (switch-to-buffer)))
(define-command! "list-buffers" (sum #:on-frame (list-buffers)))
(define-command! "save-buffers-kill-terminal" (sum #:on-frame (save-buffers-kill-editor)))
(define-command! "goto-line" (sum #:on-frame (goto-line-command)))
(define-command! "write-file" (sum #:on-frame (write-file-command)))
(define-command! "kill-buffer" (sum #:on-frame (kill-buffer-command)))
