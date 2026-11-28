;;; help.fx: the editor describing itself, from frame.fx's tables of
;;; commands and keys (`commands`, `more-commands`, `keymap`, `more-keys`,
;;; `buffer-keys`) and of what each command does (`command-docs`, which
;;; each file adds to by `define-doc!`).
;;;
;;;   M-x apropos, C-h a    the commands whose names have each word typed,
;;;                         their keys, and what they do, in *Apropos*
;;;   M-x help, C-h ?       the help commands, in *Help*
;;;   C-h C-h               (help-for-help)
;;;   C-h f                 a command, its keys, and what it does, in *Help*
;;;   C-h k                 the same, for the command a key sequence runs
;;;   C-h w                 the keys a command is on, in the echo area
;;;   C-h b                 every key bound here, and its command, in *Help*
;;;
;;; FX-26 keeps no docstrings at run time, so what a command does is said
;;; again here, a line for each (`define-doc!`); a file adding commands
;;; adds their lines too.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)
                    (m-process (load-moduleof "process.fx" m-lower m-mid) #:qualified)))
(hide (import m-lower m-base m-buffer m-keymap m-docs))
(hide (import m-mid m-frame))
(hide (import m-keymap more-keys buffer-keys keymap define-key! define-buffer-key!))
(hide (import m-docs define-doc! doc-of))
(hide (import m-base words spawn-actor tell tell! actor-state reply-with string->rope
              (type actor reply strings) (effect turn-eff)))

(hide (import m-frame with-echo with-prefix selected-window draw read-completing read-string
 find-buffer replace-text more-commands key-describer
 commands command-named define-command! 
 (type frame named)))
(hide (import-with-syntax m-mid::m-frame (only define-frame-command frame-lambda)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists every list-sort))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-join))

"Every command's name."
(hide (define command-names (->* () strings)
  (lambda ()
    (loop go spin ((cs (listof named acyclic) (append (commands) (get more-commands)))) strings
      (if (null? cs) nil (cons (extract (car cs) #:name) (go (cdr cs))))))))

"The keys command `name` is on: everywhere, then in buffers of one name
or kind (\"RET (in *grep*)\")."
(hide (define* keys-of (subr (maxeff (read @ed) spin) (string) strings)
  (lambda (name)
    (letrec ((global (subr spin ((listof (productof (#:keys string) (#:command string)) acyclic)) strings)
               (lambda (m) (cond ((null? m) nil)
                                 ((string=? (extract (car m) #:command) name) (cons (extract (car m) #:keys) (global (cdr m))))
                                 (else (global (cdr m))))))
             (local (subr spin ((listof (productof (#:buffer string) (#:keys string) (#:command string)) acyclic)) strings)
               (lambda (m) (cond ((null? m) nil)
                                 ((string=? (extract (car m) #:command) name)
                                  (cons (string-append (extract (car m) #:keys) " (in " (extract (car m) #:buffer) ")")
                                        (local (cdr m))))
                                 (else (local (cdr m)))))))
      (append (global keymap) (append (global (get more-keys)) (local (get buffer-keys))))))))


"`s` with spaces after it to `n` columns (32 at most), and one at least."
(define* padded (subr pure (string int) string)
  (lambda (s n)
    (let ((l (string-length s)))
      (if (< l n) (string-append s (substring "                                " 0 (- n l))) (string-append s " ")))))

"Buffer `name` given text `text` and shown elsewhere, point at its start:
made, or its text replaced."
(hide (define* show-help (subr turn-eff ((actor frame) frame string string) (reply frame))
  (lambda (fr f name text)
    (let ((t (string->rope text)))
      (tagcase (find-buffer (extract f #:buffers) name)
        (#:found info (let-fields info ((actor #:actor)) (let ((r (m-process::display-buffer fr f actor)))
                      (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state (cons (tell actor (replace-text t)) cmds))))))
        (#:none u (let ((b (spawn-actor name (m-buffer::new-buffer name "" t))))
                  (reply-with f (list (lambda () (tell! fr (m-process::buffer-made-elsewhere fr name b))))))))))))

"What *Help* says of command `name` after its first line: its keys, and
what it does."
(define* description (subr (maxeff (read @ed) spin) (string) string)
  (lambda (name)
    (let ((ks (keys-of name)) (doc (doc-of name)))
      (string-append (cond ((string=? name "self-insert-command") "It is on the characters that are not bound.\n")
                           ((null? ks) (string-append "It is on no key: M-x " name " runs it.\n"))
                           (else (string-append "It is on " (string-join ks ", ") ".\n")))
                     "\n" (if (string=? doc "") "Not documented." doc) "\n"))))

"For Claude's `list_commands` (claude.fx): every command's name, sorted;
and what *Apropos* says of one -- its name, its keys, what it does."
(define* sorted-command-names (subr (maxeff (read @ed) spin) () strings)
  (lambda () (list-sort string<? (command-names))))
(define* command-summary (subr (maxeff (read @ed) spin) (string) string)
  (lambda (name)
    (let ((doc (doc-of name)) (ks (keys-of name)))
      (string-append name (if (null? ks) "" (string-append "  [" (string-join ks ", ") "]")) "\n"
                     (if (string=? doc "") "" (string-append "  " doc "\n"))))))

"What *Apropos* says of commands `ns`: each name, its keys, and what it does."
(hide (define* apropos-text (subr (maxeff (read @ed) spin) (strings) string)
  (lambda (ns)
    (if (null? ns)
        ""
        (let ((doc (doc-of (car ns))))
          (string-append (padded (car ns) 28) (string-join (keys-of (car ns)) ", ") "\n"
                         (if (string=? doc "") "" (string-append "  " doc "\n"))
                         (apropos-text (cdr ns))))))))

"M-x apropos, C-h a: the commands whose names have each word typed in
them, sorted, each with its keys and what it does, in *Apropos*."
(hide (define-frame-command (apropos) (fr f)
  (read-string f "Search for a command (word or list of words): " ""
               (lambda ((fr (actor frame)) (f frame) (typed string))
                 (let* ((ws (words typed))
                        (found (loop go spin ((ns strings (list-sort string<? (command-names)))) strings
                                 (cond ((null? ns) nil)
                                       ((every (lambda ((w string)) (>= (string-search (car ns) w 0) 0)) ws) (cons (car ns) (go (cdr ns))))
                                       (else (go (cdr ns)))))))
                   (cond ((null? ws) (draw (with-echo f "No words to search for")))
                         ((null? found) (draw (with-echo f (string-append "No command matches " typed))))
                         (else (show-help fr f "*Apropos*" (apropos-text found)))))))))

"C-h f: a command read, and described in *Help*."
(hide (define-frame-command (describe-function) (fr f)
  (read-completing f "Describe command: " "" (sum #:names (command-names))
                   (lambda ((fr (actor frame)) (f frame) (name string))
                     (tagcase (command-named name)
                       (#:found a (show-help fr f "*Help*" (string-append name " is a command.\n" (description name))))
                       (#:none u (draw (with-echo f (string-append "No command named " name)))))))))

"C-h k: the keys typed next read (`dispatch-key` reads them), then
described by this."
(hide (define-frame-command (describe-key) (fr f)
  (draw (with-echo (with-prefix f (list 'C-h #\k)) "Describe key: "))))

(set key-describer
     (lambda ((ks string) (name string))
       (frame-lambda (fr f)
         (if (string=? name "")
             (draw (with-echo f (string-append ks " is undefined")))
             (show-help fr f "*Help*" (string-append ks " runs the command " name ".\n" (description name)))))))

"C-h w: a command read, and the keys it is on said."
(hide (define-frame-command (where-is) (fr f)
  (read-completing f "Where is command: " "" (sum #:names (command-names))
                   (lambda ((fr (actor frame)) (f frame) (name string))
                     (let ((ks (keys-of name)))
                       (draw (with-echo f (if (null? ks)
                                              (string-append name " is not on any key")
                                              (string-append name " is on " (string-join ks ", "))))))))))

"C-h b: the keys bound in the selected buffer, and then everywhere, with
their commands, in *Help*."
(hide (define-frame-command (describe-bindings) (fr f)
  (let* ((bst (actor-state (extract (selected-window f) #:buffer)))
         (bname (extract bst #:name))
         (line (lambda ((ks string) (name string)) (string-append (padded ks 16) name "\n")))
         (here (loop go spin ((m (listof (productof (#:buffer string) (#:keys string) (#:command string)) acyclic) (get buffer-keys))) string
                 (cond ((null? m) "")
                       ((or (string=? (extract (car m) #:buffer) bname)
                            (string=? (extract (car m) #:buffer) (extract bst #:kind)))
                        (string-append (line (extract (car m) #:keys) (extract (car m) #:command)) (go (cdr m))))
                       (else (go (cdr m))))))
         (global (letrec ((go (subr spin ((listof (productof (#:keys string) (#:command string)) acyclic)) string)
                            (lambda (m) (if (null? m) ""
                                            (string-append (line (extract (car m) #:keys) (extract (car m) #:command))
                                                           (go (cdr m)))))))
                   (string-append (go keymap) (go (reverse (get more-keys)))))))
    (show-help fr f "*Help*"
               (string-append (if (string=? here "") ""
                                  (string-append "In " bname ":\n" (line "key" "binding") here "\n"))
                              "Everywhere:\n" (line "key" "binding") global)))))

"M-x help, C-h ?, C-h C-h: the help commands, in *Help*."
(hide (define-frame-command (help-for-help) (fr f)
  (show-help fr f "*Help*"
             (string-append
              "Help: C-h then one of these keys.\n\n"
              "a  apropos: the commands whose names have the words typed\n"
              "b  describe-bindings: the keys bound here, and their commands\n"
              "f  describe-function: a command, its keys, and what it does\n"
              "k  describe-key: the command a key sequence runs\n"
              "w  where-is: the keys a command is on\n"
              "?  help-for-help: this\n\n"
              "M-x runs a command by its name; TAB completes it.\n"
              "C-g quits a prefix, or the minibuffer.\n"))))

(define-command! "apropos" (sum #:on-frame (apropos)))
(define-command! "apropos-command" (sum #:on-frame (apropos)))
(define-command! "describe-function" (sum #:on-frame (describe-function)))
(define-command! "describe-command" (sum #:on-frame (describe-function)))
(define-command! "describe-key" (sum #:on-frame (describe-key)))
(define-command! "where-is" (sum #:on-frame (where-is)))
(define-command! "describe-bindings" (sum #:on-frame (describe-bindings)))
(define-command! "help-for-help" (sum #:on-frame (help-for-help)))
(define-command! "help" (sum #:on-frame (help-for-help)))
(define-key! "C-h a" "apropos-command")
(define-key! "C-h f" "describe-function")
(define-key! "C-h k" "describe-key")
(define-key! "C-h w" "where-is")
(define-key! "C-h b" "describe-bindings")
(define-key! "C-h ?" "help-for-help")
(define-key! "C-h C-h" "help-for-help")
(define-buffer-key! "*Help*" "q" "delete-window")
(define-buffer-key! "*Apropos*" "q" "delete-window")

;;; ------------------------------------------------------------ what each command does

(define-doc! "forward-char" "Point moved a character forward.")
(define-doc! "backward-char" "Point moved a character back.")
(define-doc! "next-line" "Point moved to the next line, its column kept where it can be.")
(define-doc! "previous-line" "Point moved to the line before, its column kept where it can be.")
(define-doc! "move-beginning-of-line" "Point moved to the start of its line.")
(define-doc! "move-end-of-line" "Point moved to the end of its line.")
(define-doc! "forward-word" "Point moved past the end of the next word.")
(define-doc! "backward-word" "Point moved to the start of the word before.")
(define-doc! "beginning-of-buffer" "Point moved to the start of the buffer.")
(define-doc! "end-of-buffer" "Point moved to the end of the buffer.")
(define-doc! "scroll-up-command" "Point moved a window's height of lines down.")
(define-doc! "scroll-down-command" "Point moved a window's height of lines up.")
(define-doc! "delete-backward-char" "The character before point deleted.")
(define-doc! "delete-char" "The character after point deleted.")
(define-doc! "newline" "A line break inserted, and the new line indented in FX-26 and Scheme buffers.")
(define-doc! "indent-for-tab-command" "The line indented, in FX-26 and Scheme buffers, as its nesting says.")
(define-doc! "self-insert-command" "The character typed inserted at point.")
(define-doc! "set-mark-command" "The mark set at point.")
(define-doc! "exchange-point-and-mark" "Point and the mark swapped.")
(define-doc! "kill-region" "The text between point and the mark killed: deleted, and kept to yank.")
(define-doc! "kill-ring-save" "The text between point and the mark kept to yank, not deleted.")
(define-doc! "kill-line" "The rest of the line killed, or the line break if nothing is left; kills in a row make one entry.")
(define-doc! "yank" "The text last killed inserted at point.")
(define-doc! "yank-pop" "Right after a yank, what it inserted replaced by the kill before it in the ring.")
(define-doc! "undo" "The last change undone; again, the one before it.")
(define-doc! "keyboard-quit" "What is going on stopped: a prefix, the mark, the minibuffer.")
(define-doc! "save-buffer" "The selected buffer written to its file.")
(define-doc! "fail-on-purpose" "A command that fails, to show the editor carries on after one.")
(define-doc! "isearch-forward" "Text searched for forward, as it is typed; C-s again, the next match (after a failure, around the buffer); C-w, the next word added; M-r, a regexp search; DEL, the last key taken back.")
(define-doc! "isearch-backward" "Text searched for backward, as it is typed (as C-s does).")
(define-doc! "isearch-forward-regexp" "A regexp searched for forward, as it is typed (as C-s does).")
(define-doc! "isearch-backward-regexp" "A regexp searched for backward, as it is typed (as C-s does).")
(define-doc! "xref-find-definitions" "The definition of the name at point visited.")
(define-doc! "xref-go-back" "Back to where the last M-. was typed.")
(define-doc! "xref-find-references" "The uses of the name at point marked (M-n and M-p visit them), and listed in *xref* in another window.")
(define-doc! "xref-mark-references" "The uses of the name at point marked; M-n and M-p visit them.")
(define-doc! "next-use" "Point moved to the next use marked.")
(define-doc! "previous-use" "Point moved to the use marked before.")
(define-doc! "find-file" "A file visited, or a directory listed; TAB completes the name.")
(define-doc! "switch-to-buffer" "A buffer shown in the selected window, made if there is none of its name.")
(define-doc! "list-buffers" "*Buffer List*: each buffer, whether modified, its size and its file.")
(define-doc! "split-window-below" "The selected window split in two, one above the other.")
(define-doc! "other-window" "The next window selected.")
(define-doc! "delete-other-windows" "The selected window made the only one.")
(define-doc! "delete-window" "The selected window removed.")
(define-doc! "execute-extended-command" "A command read by its name, and run; TAB completes the name.")
(define-doc! "save-buffers-kill-terminal" "The editor ended, after asking if a file has changes not saved.")
(define-doc! "compile" "A shell command run, its output in *compilation*.")
(define-doc! "recompile" "The last compilation's command run again, where it ran.")
(define-doc! "grep" "A grep command run, its output in *grep*.")
(define-doc! "next-error" "The next place the compilation or grep output names, visited.")
(define-doc! "previous-error" "The place before, that the compilation or grep output names, visited.")
(define-doc! "compile-goto-error" "The place named on this line of compilation or grep output, visited.")
(define-doc! "kill-compilation" "The program running in this buffer interrupted.")
(define-doc! "shell-command" "A shell command run, its output in *Shell Command Output*.")
(define-doc! "shell" "A shell, in *shell*.")
(define-doc! "run-fxpt" "Fixpt's FX-26 REPL, in *fxpt*: RET sends the line, C-c C-c interrupts.")
(define-doc! "comint-send-input" "The line typed in *shell* sent to the shell.")
(define-doc! "comint-interrupt-subjob" "What the shell is running interrupted.")
(define-doc! "fxpt-eval-last-sexp" "The expression before point sent to Fixpt's REPL, in *fxpt* (started if need be).")
(define-doc! "dired" "A directory read, and its listing visited.")
(define-doc! "list-directory" "A directory's names (ls -F) shown in *Directory*.")
(define-doc! "dired-find-file" "The file or directory on this line of a listing visited.")
(define-doc! "Buffer-menu-this-window" "The buffer on this line of *Buffer List* shown.")
(define-doc! "quit-window" "The selected window's buffer put last, and the window closed (or, if it is the only one, showing another buffer).")
(define-doc! "Buffer-menu-other-window" "The buffer on this line of *Buffer List* shown in another window.")
(define-doc! "Buffer-menu-delete" "The buffer on this line of *Buffer List* flagged D, to be killed by x; then down a line (C-d: up).")
(define-doc! "Buffer-menu-delete-backwards" "The buffer on this line of *Buffer List* flagged D, to be killed by x; then up a line.")
(define-doc! "Buffer-menu-save" "The buffer on this line of *Buffer List* flagged S, to be saved by x; then down a line.")
(define-doc! "Buffer-menu-unmark" "The flag on this line of *Buffer List* taken off; then down a line.")
(define-doc! "Buffer-menu-backup-unmark" "Up a line in *Buffer List*, and the flag there taken off.")
(define-doc! "Buffer-menu-execute" "The buffers flagged S in *Buffer List* saved, those flagged D killed; then the list made again.")
(define-doc! "Buffer-menu-refresh" "*Buffer List* made again, point on the same line.")
(define-doc! "dired-find-file-other-window" "The file or directory on this line of a listing visited in another window.")
(define-doc! "dired-up-directory" "The directory above the listing's listed.")
(define-doc! "dired-mark" "The file on this line of a listing marked *; then down a line.")
(define-doc! "dired-unmark" "The mark on this line of a listing taken off; then down a line.")
(define-doc! "dired-unmark-backward" "Up a line in a listing, and its mark taken off.")
(define-doc! "dired-unmark-all-marks" "Every mark and flag in the listing taken off.")
(define-doc! "dired-flag-file-deletion" "The file on this line of a listing flagged D, for x to delete; then down a line.")
(define-doc! "dired-do-flagged-delete" "The files flagged D in the listing deleted, after asking.")
(define-doc! "dired-do-delete" "The files marked *, or the one on this line, deleted after asking: a directory with what is in it.")
(define-doc! "dired-do-rename" "The files marked *, or the one on this line, renamed: to a name read, or into the directory read.")
(define-doc! "dired-do-copy" "The files marked *, or the one on this line, copied: to a name read, or into the directory read.")
(define-doc! "dired-create-directory" "A directory made, and its parents if need be.")
(define-doc! "dired-revert" "The listing read again, its marks kept, point at the file it was at.")
(define-doc! "revert-buffer" "The buffer's file, or directory, read again.")
(define-doc! "save-some-buffers" "Each file changed and not saved, saved if you say so.")
(define-doc! "toggle-truncate-lines" "Long lines in this buffer wrapped onto the rows below (a \\ where one goes on), or cut at the window's edge.")
(define-doc! "paredit-mode" "Paredit turned on or off: parentheses and quotes kept balanced.")
(define-doc! "forward-sexp" "Point moved past the next expression.")
(define-doc! "backward-sexp" "Point moved to the start of the expression before.")
(define-doc! "backward-up-list" "Point moved to the start of the list around it.")
(define-doc! "down-list" "Point moved into the next list.")
(define-doc! "kill-sexp" "The next expression killed.")
(define-doc! "paredit-open-round" "A pair of parentheses inserted, point between them.")
(define-doc! "paredit-close-round" "Point moved past the closing parenthesis of its list.")
(define-doc! "paredit-doublequote" "A pair of double quotes inserted, or point moved past the closing one.")
(define-doc! "paredit-backward-delete" "The character before point deleted, unless that unbalances.")
(define-doc! "paredit-forward-delete" "The character after point deleted, unless that unbalances.")
(define-doc! "paredit-kill" "The rest of the line killed, keeping lists balanced.")
(define-doc! "paredit-forward-slurp-sexp" "The expression after the list around point brought into it.")
(define-doc! "paredit-forward-barf-sexp" "The last expression of the list around point moved out of it.")
(define-doc! "paredit-splice-sexp" "The list around point removed, its contents kept.")
(define-doc! "paredit-raise-sexp" "The list around point replaced by the expression at point.")
(define-doc! "paredit-wrap-round" "The expression at point wrapped in parentheses.")
(define-doc! "kill-word" "The rest of the word at point killed.")
(define-doc! "backward-kill-word" "The word before point killed.")
(define-doc! "open-line" "A line break inserted after point.")
(define-doc! "goto-line" "A line number read, and point moved to that line.")
(define-doc! "insert-image" "A file name read, and the image inserted at point as a tagged literal, #Limg\"...\" or #Lsvg\"...\", shown as the picture.")
(define-doc! "literals-as-images" "In a browser: SVG and HTML literals shown as images. No script in one runs; an HTML page is only said to be there. How it starts.")
(define-doc! "literals-in-frames" "In a browser: SVG and HTML literals each in a frame of its own. Their scripts run and take the mouse, but cannot reach the editor.")
(define-doc! "literals-cleaned" "In a browser: SVG and HTML literals put in the page itself, their scripts and what would run one taken out.")
(define-doc! "literals-direct" "In a browser: SVG and HTML literals put in the page itself as they are. Their scripts can do all the editor's page can: only for text you trust.")
(define-doc! "toggle-literals" "Tagged literals (#Ltag\"text\": an image's, shown as the picture) made plain text everywhere, to edit by hand; or back.")
(define-doc! "write-file" "The buffer written to a file read, and visiting it from then on.")
(define-doc! "kill-buffer" "A buffer removed.")
(define-doc! "flow-callees" "What the definition at point calls, in *xref*.")
(define-doc! "flow-callers" "What calls the definition at point, in *xref*.")
(define-doc! "xref-visit" "The place on this line of *xref* visited.")
(define-doc! "type-at-point" "The type of the expression at point, from Fixpt's checker.")
(define-doc! "apropos" "The commands whose names have each word typed, their keys and what they do.")
(define-doc! "apropos-command" "The commands whose names have each word typed, their keys and what they do.")
(define-doc! "describe-function" "A command, its keys, and what it does, in *Help*.")
(define-doc! "describe-command" "A command, its keys, and what it does, in *Help*.")
(define-doc! "describe-key" "The command a key sequence runs, its keys, and what it does, in *Help*.")
(define-doc! "where-is" "The keys a command is on, in the echo area.")
(define-doc! "describe-bindings" "The keys bound in this buffer and everywhere, and their commands.")
(define-doc! "help-for-help" "The help commands, in *Help*.")
(define-doc! "help" "The help commands, in *Help*.")
