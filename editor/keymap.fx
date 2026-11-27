;;; keymap.fx: the editor's key bindings, by command name -- the default
;;; keymap, the keys each file adds (`define-key!`), those of a buffer or a
;;; kind of buffer (`define-buffer-key!`), paredit's while it is on -- and
;;; what a key sequence is bound to in a buffer (`binding-name`). The frame
;;; dispatches a key by the name found here (frame.fx); help.fx lists them.
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)))
(hide (import m-base keys->string (type keys strings)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))

(define more-keys (ref (listof (productof (#:keys string) (#:command string)) acyclic) @ed) (new nil))

"Keys bound in buffers of one name only (*xref*'s RET), or of one kind
(its `kind`, from its file: base.fx's `file-kind`), looked up first."
(define buffer-keys (ref (listof (productof (#:buffer string) (#:keys string) (#:command string)) acyclic) @ed) (new nil))

"The global keymap: key sequences, as `keys->string` writes them, and the
names of their commands."
(define keymap (listof (productof (#:keys string) (#:command string)) acyclic)
  (list (product (#:keys "C-f") (#:command "forward-char")) (product (#:keys "<right>") (#:command "forward-char"))
        (product (#:keys "C-b") (#:command "backward-char")) (product (#:keys "<left>") (#:command "backward-char"))
        (product (#:keys "C-n") (#:command "next-line")) (product (#:keys "<down>") (#:command "next-line"))
        (product (#:keys "C-p") (#:command "previous-line")) (product (#:keys "<up>") (#:command "previous-line"))
        (product (#:keys "C-a") (#:command "move-beginning-of-line")) (product (#:keys "<home>") (#:command "move-beginning-of-line"))
        (product (#:keys "C-e") (#:command "move-end-of-line")) (product (#:keys "<end>") (#:command "move-end-of-line"))
        (product (#:keys "M-f") (#:command "forward-word")) (product (#:keys "M-b") (#:command "backward-word"))
        (product (#:keys "M-<") (#:command "beginning-of-buffer")) (product (#:keys "M->") (#:command "end-of-buffer"))
        (product (#:keys "C-v") (#:command "scroll-up-command")) (product (#:keys "<next>") (#:command "scroll-up-command"))
        (product (#:keys "M-v") (#:command "scroll-down-command")) (product (#:keys "<prior>") (#:command "scroll-down-command"))
        (product (#:keys "DEL") (#:command "delete-backward-char"))
        (product (#:keys "C-d") (#:command "delete-char")) (product (#:keys "<delete>") (#:command "delete-char"))
        (product (#:keys "RET") (#:command "newline")) (product (#:keys "TAB") (#:command "indent-for-tab-command"))
        (product (#:keys "C-SPC") (#:command "set-mark-command"))
        (product (#:keys "C-x C-x") (#:command "exchange-point-and-mark"))
        (product (#:keys "C-w") (#:command "kill-region")) (product (#:keys "M-w") (#:command "kill-ring-save"))
        (product (#:keys "C-k") (#:command "kill-line")) (product (#:keys "C-y") (#:command "yank")) (product (#:keys "M-y") (#:command "yank-pop"))
        (product (#:keys "C-_") (#:command "undo")) (product (#:keys "C-/") (#:command "undo"))
        (product (#:keys "C-x u") (#:command "undo"))
        (product (#:keys "C-g") (#:command "keyboard-quit"))
        (product (#:keys "M-.") (#:command "xref-find-definitions")) (product (#:keys "M-,") (#:command "xref-go-back"))
        (product (#:keys "M-n") (#:command "next-use")) (product (#:keys "M-p") (#:command "previous-use"))
        (product (#:keys "C-s") (#:command "isearch-forward")) (product (#:keys "C-r") (#:command "isearch-backward"))
        (product (#:keys "C-M-s") (#:command "isearch-forward-regexp")) (product (#:keys "C-M-r") (#:command "isearch-backward-regexp"))
        (product (#:keys "C-x C-s") (#:command "save-buffer"))
        (product (#:keys "C-x C-f") (#:command "find-file"))
        (product (#:keys "C-x b") (#:command "switch-to-buffer"))
        (product (#:keys "C-x C-b") (#:command "list-buffers"))
        (product (#:keys "C-x 2") (#:command "split-window-below"))
        (product (#:keys "C-x o") (#:command "other-window"))
        (product (#:keys "C-x 1") (#:command "delete-other-windows"))
        (product (#:keys "C-x 0") (#:command "delete-window"))
        (product (#:keys "M-x") (#:command "execute-extended-command"))
        (product (#:keys "C-x C-c") (#:command "save-buffers-kill-terminal"))
        (product (#:keys "C-c !") (#:command "fail-on-purpose"))))

"Paredit's keys are on, in FX-26 and Scheme buffers (M-x paredit-mode;
its commands are paredit.fx's)."
(define paredit-on (ref bool @ed) (new #f))

(hide (define paredit-keys (listof (productof (#:keys string) (#:command string)) acyclic)
  (list (product (#:keys "(") (#:command "paredit-open-round"))
        (product (#:keys ")") (#:command "paredit-close-round"))
        (product (#:keys "\"") (#:command "paredit-doublequote"))
        (product (#:keys "DEL") (#:command "paredit-backward-delete"))
        (product (#:keys "C-d") (#:command "paredit-forward-delete"))
        (product (#:keys "C-k") (#:command "paredit-kill")))))

"The prefixes: key sequences that are the start of longer bindings."
(define prefixes strings (list "C-x" "C-c" "M-g" "C-h" "ESC" "C-x ESC" "C-c ESC" "C-h ESC"))

"The name of the command `ks` is bound to in buffer `buffer-name`, or \"\"."
(define* binding-name (subr (maxeff (read @ed) spin) (keys string string) string)
  (lambda (ks buffer-name kind)
    (let ((s (keys->string ks)))
      (letrec ((bound (subr spin ((listof (productof (#:keys string) (#:command string)) acyclic)) string)
                 (lambda (m) (cond ((null? m) "")
                                   ((string=? (extract (car m) #:keys) s) (extract (car m) #:command))
                                   (else (bound (cdr m)))))))
        (let ((n (loop local spin ((m (listof (productof (#:buffer string) (#:keys string) (#:command string)) acyclic) (get buffer-keys))) string
                   (cond ((null? m) "")
                         ((and (or (string=? (extract (car m) #:buffer) buffer-name)
                                   (string=? (extract (car m) #:buffer) kind))
                               (string=? (extract (car m) #:keys) s))
                          (extract (car m) #:command))
                         (else (local (cdr m)))))))
          (cond ((not (string=? n "")) n)
                ;; Paredit's keys, while it is on, in FX-26 and Scheme buffers.
                ((and (get paredit-on) (or (string=? kind "<fx26>") (string=? kind "<scheme>"))
                      (not (string=? (bound paredit-keys) "")))
                 (bound paredit-keys))
                ((not (string=? (bound keymap) "")) (bound keymap))
                (else (bound (get more-keys)))))))))

"Keys bound to a command's name."
(define* define-key! (subr (maxeff (read @ed) (write @ed)) (string string) unit)
  (lambda (ks name) (set more-keys (cons (product (#:keys ks) (#:command name)) (get more-keys)))))

"Keys bound in buffers named `buffer` only."
(define* define-buffer-key! (subr (maxeff (read @ed) (write @ed)) (string string string) unit)
  (lambda (buffer ks name)
    (set buffer-keys (cons (product (#:buffer buffer) (#:keys ks) (#:command name)) (get buffer-keys)))))

