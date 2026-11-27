;;; main.fx: the terminal, and the scheduler between keys (cahoots'
;;; `(yank actor main)`, c337e2a). Made last by editor.fx, whose `main`
;;; is this one, run by `bin/heist-edit FILE`.
;;;
;;; Turns run while any wait, a batch at a time, keys typed meanwhile read
;;; between batches and sent to the frame. A batch stops after a turn of a
;;; view or the painter (display class), so a key waits for at most one
;;; such turn. With none waiting, it waits for a key or a process's news
;;; (its output, or its end: Fixpt's `(process-news)`, Heist's F6) --
;;; compile's and grep's (process.fx), s7st's (scheme.fx), the CFA's
;;; (cfa.fx), Claude's (claude.fx) -- and every half second looks at the terminal's size.
;;;
;;; `bin/heist-edit --report-idle [FILE]`, as tests/drive.py runs it, says
;;; when the editor has settled (`report-idle!`), so that what drives it
;;; need not guess by waiting.
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)
                    (m-buffer (load-moduleof "buffer.fx" m-base) #:qualified)
                    (m-keymap (load-moduleof "keymap.fx" m-base) #:qualified)
                    (m-docs (load-moduleof "docs.fx") #:qualified)
                    (m-resolve (load-moduleof "resolve.fx" m-base m-buffer) #:qualified)
                    (m-syntax (load-moduleof "syntax.fx" m-base m-buffer m-resolve) #:qualified)
                    (m-sexp (load-moduleof "sexp.fx" m-base m-buffer) #:qualified)
                    (m-index (load-moduleof "index.fx" m-base m-buffer) #:qualified)
                    (m-view (load-moduleof "view.fx" m-base m-buffer) #:qualified)
                    (m-frame (load-moduleof "frame.fx" m-base m-buffer m-keymap) #:qualified)
                    (m-calls (load-moduleof "calls.fx" m-base m-buffer m-keymap m-frame) #:qualified)
                    (m-process (load-moduleof "process.fx" m-base m-buffer m-keymap m-sexp m-frame) #:qualified)
                    (m-help (load-moduleof "help.fx" m-base m-buffer m-keymap m-docs m-sexp m-frame m-process) #:qualified)
                    (m-eldoc (load-moduleof "eldoc.fx" m-base m-buffer m-keymap m-docs m-sexp m-index m-frame) #:qualified)
                    (m-scheme (load-moduleof "scheme.fx" m-base m-buffer m-keymap m-docs m-resolve m-syntax m-sexp m-index m-frame m-process m-eldoc) #:qualified)
                    (m-cfa (load-moduleof "cfa.fx" m-base m-buffer m-keymap m-docs m-resolve m-syntax m-sexp m-index m-frame m-calls m-process m-eldoc m-scheme) #:qualified)
                    (m-eval (load-moduleof "eval.fx" m-base m-buffer m-keymap m-docs m-sexp m-view m-frame) #:qualified)
                    (m-claude (load-moduleof "claude.fx" m-base m-buffer m-keymap m-docs m-sexp m-view m-frame m-process m-help m-eval) #:qualified)))
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only let-fields)))
(hide (import m-base abort-activity! key=? read-key spawn-actor set-class! idle display start!
              tell! activity-running? run-turns! turns-waiting? on-turn-failure! empty-rope
              no-screen base-name (type actor keys strings) (effect cmd-eff)))

"Whether the last wait for a key ended for a process's news, not for the
time: a news is not the quiet that eldoc waits for, nor the half second
after which the terminal's size is looked at."
(hide (define news-came (ref bool @ed) (new #f)))

"How many bytes have been read from the terminal."
(hide (define bytes-read (ref int @ed) (new 0)))

"The next byte typed, or #f if none comes within `timeout` ms (0: only
one already there), or a process has news first (`news-came`)."
(define* next-byte (subr (maxeff (io stdin) (io clock) (io process) (read @ed) (write @ed) nondet spin) (int) (oneof false int))
  (lambda (timeout)
    (let ((of (lambda ((r (sumof (#:byte u8) (#:eof unit) (#:failed io-error))))
                (the (oneof false int)
                     (tagcase r
                       (#:byte u (begin (set bytes-read (+ 1 (get bytes-read))) (u8->int u)))
                       ;; The input ended (or failed): the editor ends.
                       (else y (begin (set m-frame::running #f) #f)))))))
      (if (<= timeout 0)
          (if (stdin-ready?) (of (read-byte)) (the (oneof false int) #f))
          (pselect ((read-byte) r (of r))
            ((process-news) p (begin (set news-came #t) (the (oneof false int) #f)))
            ((sleep-until (i64+ (clock) (int->i64 (* timeout 1000000)))) u (the (oneof false int) #f)))))))

"The keys typed and not yet sent, oldest first; and the activity of the
one being handled (-1: none). A key is sent to the frame as an activity,
the next only when its activity is done -- its commands, the buffers'
turns, a file read -- so keys typed ahead apply in order to what the keys
before them made (C-x C-f's buffer). C-g gives up the one being handled,
and those waiting."
(hide (define pending-keys (ref keys @ed) (new nil)))
(hide (define current-key (ref int @ed) (new -1)))

"Send the frame the next key waiting, if the last is done."
(hide (define* pump-keys! (subr cmd-eff ((actor m-frame::frame)) unit)
  (lambda (fr)
    (let ((ks (get pending-keys)))
      (if (or (null? ks) (and (>= (get current-key) 0) (activity-running? (get current-key))))
          #u
          (begin (set pending-keys (cdr ks))
            (set m-eldoc::eldoc-due #t)
            (set current-key (start! fr (m-frame::key-typed fr (car ks))))))))))

"Read the keys typed, waiting up to `timeout` ms for the first, into the
queue; C-g at once. Whether any came."
(hide (define* send-keys! (subr (maxeff cmd-eff (io stdin) (io clock)) ((actor m-frame::frame) int) bool)
  (lambda (fr timeout)
    (let ((k (read-key next-byte timeout)))
      (typecase k
        (bool f #f)
        (else y
          (begin
            (if (key=? y 'C-g)
                (begin
                  (if (>= (get current-key) 0) (abort-activity! (get current-key)) #u)
                  (set pending-keys (list y))
                  (set current-key -1))
                (set pending-keys (append (get pending-keys) (list y))))
            (send-keys! fr 0)
            #t)))))))

(hide (define* terminal-dimensions (subr (io terminal) () (productof (#:rows int) (#:columns int)))
  (lambda ()
    (tagcase (terminal-size)
      (#:size s s)
      (else y (product (#:rows 24) (#:columns 80)))))))

"Whether the editor says when it has settled (`--report-idle`); and
whether it has said so since it last did anything."
(hide (define report-idle (ref bool @ed) (new #f)))
(hide (define idle-reported (ref bool @ed) (new #f)))

"If asked to, and not said since the editor last did anything: that it
has settled -- no turn waits, no key, no answer of s7st's or the CFA's
awaited (`awaited`), nor eldoc's turn due -- with how many bytes it has
read, as `ESC ] 7777 ; idle ; N BEL`, which a terminal ignores. What a
process such as *shell*'s writes it cannot know is coming."
(hide (define* report-idle! (subr cmd-eff (bool) unit)
  (lambda (awaited)
    (if (or (not (get report-idle)) (get idle-reported) awaited (get m-eldoc::eldoc-due)
            (and (>= (get current-key) 0) (activity-running? (get current-key))))
        #u
        (begin (set idle-reported #t)
          (write-out (string-append "\x1b;]7777;idle;" (int->string (get bytes-read)) "\x07;"))
          #u)))))

(define* run-loop (subr (maxeff cmd-eff (io stdin) (io clock) (io terminal)) ((actor m-frame::frame) int int) unit)
  (lambda (fr rows columns)
    (begin
      ;; What the processes said, taken: else it is news still.
      (m-process::poll-processes!)
      (let* ((s7 (m-scheme::s7-poll!))
             (claude (m-claude::claude-poll!))
             (awaited (or (m-cfa::cfa-poll!) (or s7 claude))))
        (begin
          (pump-keys! fr)
          (run-turns! 100)
          (cond ((not (get m-frame::running)) #u)
                ((or (turns-waiting?) (pair? (get pending-keys)))
                 (begin (set idle-reported #f) (send-keys! fr 0) (run-loop fr rows columns)))
                ;; A key, or a process's news, awaited; after a key, eldoc's
                ;; turn when 100 ms pass with no other. Whether an answer is
                ;; awaited asked again: the turns may have asked for one.
                ((begin (report-idle! (or awaited (m-scheme::s7-awaited?) (m-cfa::cfa-awaited?) (m-claude::claude-awaited?))) (send-keys! fr (if (get m-eldoc::eldoc-due) 100 500)))
                 (begin (set idle-reported #f) (run-loop fr rows columns)))
                ((get news-came) (begin (set news-came #f) (set idle-reported #f) (run-loop fr rows columns)))
                ((not (get m-frame::running)) #u)
                ((get m-eldoc::eldoc-due) (begin (set m-eldoc::eldoc-due #f) (set idle-reported #f) (tell! fr (m-eldoc::eldoc-now fr)) (run-loop fr rows columns)))
                (else
                 (let ((now (terminal-dimensions)))
                   (let-fields now ((now-rows #:rows) (now-columns #:columns)) (if (and (= now-rows rows) (= now-columns columns))
                       (run-loop fr rows columns)
                       (begin (tell! fr (m-frame::resized now-rows now-columns))
                         (set idle-reported #f)
                         (run-loop fr now-rows now-columns))))))))))))

(define* main (subr (maxeff cmd-eff (io stdin) (io clock) (io terminal) (io args) (alloc @a)) () int)
  (lambda ()
    (let* ((as0 (the (listof string @a) (args)))
           (idle? (and (pair? as0) (string=? (car as0) "--report-idle")))
           (as (if idle? (cdr as0) as0))
           (file (if (pair? as) (car as) ""))
           (name (if (string=? file "") "*scratch*" (base-name file)))
           (got (if (string=? file "") (product (#:text empty-rope) (#:found #t)) (m-frame::file-text file)))
           (sz (terminal-dimensions))
           (h (extract sz #:rows))
           (w (extract sz #:columns))
           (painter (spawn-actor "painter" no-screen))
           (messages (spawn-actor "*Messages*" (m-buffer::new-buffer "*Messages*" "" empty-rope)))
           (b (spawn-actor name (m-buffer::new-buffer name file (extract got #:text))))
           (fr (spawn-actor "frame"
                            (product (#:height h) (#:width w) (#:windows (the m-frame::windows nil)) (#:selected 0)
                                     (#:buffers (the m-frame::buffer-infos (list (product (#:name "*Messages*") (#:file "") (#:actor messages))))) (#:next-id 1) (#:echo "")
                                     (#:prefix (the keys nil)) (#:mini m-frame::no-mini) (#:painter painter)))))
      (begin
        (set report-idle idle?)
        (set-class! painter display)
        (set m-frame::messages-buffer (list messages))
        (let ((ix (spawn-actor "index" (product (#:directories (the strings nil)) (#:pending (the strings nil))
                                                (#:files (the (listof m-index::indexed acyclic) nil))))))
          (begin (set-class! ix idle) (set m-index::the-index (list ix))))
        (on-turn-failure! (lambda ((who string) (why string)) (begin (tell! fr (m-frame::echo (string-append who ": " why))) (m-claude::claude-turn-failed! who why))))
        (terminal-raw)
        (write-out "\x1b;[?1049h")
        (tell! fr (m-frame::first-window fr name file b))
        (if (extract got #:found) #u (tell! fr (m-frame::echo "(New file)")))
        (run-loop fr h w)
        (m-process::signal-processes! 1)
        (m-scheme::s7-stop!)
        (m-cfa::cfa-stop!)
        (m-claude::claude-stop!)
        (write-out "\x1b;[?1049l")
        (terminal-restore)
        0))))
