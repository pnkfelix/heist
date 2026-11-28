;;; main.fx: the scheduler between inputs (cahoots' `(yank actor main)`,
;;; c337e2a). Made last by editor.fx, whose `main` is this one, run by
;;; `bin/heist-edit FILE`.
;;;
;;; The screen and the input are a front end's (frame.fx's `front-end`):
;;; the terminal (terminal.fx), or with `--web PORT` a page in a browser
;;; (web.fx). Nothing here knows which.
;;;
;;; Turns run while any wait, a batch at a time, inputs that come meanwhile
;;; taken between batches and sent to the frame in order. A batch stops
;;; after a turn of a view or the painter (display class), so an input
;;; waits for at most one such turn. With none waiting, it waits for an
;;; input or a process's news (its output, or its end: Fixpt's
;;; `(process-news)`, Heist's F6) -- compile's and grep's (process.fx),
;;; s7st's (scheme.fx), the CFA's (cfa.fx), Claude's (claude.fx).
;;;
;;; `bin/heist-edit --report-idle [FILE]`, as tests/drive.py runs it, has
;;; the terminal say when the editor has settled (`report-settled!`), so
;;; that what drives it need not guess by waiting.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)
                    (m-upper (load-moduleof "upper.fx" m-lower m-mid) #:qualified)))
(hide (import m-lower m-base m-buffer))
(hide (import m-mid m-index m-frame))
(hide (import m-upper m-process m-eldoc m-scheme m-cfa m-claude m-terminal m-web))
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only let-fields)))
(hide (define kit-numbers (load-module "../kit/numbers.fx"))
      (import kit-numbers string->integer))
(hide (import m-base abort-activity! key=? spawn-actor set-class! idle display start!
              tell! activity-running? run-turns! turns-waiting? on-turn-failure! empty-rope
              no-screen base-name (type actor msg keys strings) (effect cmd-eff)))
(hide (import m-frame (type frame input front-end) (effect front-end-eff)))

"The inputs taken and not yet sent, oldest first, each as its message for
the frame; and the activity of the one being handled (-1: none). An input
is sent to the frame as an activity, the next only when its activity is
done -- its commands, the buffers' turns, a file read -- so inputs that
come ahead apply in order to what those before them made (C-x C-f's
buffer). C-g gives up the one being handled, and those waiting."
(hide (define pending (ref (listof (msg frame) acyclic) @ed) (new nil)))
(hide (define current (ref int @ed) (new -1)))

"Send the frame the next input waiting, if the last is done."
(hide (define* pump! (subr cmd-eff ((actor frame)) unit)
  (lambda (fr)
    (let ((ms (get pending)))
      (if (or (null? ms) (and (>= (get current) 0) (activity-running? (get current))))
          #u
          (begin (set pending (cdr ms))
            (set m-eldoc::eldoc-due #t)
            (set current (start! fr (car ms)))))))))

"Take the front end's inputs, waiting up to `timeout` ms for the first,
into the queue; C-g at once. What ended the wait: 'input if any came,
'news if a process has news, else 'none."
(hide (define* take-inputs! (subr front-end-eff ((actor frame) front-end int) symbol)
  (lambda (fr fe timeout)
    (let ((queue! (lambda ((m (msg frame)))
                    (begin (set pending (append (get pending) (list m)))
                           (take-inputs! fr fe 0)
                           'input))))
      (tagcase ((extract fe #:next) timeout)
        (#:key k
          (if (key=? k 'C-g)
              (begin
                (if (>= (get current) 0) (abort-activity! (get current)) #u)
                (set pending (list (m-frame::key-typed fr k)))
                (set current -1)
                (take-inputs! fr fe 0)
                'input)
              (queue! (m-frame::key-typed fr k))))
        (#:mouse m (queue! (m-frame::mouse fr (extract m #:row) (extract m #:column) (extract m #:to-row) (extract m #:to-column))))
        (#:resize z (queue! (m-frame::resized (extract z #:rows) (extract z #:columns))))
        (#:news u 'news)
        (#:none u 'none))))))

"Whether the front end has been told the editor has settled, since the
editor last did anything."
(hide (define settled-said (ref bool @ed) (new #f)))

"If not said since the editor last did anything: the front end told that
it has settled -- no turn waits, no input, no answer of s7st's or the
CFA's awaited (`awaited`), nor eldoc's turn due. What a process such as
*shell*'s writes it cannot know is coming."
(hide (define* report-settled! (subr front-end-eff (front-end bool) unit)
  (lambda (fe awaited)
    (if (or (get settled-said) awaited (get m-eldoc::eldoc-due)
            (and (>= (get current) 0) (activity-running? (get current))))
        #u
        (begin (set settled-said #t) ((extract fe #:settled)))))))

(define* run-loop (subr front-end-eff ((actor frame) front-end) unit)
  (lambda (fr fe)
    (begin
      ;; What the processes said, taken: else it is news still.
      (m-process::poll-processes!)
      (let* ((s7 (m-scheme::s7-poll!))
             (claude (m-claude::claude-poll!))
             (awaited (or (m-cfa::cfa-poll!) (or s7 claude))))
        (begin
          (pump! fr)
          (run-turns! 100)
          (cond ((not (get m-frame::running)) #u)
                ((or (turns-waiting?) (pair? (get pending)))
                 (begin (set settled-said #f) (take-inputs! fr fe 0) (run-loop fr fe)))
                (else
                 ;; An input, or a process's news, awaited; after an input, eldoc's
                 ;; turn when 100 ms pass with no other. Whether an answer is
                 ;; awaited asked again: the turns may have asked for one.
                 (begin
                   (report-settled! fe (or awaited (m-scheme::s7-awaited?) (m-cfa::cfa-awaited?) (m-claude::claude-awaited?)))
                   (let ((ended (take-inputs! fr fe (if (get m-eldoc::eldoc-due) 100 500))))
                     (cond ((not (eq? ended 'none)) (begin (set settled-said #f) (run-loop fr fe)))
                           ((not (get m-frame::running)) #u)
                           ((get m-eldoc::eldoc-due)
                            (begin (set m-eldoc::eldoc-due #f) (set settled-said #f) (tell! fr (m-eldoc::eldoc-now fr)) (run-loop fr fe)))
                           (else (run-loop fr fe))))))))))))

(define* main (subr (maxeff front-end-eff (io args) (alloc @a)) () int)
  (lambda ()
    (let* ((as0 (the (listof string @a) (args)))
           (idle? (and (pair? as0) (string=? (car as0) "--report-idle")))
           (as1 (if idle? (cdr as0) as0))
           ;; `--web PORT`: shown in a browser, not this terminal.
           (web (and (pair? as1) (pair? (cdr as1)) (string=? (car as1) "--web")))
           (port (if web (let ((v (string->integer (car (cdr as1)) 10))) (typecase v (int k k) (else z 0))) 0))
           (as (if web (cdr (cdr as1)) as1))
           (fe (if web (m-web::web-front-end port) (m-terminal::terminal-front-end idle?)))
           (file (if (pair? as) (car as) ""))
           (name (if (string=? file "") "*scratch*" (base-name file)))
           (got (if (string=? file "") (product (#:text empty-rope) (#:found #t)) (m-frame::file-text file)))
           (sz ((extract fe #:size)))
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
        (set-class! painter display)
        (m-frame::set-painter! (extract fe #:paint))
        (set m-frame::messages-buffer (list messages))
        (let ((ix (spawn-actor "index" (product (#:directories (the strings nil)) (#:pending (the strings nil))
                                                (#:files (the (listof m-index::indexed acyclic) nil))))))
          (begin (set-class! ix idle) (set m-index::the-index (list ix))))
        (on-turn-failure! (lambda ((who string) (why string)) (begin (tell! fr (m-frame::echo (string-append who ": " why))) (m-claude::claude-turn-failed! who why))))
        (if ((extract fe #:start))
            (begin
              (tell! fr (m-frame::first-window fr name file b))
              (if (extract got #:found) #u (tell! fr (m-frame::echo "(New file)")))
              (run-loop fr fe)
              (m-process::signal-processes! 1)
              (m-scheme::s7-stop!)
              (m-cfa::cfa-stop!)
              (m-claude::claude-stop!)
              ((extract fe #:stop))
              0)
            1)))))
