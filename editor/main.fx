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
(hide (import m-base kbd key->string screen-update json-object json-field json-str json-int json-ref-string json-ref-int
              trace-recording? trace-replaying? trace-diverged trace-entries-met trace-write! trace-record!
              trace-bytes-written! trace-load! trace-take! trace-note! (type key screen json json-members)))

;;; ------------------------------------------------------------ a session recorded, and one replayed
;;;
;;; docs/editor-trace.md, trace.fx. Both are front ends around the real
;;; one: main's loop does not know of them.

"An input as a trace's entry: what `next`, asked with `timeout`, gave after `ms`."
(hide (define* input-entry (subr spin (int int input) json)
  (lambda (timeout ms i)
    (let ((made (lambda ((got string) (more json-members))
                  (json-object (append (list (json-field "t" (json-str "next")) (json-field "timeout" (json-int timeout))
                                             (json-field "ms" (json-int ms)) (json-field "got" (json-str got)))
                                       more)))))
      (tagcase i
        (#:key k (made "key" (list (json-field "key" (json-str (key->string k))))))
        (#:mouse m (made "mouse" (list (json-field "row" (json-int (extract m #:row))) (json-field "column" (json-int (extract m #:column)))
                                       (json-field "to-row" (json-int (extract m #:to-row))) (json-field "to-column" (json-int (extract m #:to-column))))))
        (#:resize z (made "resize" (list (json-field "rows" (json-int (extract z #:rows))) (json-field "columns" (json-int (extract z #:columns))))))
        (#:news u (made "news" nil))
        (#:none u (made "none" nil)))))))

"A trace's entry as the input it was."
(hide (define* entry-input (subr spin (json) input)
  (lambda (j)
    (let ((got (json-ref-string j "got")) (n (lambda ((k string)) (json-ref-int j k 0))))
      (cond ((string=? got "key")
             (let ((ks (kbd (json-ref-string j "key"))))
               (if (pair? ks) (the input (sum #:key (car ks))) (the input (sum #:none #u)))))
            ((string=? got "mouse")
             (sum #:mouse (product (#:row (n "row")) (#:column (n "column")) (#:to-row (n "to-row")) (#:to-column (n "to-column")))))
            ((string=? got "resize") (sum #:resize (product (#:rows (n "rows")) (#:columns (n "columns")))))
            ((string=? got "news") (sum #:news #u))
            (else (sum #:none #u)))))))

"Front end `fe`, each size and input it gives written to the trace."
(hide (define* recording-front-end (subr pure (front-end) front-end)
  (lambda (fe)
    (product
     (#:start (extract fe #:start))
     (#:stop (extract fe #:stop))
     (#:size (lambda ()
               (let ((d ((extract fe #:size))))
                 (begin (trace-write! (json-object (list (json-field "t" (json-str "size")) (json-field "rows" (json-int (extract d #:rows)))
                                                         (json-field "columns" (json-int (extract d #:columns))))))
                        d))))
     (#:next (lambda ((timeout int))
               (let* ((t0 (clock)) (i ((extract fe #:next) timeout))
                      (ms (quotient (i64->int (i64- (clock) t0)) 1000000)))
                 (begin (trace-bytes-written!) (trace-write! (input-entry timeout ms i)) i))))
     (#:paint (extract fe #:paint))
     (#:settled (extract fe #:settled))))))

"What a replay has to say to the user, once the frame is there to say it
to (none or one); and whether it has said how it ended."
(hide (define replay-says (ref (listof (subr cmd-eff (string) unit) acyclic) @ed) (new nil)))
(hide (define replay-ended (ref bool @ed) (new #f)))

"Front end `fe`, its sizes and inputs those of the trace taken up
(`trace-load!`) while it lasts. `check`: nothing shown, and the editor
ends where the trace does or the replay parts from it; else `fe` shows
it, and has the keyboard from there. `timed`: each input waited for as
long as it was when recorded."
(hide (define* replaying-front-end (subr pure (front-end bool bool) front-end)
  (lambda (fe check timed)
    (let ((after (lambda ((timeout int))
                   ;; The trace over, or left: said once; then the editor ends, or is the user's.
                   (begin
                     (if (get replay-ended) #u
                         (begin (set replay-ended #t)
                                (let ((ss (get replay-says)) (why (trace-diverged)))
                                  (if (or check (null? ss)) #u
                                      ((car ss) (if (string=? why "")
                                                    (string-append "Replay done: " (int->string (trace-entries-met)) " entries")
                                                    (string-append "Replay parted from its trace at " why)))))))
                     (if check
                         (begin (set m-frame::running #f) (the input (sum #:none #u)))
                         ((extract fe #:next) timeout))))))
      (product
       (#:start (lambda () (if check #t ((extract fe #:start)))))
       (#:stop (lambda () (if check #u ((extract fe #:stop)))))
       (#:size (lambda ()
                 (tagcase (trace-take! "size")
                   (#:entry j (product (#:rows (json-ref-int j "rows" 24)) (#:columns (json-ref-int j "columns" 80))))
                   (#:none u (if check (product (#:rows 24) (#:columns 80)) ((extract fe #:size)))))))
       (#:next (lambda ((timeout int))
                 (if (get replay-ended)
                     (after timeout)
                     (tagcase (trace-take! "next")
                       (#:entry j
                         (begin (if timed (sleep-until (i64+ (clock) (int->i64 (* (json-ref-int j "ms" 0) 1000000)))) #u)
                                (entry-input j)))
                       (#:none u (after timeout))))))
       (#:paint (lambda ((old screen) (new screen)) (if check #u ((extract fe #:paint) old new))))
       (#:settled (lambda () (if check #u ((extract fe #:settled))))))))))

"The options before the file's name: `--report-idle`, `--web PORT`,
`--record FILE`, `--record-bytes`, `--replay FILE`, `--check`, `--timed`."
(hide (define-type options (productof (#:idle bool) (#:web bool) (#:port int) (#:record string) (#:bytes bool)
                                      (#:replay string) (#:check bool) (#:timed bool) (#:file string))))
(hide (define* options-of (subr (maxeff spin (read @a)) ((listof string @a) options) options)
  (lambda (as o)
    (let-fields o ((idle #:idle) (web #:web) (port #:port) (record #:record) (bytes #:bytes) (replay #:replay) (check #:check) (timed #:timed) (file #:file))
      (let ((opts (lambda ((idle bool) (web bool) (port int) (record string) (bytes bool) (replay string) (check bool) (timed bool) (file string))
                    (the options (product (#:idle idle) (#:web web) (#:port port) (#:record record) (#:bytes bytes) (#:replay replay)
                                          (#:check check) (#:timed timed) (#:file file)))))
            (two (and (pair? as) (pair? (cdr as)))))
        (cond ((null? as) o)
              ((string=? (car as) "--report-idle") (options-of (cdr as) (opts #t web port record bytes replay check timed file)))
              ((string=? (car as) "--record-bytes") (options-of (cdr as) (opts idle web port record #t replay check timed file)))
              ((string=? (car as) "--check") (options-of (cdr as) (opts idle web port record bytes replay #t timed file)))
              ((string=? (car as) "--timed") (options-of (cdr as) (opts idle web port record bytes replay check #t file)))
              ((and two (string=? (car as) "--web"))
               (options-of (cdr (cdr as)) (opts idle #t (let ((v (string->integer (car (cdr as)) 10))) (typecase v (int k k) (else z 0)))
                                                record bytes replay check timed file)))
              ((and two (string=? (car as) "--record")) (options-of (cdr (cdr as)) (opts idle web port (car (cdr as)) bytes replay check timed file)))
              ((and two (string=? (car as) "--replay")) (options-of (cdr (cdr as)) (opts idle web port record bytes (car (cdr as)) check timed file)))
              (else (options-of (cdr as) (opts idle web port record bytes replay check timed (car as))))))))))

"What a trace holds, said where recording starts and in the trace's first line."
(hide (define trace-warning string
  "this trace holds every key typed (a password too), the name of every command run, and a hash of every screen; read it before you send it"))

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

(define* main (subr (maxeff front-end-eff (io args) (alloc @a) (read @a)) () int)
  (lambda ()
    (let* ((o (options-of (the (listof string @a) (args))
                          (product (#:idle #f) (#:web #f) (#:port 0) (#:record "") (#:bytes #f) (#:replay "") (#:check #f) (#:timed #f) (#:file ""))))
           (web (extract o #:web))
           (replay (extract o #:replay))
           (check (and (extract o #:check) (not (string=? replay ""))))
           ;; A replay's file is its trace's: what the trace's first line says was opened.
           (header (if (string=? replay "") (the (sumof (#:header json) (#:bad string)) (sum #:bad "")) (trace-load! replay)))
           (file (tagcase header (#:header j (json-ref-string j "file")) (#:bad why (extract o #:file))))
           ;; Where the editor was started (a replay: where its recording was), with its last `/`.
           (cwd (tagcase header
                  (#:header j (json-ref-string j "cwd"))
                  (#:bad why (tagcase (get-environment-variable "HEIST_CWD")
                               (#:value s (if (or (string=? s "") (string=? s "/")) s (string-append s "/")))
                               (else z "")))))
           (real (if web (m-web::web-front-end (extract o #:port)) (m-terminal::terminal-front-end (extract o #:idle))))
           (recorded (and (string=? replay "") (not (string=? (extract o #:record) ""))
                          (trace-record! (extract o #:record)
                                         (json-object (list (json-field "t" (json-str "trace")) (json-field "v" (json-int 1))
                                                            (json-field "file" (json-str file))
                                                            (json-field "cwd" (json-str cwd))
                                                            (json-field "front" (json-str (if web "web" "terminal")))
                                                            (json-field "heist" (json-str (tagcase (get-environment-variable "HEIST_VERSION") (#:value s s) (else z ""))))
                                                            (json-field "warning" (json-str trace-warning))))
                                         (extract o #:bytes))))
           (fe (cond ((trace-replaying?) (replaying-front-end real check (extract o #:timed)))
                     (recorded (recording-front-end real))
                     (else real)))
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
        (set m-frame::start-directory cwd)
        ;; A trace's note of each screen painted: its hash.
        (m-frame::set-painter! (lambda ((old screen) (new screen))
                                 (begin (if (or (trace-recording?) (trace-replaying?))
                                            (trace-note! "screen" (int->string (i64->int (string-fingerprint (screen-update no-screen new)))))
                                            #u)
                                        ((extract fe #:paint) old new))))
        (set m-frame::messages-buffer (list messages))
        (let ((ix (spawn-actor "index" (product (#:directories (the strings nil)) (#:pending (the strings nil))
                                                (#:files (the (listof m-index::indexed acyclic) nil))))))
          (begin (set-class! ix idle) (set m-index::the-index (list ix))))
        (on-turn-failure! (lambda ((who string) (why string)) (begin (trace-note! "failed" (string-append who ": " why)) (tell! fr (m-frame::echo (string-append who ": " why))) (m-claude::claude-turn-failed! who why))))
        (set replay-says (list (lambda ((what string)) (tell! fr (m-frame::echo what)))))
        (tagcase header (#:bad why (if (string=? why "") #u (begin (write-err (string-append "heist-edit: --replay " replay ": " why "\n")) #u))) (#:header j #u))
        (if (and (not (string=? (extract o #:record) "")) (string=? replay ""))
            (begin (write-err (if recorded (string-append "heist-edit: recording to " (extract o #:record) ": " trace-warning "\n")
                                  (string-append "heist-edit: --record " (extract o #:record) ": it cannot be written\n")))
                   #u)
            #u)
        (if ((extract fe #:start))
            (begin
              (tell! fr (m-frame::first-window fr name file b))
              (if (extract got #:found) #u (tell! fr (m-frame::echo "(New file)")))
              (run-loop fr fe)
              (trace-write! (json-object (list (json-field "t" (json-str "end")) (json-field "how" (json-str "quit")))))
              (m-process::signal-processes! 1)
              (m-scheme::s7-stop!)
              (m-cfa::cfa-stop!)
              (m-claude::claude-stop!)
              ((extract fe #:stop))
              (if check
                  (let ((why (trace-diverged)))
                    (begin (write-err (if (string=? why "")
                                          (string-append "replay: " (int->string (trace-entries-met)) " entries, no difference\n")
                                          (string-append "replay: parted from the trace at " why "\n")))
                           (if (string=? why "") 0 1)))
                  0))
            1)))))
