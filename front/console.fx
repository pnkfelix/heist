;;; console.fx: a command-line program of Heist's, used from a web browser
;;; (bin/heist-web; each launcher's `--web`).
;;;
;;;   fixpt run console.fx -- [--port N] [--host NAME] --relay RELAY --page PAGE --dir DIR COMMAND ARG…
;;; (NAME: the host in the address it says, if the relay listens on more than 127.0.0.1: relay.py, HEIST_LISTEN.)
;;;
;;; It serves PAGE (console.html) on 127.0.0.1 and says its address, with
;;; the relay's token, on the standard output. The page is a console:
;;; COMMAND runs in DIR once the page's WebSocket opens; what it writes is
;;; shown as it comes, and a line typed is written to it. The page can
;;; interrupt it, end its input, and run it again with other arguments.
;;; Every page open shows the same run: what was written so far is kept
;;; (the last megabyte) and sent to a page that opens later.
;;;
;;; What the page sends, a letter then its text (as `encodeURIComponent`
;;; made it):
;;;   iTEXT   a line of input
;;;   d       the end of input
;;;   c       an interrupt (SIGINT)
;;;   rLINE   run again: LINE the arguments, split at spaces
;;;   q       stop serving
;;; What it is sent, JSON:
;;;   {"t":"hello","command":"…","arguments":"…","running":B,"text":"…"}
;;;   {"t":"start","arguments":"…"}    {"t":"out","text":"…"}
;;;   {"t":"exit","how":"…"}
;;; A line the command writes that is a 3D model, `#Lglb"…"`, is kept here
;;; and sent on as `#Lmodel"N"`: the page asks for it at `/model/N`
;;; (`lift`). The 3D viewer's own files are at `/viewer/…` (server.fx).
(define wire (load-module "wire.fx"))
(import wire json-string percent-decode utf8-decode)
(define server-m (load-module "server.fx"))
(import server-m start poll respond! respond-file! send! close! stop! viewer-file (type server event events) (effect front-eff))
(define kit-images (load-module "../kit/images.fx"))
(import kit-images base64-decode)
(define http-m server-m::http)
(import http-m header-of query-value (type request))
(define kit-macros (load-module "../kit/macros.fx"))
(import-with-syntax kit-macros (only loop))
(define kit-strings (load-module "../kit/strings.fx"))
(import kit-strings string-join string-split)
(define kit-numbers (load-module "../kit/numbers.fx"))
(import kit-numbers string->integer)

(define-type strings (listof string acyclic))
(define-effect main-eff (maxeff front-eff nondet (io clock) (io stdout) (io stderr) (io fs-read) (io args) (alloc @a) (read @a)))

"The run: the command's process (-1: not started), whether it runs, its
arguments, what it has written; and the WebSockets open."
(define-type run
  (productof (#:server server) (#:child int) (#:running bool) (#:arguments strings) (#:text string) (#:sockets (listof int acyclic))
             ;; The end of what the command wrote that may be a literal's start, kept until its line ends; and the
             ;; 3D models it has written (each a `.glb`'s base64), which a page asks for by number (`/model/N`).
             (#:held string) (#:models strings)))

(define* file-text (subr (maxeff (io fs-read) spin) (string) string)
  (lambda (f)
    (tagcase (read-file f)
      (#:data d (tagcase (bytes->utf8 d) (#:text u (utf8->string u)) (else y "")))
      (else y ""))))

"The value after `name` in `as`; \"\" if it is not there."
(define* option (subr spin (string strings) string)
  (lambda (name as)
    (cond ((or (null? as) (null? (cdr as))) "")
          ((string=? (car as) name) (car (cdr as)))
          (else (option name (cdr as))))))

"`as` after its options (`--name value` pairs): the command."
(define* command-of (subr spin (strings) strings)
  (lambda (as)
    (if (and (pair? as) (pair? (cdr as)) (> (string-length (car as)) 2) (string=? (substring (car as) 0 2) "--"))
        (command-of (cdr (cdr as)))
        as)))

(define* words (subr spin (string) strings)
  (lambda (line)
    (loop go spin ((l strings (string-split line #\space))) strings
      (cond ((null? l) nil) ((string=? (car l) "") (go (cdr l))) (else (cons (car l) (go (cdr l))))))))

(define* tell-all! (subr front-eff (run string) unit)
  (lambda (r json)
    (loop go front-eff ((l (listof int acyclic) (extract r #:sockets))) unit
      (if (null? l) #u (begin (send! (extract r #:server) (car l) json) (go (cdr l)))))))

(define* run-of (subr pure (run server int bool strings string (listof int acyclic)) run)
  (lambda (r s child running arguments text sockets)
    (product (#:server s) (#:child child) (#:running running) (#:arguments arguments) (#:text text) (#:sockets sockets)
             (#:held (extract r #:held)) (#:models (extract r #:models)))))

"What the command wrote, with its 3D models taken out: a line that is an
`#Lglb\"...\"` literal, whole, is kept here as model N (`models`, added to)
and written on as `#Lmodel\"N\"`, so that a page is sent a number and
not the model, and what is kept of the output stays small. `held` is what
came before `out` and was not yet a whole line; the end of this that may
be a literal's start is held in turn."
(define-type lifted (productof (#:text string) (#:held string) (#:models strings)))
(define* lift (subr spin (string string strings) lifted)
  (lambda (held out models)
    (let ((s (string-append held out)))
      (loop go spin ((from int 0) (acc strings nil) (models strings models)) lifted
        (let ((nl (string-search s "\n" from)))
          (if (< nl 0)
              (let* ((rest (substring s from (string-length s)))
                     (hold (or (string=? rest "#") (and (>= (string-length rest) 2) (string=? (substring rest 0 2) "#L")))))
                (product (#:text (apply string-append (reverse (if hold acc (cons rest acc))))) (#:held (if hold rest "")) (#:models models)))
              (let* ((line (substring s from nl)) (n (string-length line)))
                (if (and (> n 7) (string=? (substring line 0 6) "#Lglb\"") (char=? (string-ref line (- n 1)) #\"))
                    (go (+ nl 1) (cons (string-append "#Lmodel\"" (int->string (length models)) "\"\n") acc)
                        (append models (list (substring line 6 (- n 1)))))
                    (go (+ nl 1) (cons (string-append line "\n") acc) models)))))))))

"The command started with `arguments`, and the pages told."
(define* started (subr front-eff (run string string strings) run)
  (lambda (r program dir arguments)
    (tagcase (process-start (cons program arguments) dir)
      (#:started pid
        (begin (tell-all! r (string-append "{\"t\":\"start\",\"arguments\":" (json-string (string-join arguments " ")) "}"))
               (run-of r (extract r #:server) pid #t arguments "" (extract r #:sockets))))
      (#:failed e
        (let ((why (string-append program ": could not be run\n")))
          (begin (tell-all! r (string-append "{\"t\":\"start\",\"arguments\":" (json-string (string-join arguments " ")) "}"))
                 (tell-all! r (string-append "{\"t\":\"out\",\"text\":" (json-string why) "}"))
                 (tell-all! r "{\"t\":\"exit\",\"how\":\"not started\"}")
                 (run-of r (extract r #:server) -1 #f arguments why (extract r #:sockets))))))))

"What the command wrote since last asked, sent on and kept; and if it has
ended, that said."
(define* child-news (subr front-eff (run) run)
  (lambda (r)
    (if (not (extract r #:running)) r
        (let* ((pid (extract r #:child))
               (raw (process-output pid))
               (how (tagcase (process-status pid)
                      (#:running u "")
                      (#:exited code (string-append "exit " (int->string code)))
                      (#:signalled sig (string-append "signal " (int->string sig)))
                      (#:unknown u "ended")))
               ;; Its 3D models taken out (`lift`); what was held is let go when it has ended.
               (l (lift (extract r #:held) raw (extract r #:models)))
               (out (if (string=? how "") (extract l #:text) (string-append (extract l #:text) (extract l #:held))))
               (r (product (#:server (extract r #:server)) (#:child pid) (#:running (extract r #:running)) (#:arguments (extract r #:arguments))
                           (#:text (extract r #:text)) (#:sockets (extract r #:sockets))
                           (#:held (if (string=? how "") (extract l #:held) "")) (#:models (extract l #:models))))
               (text (let ((t (string-append (extract r #:text) out)))
                       (if (> (string-length t) 1048576) (substring t (- (string-length t) 1048576) (string-length t)) t))))
          (begin
            (if (string=? out "") #u (tell-all! r (string-append "{\"t\":\"out\",\"text\":" (json-string out) "}")))
            (if (string=? how "") #u (tell-all! r (string-append "{\"t\":\"exit\",\"how\":" (json-string how) "}")))
            ;; How it ended is kept after what it wrote, for a page that opens later.
            (run-of r (extract r #:server) pid (string=? how "") (extract r #:arguments)
                    (if (string=? how "") text (string-append text "\n[" how "]\n")) (extract r #:sockets)))))))

(define* without (subr spin ((listof int acyclic) int) (listof int acyclic))
  (lambda (l x) (cond ((null? l) nil) ((= (car l) x) (cdr l)) (else (cons (car l) (without (cdr l) x))))))

(define* main (subr main-eff () int)
  (lambda ()
    (let* ((as (loop go main-eff ((l (listof string @a) (the (listof string @a) (args)))) strings
                 (if (null? l) nil (cons (car l) (go (cdr l))))))
           (port (let ((v (string->integer (option "--port" as) 10))) (typecase v (int k k) (else z 0))))
           (page (option "--page" as))
           (dir (option "--dir" as))
           (command (command-of as)))
      (if (null? command)
          (begin (write-err "usage: console.fx -- [--port N] --relay RELAY --page PAGE --dir DIR COMMAND ARG...\n") 2)
          (tagcase (start (option "--relay" as) port)
            (#:failed why (begin (write-err (string-append "heist-web: " why "\n")) 1))
            (#:server s0
              (let* ((token (extract s0 #:token))
                     (program (car command))
                     (name (loop go spin ((i int (- (string-length program) 1))) string
                             (cond ((< i 0) program)
                                   ((char=? (string-ref program i) #\/) (substring program (+ i 1) (string-length program)))
                                   (else (go (- i 1))))))
                     (value-in query-value)
                     (allow? (lambda ((r request)) (string=? (value-in (extract r #:query) "t") token))))
                (begin
                  (write-out (string-append "http://" (if (string=? (option "--host" as) "") "127.0.0.1" (option "--host" as)) ":"
                                            (int->string (extract s0 #:port)) "/?t=" token "\n"))
                  (loop serve main-eff ((r run (product (#:server s0) (#:child -1) (#:running #f) (#:arguments (cdr command)) (#:text "")
                                                        (#:sockets (the (listof int acyclic) nil)) (#:held "") (#:models (the strings nil)))))
                        int
                    (begin
                      ;; A process's news (the relay's, the command's), or a second.
                      (pselect ((process-news) p #u)
                               ((sleep-until (i64+ (clock) (int->i64 1000000000))) u #u))
                      (let* ((polled (poll (extract r #:server) allow?))
                             (r (run-of r (extract polled #:server) (extract r #:child) (extract r #:running) (extract r #:arguments)
                                        (extract r #:text) (extract r #:sockets))))
                        (loop each main-eff ((evs events (extract polled #:events)) (r run r)) int
                          (if (null? evs)
                              (serve (child-news r))
                              (let ((s (extract r #:server)))
                                (tagcase (car evs)
                                  (#:request q
                                    (let ((id (extract q #:conn)) (req (extract q #:request)))
                                      (begin
                                        (cond ((not (string=? (extract req #:method) "GET")) (respond! s id 405 "text/plain" "GET only"))
                                              ((string=? (extract req #:path) "/favicon.ico") (respond! s id 204 "image/x-icon" ""))
                                              ;; The 3D viewer's files (front/viewer): the same for all, and asked for without the token.
                                              ((not (string=? (viewer-file (extract req #:path)) ""))
                                               (let ((file (string-append "viewer/" (viewer-file (extract req #:path)))))
                                                 (tagcase (file-info file)
                                                   (#:info i (respond-file! s id "text/javascript; charset=utf-8" file (extract i #:size)))
                                                   (#:failed e (respond! s id 404 "text/plain" "the viewer's file is not there")))))
                                              ((not (allow? req)) (respond! s id 403 "text/plain" "This address needs the token heist-web printed (?t=...)."))
                                              ;; A 3D model the command wrote, by its number.
                                              ((and (> (string-length (extract req #:path)) 7) (string=? (substring (extract req #:path) 0 7) "/model/"))
                                               (let* ((path (extract req #:path))
                                                      (k (let ((v (string->integer (substring path 7 (string-length path)) 10))) (typecase v (int k k) (else z -1))))
                                                      (found (loop go spin ((l strings (extract r #:models)) (i int 0)) strings
                                                               (cond ((null? l) nil) ((= i k) (list (car l))) (else (go (cdr l) (+ i 1)))))))
                                                 (if (null? found) (respond! s id 404 "text/plain" "no such model")
                                                     (respond! s id 200 "model/gltf-binary" (base64-decode (car found))))))
                                              ((not (string=? (extract req #:path) "/")) (respond! s id 404 "text/plain" "not found"))
                                              (else (respond! s id 200 "text/html; charset=utf-8" (file-text page))))
                                        (each (cdr evs) r))))
                                  (#:opened q
                                    (let* ((id (extract q #:conn))
                                           (r (run-of r s (extract r #:child) (extract r #:running) (extract r #:arguments) (extract r #:text)
                                                      (cons id (extract r #:sockets)))))
                                      (begin
                                        (send! s id (string-append "{\"t\":\"hello\",\"command\":" (json-string name)
                                                                   ",\"arguments\":" (json-string (string-join (extract r #:arguments) " "))
                                                                   ",\"running\":" (if (or (extract r #:running) (< (extract r #:child) 0)) "true" "false")
                                                                   ",\"text\":" (json-string (extract r #:text)) "}"))
                                        ;; The first page to open starts the command.
                                        (each (cdr evs) (if (< (extract r #:child) 0) (started r program dir (extract r #:arguments)) r)))))
                                  (#:closed id
                                    (each (cdr evs) (run-of r s (extract r #:child) (extract r #:running) (extract r #:arguments) (extract r #:text)
                                                            (without (extract r #:sockets) id))))
                                  (#:message m
                                    (let* ((text (extract m #:text))
                                           (kind (if (string=? text "") #\space (string-ref text 0)))
                                           (rest (utf8-decode (percent-decode (if (string=? text "") "" (substring text 1 (string-length text))))))
                                           (pid (extract r #:child)))
                                      (cond ((char=? kind #\q)
                                             (begin (if (extract r #:running) (begin (process-signal pid 15) #u) #u)
                                                    (tell-all! r "{\"t\":\"bye\"}")
                                                    ;; A moment for the relay to send that.
                                                    (sleep-until (i64+ (clock) (int->i64 100000000)))
                                                    (stop! s)
                                                    0))
                                            ((char=? kind #\r)
                                             (let ((r (child-news r)))
                                               (begin (if (extract r #:running) (begin (process-signal pid 15) #u) #u)
                                                      (each (cdr evs) (started r program dir (words rest))))))
                                            ((not (extract r #:running)) (each (cdr evs) r))
                                            ((char=? kind #\i) (begin (process-write pid (string-append rest "\n")) (each (cdr evs) r)))
                                            ((char=? kind #\d) (begin (process-close-input pid) (each (cdr evs) r)))
                                            ((char=? kind #\c) (begin (process-signal pid 2) (each (cdr evs) r)))
                                            (else (each (cdr evs) r))))))))))))))))))))
