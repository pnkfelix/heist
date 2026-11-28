;;; server.fx: a web server for an FX-26 program: HTTP requests answered,
;;; and WebSockets kept open, both ways.
;;;
;;; FX-26 has no sockets, so the bytes are carried by a child process,
;;; relay.py, which listens on 127.0.0.1 and talks in lines (its header says
;;; them). What the bytes mean is http.fx's.
;;;
;;; The server is a value the program keeps: `start` gives it, `poll` takes
;;; what the relay has said since and gives the server after, with the
;;; events for the program to act on:
;;;   request   an HTTP request: answer it with `respond!`
;;;   opened    a connection became a WebSocket (the program allowed its
;;;             request: `poll`'s `allow?`)
;;;   message   a WebSocket's client sent a text (or binary) message
;;;   closed    a connection ended
;;; `respond-file!` answers a request with a file, which the relay reads.
;;; `send!` sends a WebSocket a text, `close!` ends a connection, `stop!`
;;; ends the relay. `poll` never waits: a program waits for a process's
;;; news (`process-news`, in a `pselect`), then polls.
;;;
;;; The relay's token (`server`'s `#:token`) is 32 random hex digits: a
;;; program should give it to the page it serves to its user, and allow a
;;; WebSocket only if its request brings it back. Any page in the user's
;;; browser can open a WebSocket to 127.0.0.1, and only the token tells
;;; the program's own page from another site's.
;;;
;;; A module file of no state: (define server (load-module "front/server.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-numbers (load-module "../kit/numbers.fx"))
      (import kit-numbers string->integer))
(hide (define wire (load-module "wire.fx"))
      (import wire hex-encode hex-decode utf8-bytes))
(define http (load-module "http.fx"))
(hide (import http parse-request response upgrade? upgrade-response parse-frame frame
              op-continuation op-text op-binary op-close op-ping op-pong (type request)))

"What the server's procedures do: ask and write a child process. `start`
also waits a little, for the relay to say it listens."
(define-effect front-eff (maxeff (io process) spin))

"A connection: what it has sent that is not yet a whole request or frame;
whether it is a WebSocket; and the message a WebSocket's client is part
way through (frames of one message)."
(define-type conn (productof (#:id int) (#:buffer string) (#:ws bool) (#:partial string)))
(define-type conns (listof conn acyclic))
(define-type server
  (productof (#:process int) (#:port int) (#:token string) (#:pending string) (#:conns conns)))

(define-type event
  (sumof (#:request (productof (#:conn int) (#:request request)))
         (#:opened (productof (#:conn int) (#:request request)))
         (#:message (productof (#:conn int) (#:text string)))
         (#:closed int)))
(define-type events (listof event acyclic))

(hide (define number (subr pure (string) int)
  (lambda (s) (let ((v (string->integer s 10))) (typecase v (int k k) (else z -1))))))

"The words of a relay's line: what is between its spaces."
(hide (define words (subr spin (string) (listof string acyclic))
  (lambda (line)
    (let ((n (string-length line)))
      (loop go spin ((i int 0)) (listof string acyclic)
        (if (>= i n) nil
            (let* ((sp (string-search line " " i)) (e (if (< sp 0) n sp)))
              (if (= e i) (go (+ i 1)) (cons (substring line i e) (go (+ e 1)))))))))))

"Bytes `bytes` written to connection `id`."
(hide (define write! (subr front-eff (server int string) unit)
  (lambda (s id bytes)
    (begin (process-write (extract s #:process) (string-append "D " (int->string id) " " (hex-encode bytes) "\n")) #u))))

"Connection `id` ended, once what was written to it is sent."
(define close! (subr front-eff (server int) unit)
  (lambda (s id)
    (begin (process-write (extract s #:process) (string-append "C " (int->string id) "\n")) #u)))

"An HTTP request on connection `id` answered: a status, the type of the
body, the body (a byte string: text in ASCII, or encoded by the caller)."
(define respond! (subr front-eff (server int int string string) unit)
  (lambda (s id code content-type body) (write! s id (response code content-type body))))

"An HTTP request on connection `id` answered with file `path`, `size`
bytes of type `content-type`: the relay reads and sends the file itself.
The caller says the size (Fixpt's `file-info`). `path` is a string of
characters (not bytes): it crosses as UTF-8."
(define respond-file! (subr front-eff (server int string string int) unit)
  (lambda (s id content-type path size)
    (begin
      (write! s id (string-append "HTTP/1.1 200 OK\r\nContent-Type: " content-type "\r\nContent-Length: " (int->string size)
                                  "\r\nCache-Control: no-store\r\n\r\n"))
      (process-write (extract s #:process)
                     (string-append "F " (int->string id) " " (hex-encode (utf8-bytes path)) "\n"))
      #u)))

"The file of Heist's 3D viewer (front/viewer: its own script, and three.js
as kept there) that address `path` asks for, by its name under that
directory; \"\" if `path` asks for none of them. They are the same for
every user and say nothing of one, so a server gives them without the
token (a script imported by another cannot bring it)."
(define viewer-file (subr pure (string) string)
  (lambda (path)
    (let ((is (lambda ((name string)) (string=? path (string-append "/viewer/" name)))))
      (cond ((is "viewer.js") "viewer.js")
            ((is "three/build/three.module.js") "three/build/three.module.js")
            ((is "three/build/three.core.js") "three/build/three.core.js")
            ((is "three/addons/controls/OrbitControls.js") "three/addons/controls/OrbitControls.js")
            ((is "three/addons/loaders/GLTFLoader.js") "three/addons/loaders/GLTFLoader.js")
            ((is "three/addons/utils/BufferGeometryUtils.js") "three/addons/utils/BufferGeometryUtils.js")
            ((is "three/addons/utils/SkeletonUtils.js") "three/addons/utils/SkeletonUtils.js")
            ((is "three/addons/exporters/USDZExporter.js") "three/addons/exporters/USDZExporter.js")
            ((is "three/addons/libs/fflate.module.js") "three/addons/libs/fflate.module.js")
            (else "")))))

"Text `text` sent to WebSocket `id`. It should be ASCII (wire.fx's
`json-string` makes any string so)."
(define send! (subr front-eff (server int string) unit)
  (lambda (s id text) (write! s id (frame op-text text))))

"The relay ended, and every connection with it."
(define stop! (subr front-eff (server) unit)
  (lambda (s) (begin (process-close-input (extract s #:process)) (process-signal (extract s #:process) 15) #u)))

"A relay started on `port` (0: any free port), by running `relay` (the
path of relay.py) with python3: the server, once the relay says it
listens; or why not."
(define start (subr (maxeff front-eff (io clock)) (string int) (sumof (#:server server) (#:failed string)))
  (lambda (relay port)
    (tagcase (process-start (list "python3" relay (int->string port)) "")
      (#:failed e (sum #:failed "python3 could not be run"))
      (#:started pid
        ;; Its first line, waited for: 5 s at most, looked for every 5 ms.
        (loop wait (maxeff front-eff (io clock)) ((tries int 0) (got string "")) (sumof (#:server server) (#:failed string))
          (let* ((got (string-append got (process-output pid)))
                 (nl (string-search got "\n" 0)))
            (cond ((>= nl 0)
                   (let ((ws (words (substring got 0 nl))))
                     (if (and (= (length ws) 3) (string=? (car ws) "L"))
                         (sum #:server (product (#:process pid) (#:port (number (car (cdr ws)))) (#:token (car (cdr (cdr ws))))
                                                (#:pending (substring got (+ nl 1) (string-length got))) (#:conns (the conns nil))))
                         (sum #:failed (substring got 0 nl)))))
                  ((> tries 1000) (sum #:failed "the relay said nothing"))
                  (else (begin (sleep-until (i64+ (clock) (int->i64 5000000))) (wait (+ tries 1) got))))))))))

(hide (define find-conn (subr spin (conns int) (listof conn acyclic))
  (lambda (cs id)
    (cond ((null? cs) nil) ((= (extract (car cs) #:id) id) (list (car cs))) (else (find-conn (cdr cs) id))))))
(hide (define without (subr spin (conns int) conns)
  (lambda (cs id)
    (cond ((null? cs) nil) ((= (extract (car cs) #:id) id) (cdr cs)) (else (cons (car cs) (without (cdr cs) id)))))))

(hide (define-type progress (productof (#:conn conn) (#:events events))))

"Connection `c`, with more bytes in its buffer: each whole request or
frame taken from it and acted on; the connection after, and the events
(last first) onto `evs`."
(hide (define advance (subr front-eff (server conn (subr spin (request) bool) events) progress)
  (lambda (s c allow? evs)
    (let ((id (extract c #:id)))
      (loop go front-eff ((buffer string (extract c #:buffer)) (ws bool (extract c #:ws)) (partial string (extract c #:partial)) (evs events evs)) progress
        (let ((stay (lambda ((buffer string) (evs events))
                      (product (#:conn (product (#:id id) (#:buffer buffer) (#:ws ws) (#:partial partial))) (#:events evs)))))
          (if ws
              (tagcase (parse-frame buffer)
                (#:more u (stay buffer evs))
                (#:bad why (begin (close! s id) (stay "" evs)))
                (#:frame f
                  (let ((op (extract f #:opcode)) (payload (extract f #:payload)) (rest (extract f #:rest)))
                    (cond ((or (= op op-text) (= op op-binary) (= op op-continuation))
                           (let ((whole (string-append partial payload)))
                             (if (extract f #:fin)
                                 (go rest ws "" (cons (sum #:message (product (#:conn id) (#:text whole))) evs))
                                 (go rest ws whole evs))))
                          ((= op op-ping) (begin (write! s id (frame op-pong payload)) (go rest ws partial evs)))
                          ((= op op-close) (begin (write! s id (frame op-close "")) (close! s id) (stay "" evs)))
                          (else (go rest ws partial evs))))))
              (tagcase (parse-request buffer)
                (#:more u (stay buffer evs))
                (#:bad why (begin (respond! s id 400 "text/plain" why) (close! s id) (stay "" evs)))
                (#:request p
                  (let ((r (extract p #:request)) (rest (extract p #:rest)))
                    (cond ((not (upgrade? r))
                           (go rest ws partial (cons (sum #:request (product (#:conn id) (#:request r))) evs)))
                          ((allow? r)
                           (begin (write! s id (upgrade-response r))
                                  (go rest #t "" (cons (sum #:opened (product (#:conn id) (#:request r))) evs))))
                          (else (begin (respond! s id 403 "text/plain" "not allowed") (close! s id) (stay "" evs))))))))))))))

"What the relay has said since last asked, acted on: the server after,
and the events in order. `allow?` says whether a request to become a
WebSocket may (else it is answered 403). Never waits."
(define poll (subr front-eff (server (subr spin (request) bool)) (productof (#:server server) (#:events events)))
  (lambda (s allow?)
    (let ((text (string-append (extract s #:pending) (process-output (extract s #:process)))))
      (loop go front-eff ((i int 0) (cs conns (extract s #:conns)) (evs events nil)) (productof (#:server server) (#:events events))
        (let ((nl (string-search text "\n" i)))
          (if (< nl 0)
              (product (#:server (product (#:process (extract s #:process)) (#:port (extract s #:port)) (#:token (extract s #:token))
                                          (#:pending (substring text i (string-length text))) (#:conns cs)))
                       (#:events (reverse evs)))
              (let* ((ws (words (substring text i nl)))
                     (word (if (pair? ws) (car ws) ""))
                     (id (if (and (pair? ws) (pair? (cdr ws))) (number (car (cdr ws))) -1)))
                (cond ((string=? word "O")
                       (go (+ nl 1) (cons (product (#:id id) (#:buffer "") (#:ws #f) (#:partial "")) cs) evs))
                      ((string=? word "C")
                       (go (+ nl 1) (without cs id) (if (pair? (find-conn cs id)) (cons (sum #:closed id) evs) evs)))
                      ((and (string=? word "D") (= (length ws) 3) (pair? (find-conn cs id)))
                       (let* ((c (car (find-conn cs id)))
                              (p (advance s (product (#:id id) (#:buffer (string-append (extract c #:buffer) (hex-decode (car (cdr (cdr ws))))))
                                                     (#:ws (extract c #:ws)) (#:partial (extract c #:partial)))
                                          allow? evs)))
                         (go (+ nl 1) (cons (extract p #:conn) (without cs id)) (extract p #:events))))
                      (else (go (+ nl 1) cs evs))))))))))
