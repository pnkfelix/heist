;;; web.fx: a page in a web browser as a front end (frame.fx's
;;; `front-end`; `bin/heist-edit --web`), by front's server
;;; (../front/server.fx).
;;;
;;; The page (web.html) draws the editor's screen and sends what the user
;;; does. Keys go as the bytes a terminal would send for them, so the
;;; editor reads them as it reads a terminal's (keys.fx): the same keys do
;;; the same things. What a terminal cannot say goes as itself: the size
;;; of the page in rows and columns, and the mouse.
;;;
;;; What the page sends, words between spaces:
;;;   k HEX              keys, as a terminal's bytes
;;;   r ROWS COLUMNS     the page's size
;;;   m R1 C1 R2 C2      the mouse pressed at row R1, column C1, let go at
;;;                      R2, C2 (frame.fx's `mouse`)
;;; What it is sent, JSON:
;;;   {"t":"screen","h":H,"w":W,"rows":[[R,"text",[[START,END,"face"],…]],…],"cursor":[R,C],
;;;    "images":[[N,ROW,COLUMN,ROWS,COLUMNS,INLINE],…],
;;;    "kinds":[K,…],"policy":P}
;;; K, for each image in order: 0 an image's bytes, 1 SVG text, 2 an HTML
;;; page's text, 3 a 3D model (a `.glb`'s bytes: the page's viewer shows it). P: how the page is to show the last two (buffer.fx's
;;; `literal-policy`: 0 as images, 1 in frames, 2 cleaned, 3 as they are).
;;;       the rows that changed (all of them, to a page just opened, or
;;;       when the size changed), each without its trailing spaces; and
;;;       every image shown: the page gets image N at `/image/N` (with the
;;;       token), and fits it in that rectangle of cells
;;;   {"t":"settled","messages":N}
;;;       the editor has no more to do for now, having had N messages from
;;;       this page: the page shows it is working until then, and what
;;;       drives a page (a test) waits for it
;;;   {"t":"bye"}        the editor has ended
;;;
;;; Every page open shows the one editor, at the size the last `r` said.
;;; The address has the relay's token, which a page must bring back to
;;; open its WebSocket (server.fx says why).
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)))
(hide (import m-lower m-base m-buffer))
(hide (import m-mid m-frame))
(hide (import m-buffer literal-policy))
(hide (import m-base text-of-file read-key (type key row rows screen span spans strings image-places) (effect cmd-eff)))
(hide (import m-frame (type input front-end) (effect front-end-eff)))
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-numbers (load-module "../kit/numbers.fx"))
      (import kit-numbers string->integer))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-split string-prefix? string-suffix?))
(hide (define kit-images (load-module "../kit/images.fx"))
      (import kit-images base64-decode svg? html? glb? text->bytes))
(hide (define wire (load-module "../front/wire.fx"))
      (import wire json-string hex-decode))
(hide (define server-m (load-module "../front/server.fx"))
      (import server-m start poll respond! respond-file! send! stop! viewer-file (type server event events)))
(hide (define http-m server-m::http)
      (import http-m query-value (type request)))

"The server, once started (none or one); the WebSockets open; what the
pages have sent and the editor not yet taken, oldest first; the size the
page last said; and the screen last painted."
(hide (define web-server (ref (listof server acyclic) @ed) (new nil)))
(hide (define web-sockets (ref (listof int acyclic) @ed) (new nil)))
(hide (define web-inputs (ref (listof input acyclic) @ed) (new nil)))
(hide (define web-rows (ref int @ed) (new 24)))
(hide (define web-columns (ref int @ed) (new 80)))
(hide (define web-shown (ref (listof screen acyclic) @ed) (new nil)))
"The images shown so far, each a file or (`file` \"\") the base64 of one: a
page asks for one by its number here (`/image/N`), so no page names a
file."
(hide (define-type shown-image (productof (#:file string) (#:data string))))
(hide (define web-images (ref (listof shown-image acyclic) @ed) (new nil)))
(hide (define* image-number! (subr (maxeff (read @ed) (write @ed) (alloc @ed) spin) (string string) int)
  (lambda (file data)
    (let ((n (loop go spin ((l (listof shown-image acyclic) (get web-images)) (i int 0)) int
               (cond ((null? l) -1)
                     ((and (string=? (extract (car l) #:file) file) (string=? (extract (car l) #:data) data)) i)
                     (else (go (cdr l) (+ i 1)))))))
      (if (>= n 0) n
          (begin (set web-images (append (get web-images) (list (product (#:file file) (#:data data)))))
                 (- (length (get web-images)) 1)))))))
(hide (define* image-numbered (subr (maxeff (read @ed) spin) (int) (listof shown-image acyclic))
  (lambda (n)
    (loop go spin ((l (listof shown-image acyclic) (get web-images)) (i int 0)) (listof shown-image acyclic)
      (cond ((null? l) nil) ((= i n) (list (car l))) (else (go (cdr l) (+ i 1))))))))

"How many messages each page (its WebSocket) has sent; and whether one has
come, or a page opened, that `next` has not yet answered for (`settled`,
below)."
(hide (define-type heard (productof (#:id int) (#:count int))))
(hide (define web-heard (ref (listof heard acyclic) @ed) (new nil)))
(hide (define* heard-of (subr (maxeff (read @ed) spin) (int) int)
  (lambda (id)
    (loop go spin ((l (listof heard acyclic) (get web-heard))) int
      (cond ((null? l) 0) ((= (extract (car l) #:id) id) (extract (car l) #:count)) (else (go (cdr l))))))))
(hide (define* set-heard! (subr (maxeff (read @ed) (write @ed) spin) (int int) unit)
  ;; `count` < 0: the page forgotten.
  (lambda (id count)
    (set web-heard
         (let ((others (loop go spin ((l (listof heard acyclic) (get web-heard))) (listof heard acyclic)
                         (cond ((null? l) nil) ((= (extract (car l) #:id) id) (go (cdr l))) (else (cons (car l) (go (cdr l))))))))
           (if (< count 0) others (cons (product (#:id id) (#:count count)) others)))))))
(hide (define web-unanswered (ref bool @ed) (new #f)))

(hide (define* number (subr pure (string) int)
  (lambda (s) (let ((v (string->integer s 10))) (typecase v (int k k) (else z -1))))))

;;; ------------------------------------------------------------ the screen, as JSON

(hide (define* spans=? (subr spin (spans spans) bool)
  (lambda (a b)
    (cond ((null? a) (null? b))
          ((null? b) #f)
          (else (and (= (extract (car a) #:start) (extract (car b) #:start))
                     (= (extract (car a) #:end) (extract (car b) #:end))
                     (symbol=? (extract (car a) #:face) (extract (car b) #:face))
                     (spans=? (cdr a) (cdr b))))))))

"Row number `r`, `rw`, as `[r,\"text\",[[start,end,\"face\"],…]]`: the text
without its trailing spaces (the page pads it)."
(hide (define* row-json (subr spin (int row) string)
  (lambda (r rw)
    (let* ((text (extract rw #:text))
           (end (loop go spin ((i int (string-length text))) int
                  (if (and (> i 0) (char=? (string-ref text (- i 1)) #\space)) (go (- i 1)) i))))
      (apply string-append
             (append (list "[" (int->string r) "," (json-string (substring text 0 end)) ",[")
                     (loop go spin ((ss spans (extract rw #:spans)) (first bool #t)) strings
                       (if (null? ss) nil
                           (cons (string-append (if first "" ",")
                                                "[" (int->string (extract (car ss) #:start)) "," (int->string (extract (car ss) #:end))
                                                ",\"" (symbol->string (extract (car ss) #:face)) "\"]")
                                 (go (cdr ss) #f))))
                     (list "]]")))))))

"The message that changes a page from showing `old` to showing `new`; all
of `new`'s rows if `whole`, or the sizes differ."
(hide (define* screen-json (subr (maxeff (read @ed) (write @ed) (alloc @ed) spin) (screen screen bool) string)
  (lambda (old new whole)
    (let* ((whole (or whole (not (= (extract old #:height) (extract new #:height))) (not (= (extract old #:width) (extract new #:width)))))
           (changed
            (loop go spin ((r int 0) (news rows (extract new #:rows)) (olds rows (extract old #:rows)) (first bool #t)) strings
              (if (null? news) nil
                  (let ((same (and (not whole) (pair? olds)
                                   (string=? (extract (car news) #:text) (extract (car olds) #:text))
                                   (spans=? (extract (car news) #:spans) (extract (car olds) #:spans))))
                        (rest-olds (if (pair? olds) (cdr olds) olds)))
                    (if same (go (+ r 1) (cdr news) rest-olds first)
                        (cons (string-append (if first "" ",") (row-json r (car news)))
                              (go (+ r 1) (cdr news) rest-olds #f))))))))
      (apply string-append
             (append (list "{\"t\":\"screen\",\"h\":" (int->string (extract new #:height)) ",\"w\":" (int->string (extract new #:width))
                           ",\"rows\":[")
                     changed
                     (list "],\"cursor\":[" (int->string (extract new #:cursor-row)) "," (int->string (extract new #:cursor-column)) "]"
                           ",\"images\":[")
                     (loop go (maxeff (read @ed) (write @ed) (alloc @ed) spin) ((is image-places (extract new #:images)) (first bool #t)) strings
                       (if (null? is) nil
                           (let ((i (car is)))
                             (cons (string-append (if first "" ",")
                                                  "[" (int->string (image-number! (extract i #:file) (extract i #:data))) "," (int->string (extract i #:row))
                                                  "," (int->string (extract i #:column)) "," (int->string (extract i #:rows))
                                                  "," (int->string (extract i #:columns))
                                                  ;; 1: an image literal in a text (put at its place's corner); 0: a file's, its window's.
                                                  (if (string=? (extract i #:file) "") ",1" ",0") "]")
                                   (go (cdr is) #f)))))
                     (list "],\"kinds\":[")
                     (loop go spin ((is image-places (extract new #:images)) (first bool #t)) strings
                       (if (null? is) nil
                           (let ((i (car is)))
                             (cons (string-append (if first "" ",")
                                                  (cond ((not (string=? (extract i #:file) "")) "0")
                                                        ((glb? (extract i #:data)) "3")
                                                        ((html? (extract i #:data)) "2")
                                                        ((svg? (extract i #:data)) "1")
                                                        (else "0")))
                                   (go (cdr is) #f)))))
                     (list "],\"policy\":" (int->string (get literal-policy)) "}")))))))

(hide (define blank-screen screen m-base::no-screen))

"The type of an image file, by its name, as a browser is told it."
(hide (define* image-type (subr pure (string) string)
  (lambda (file)
    (let ((f (string-downcase file)))
      (cond ((string-suffix? ".png" f) "image/png")
            ((or (string-suffix? ".jpg" f) (string-suffix? ".jpeg" f)) "image/jpeg")
            ((string-suffix? ".gif" f) "image/gif")
            ((string-suffix? ".bmp" f) "image/bmp")
            ((string-suffix? ".webp" f) "image/webp")
            (else "application/octet-stream"))))))

"The type of the image whose file is byte string `bytes`, by how it begins."
(hide (define* bytes-image-type (subr pure (string) string)
  (lambda (bytes)
    (let ((is (lambda ((at int) (text string))
                (and (<= (+ at (string-length text)) (string-length bytes))
                     (string=? (substring bytes at (+ at (string-length text))) text)))))
      (cond ((is 1 "PNG") "image/png")
            ((is 0 "glTF") "model/gltf-binary")
            ((is 0 "GIF8") "image/gif")
            ((is 0 "BM") "image/bmp")
            ((and (is 0 "RIFF") (is 8 "WEBP")) "image/webp")
            ((and (>= (string-length bytes) 2) (= (char->integer (string-ref bytes 0)) 255) (= (char->integer (string-ref bytes 1)) 216)) "image/jpeg")
            ((svg? bytes) "image/svg+xml")
            (else "application/octet-stream"))))))

"The painter's hook: what changed sent to every page open, and the screen kept."
(hide (define* web-paint (subr cmd-eff (screen screen) unit)
  (lambda (old new)
    (let ((ss (get web-server)))
      (begin
        (if (and (pair? ss) (pair? (get web-sockets)))
            (let ((json (screen-json old new #f)))
              (loop go cmd-eff ((l (listof int acyclic) (get web-sockets))) unit
                (if (null? l) #u (begin (send! (car ss) (car l) json) (go (cdr l))))))
            #u)
        (set web-shown (list new)))))))

;;; ------------------------------------------------------------ serving

"The server started on `port` (0: any free port), and its address said on
the standard output: whether it started (if not, why is said on the
standard error)."
(hide (define* web-start! (subr front-end-eff (int) bool)
  (lambda (port)
    (tagcase (start "../front/relay.py" port)
      (#:failed why (begin (write-err (string-append "heist-edit --web: " why "\n")) #f))
      (#:server s
        (begin
          (set web-server (list s))
          ;; The host in the address: this machine's own, unless the launcher says the relay listens on more
          ;; (HEIST_HOST, with HEIST_LISTEN: bin/heist-edit --listen).
          (write-out (string-append "http://" (tagcase (get-environment-variable "HEIST_HOST") (#:value h (if (string=? h "") "127.0.0.1" h)) (else z "127.0.0.1"))
                                    ":" (int->string (extract s #:port)) "/?t=" (extract s #:token) "\n"))
          #t))))))

"The keys bytes `bytes` are, as a terminal would send them: read by the
reader a terminal's are (keys.fx), from the bytes alone."
(hide (define* keys-of (subr (maxeff (read @ed) (write @ed) (alloc @ed) spin) (string) (listof input acyclic))
  (lambda (bytes)
    (let* ((at (the (ref int @ed) (new 0)))
           (next-byte (lambda ((timeout int))
                        (let ((i (get at)))
                          (if (>= i (string-length bytes)) (the (oneof false int) #f)
                              (begin (set at (+ i 1)) (the (oneof false int) (char->integer (string-ref bytes i)))))))))
      (loop go (maxeff (read @ed) (write @ed) spin) () (listof input acyclic)
        (let ((k (read-key next-byte 0)))
          (typecase k
            (bool f nil)
            (else y (cons (the input (sum #:key y)) (go))))))))))

(hide (define* without (subr spin ((listof int acyclic) int) (listof int acyclic))
  (lambda (l x) (cond ((null? l) nil) ((= (car l) x) (cdr l)) (else (cons (car l) (without (cdr l) x)))))))

"What the pages have sent since last asked, taken: requests answered, and
keys, sizes and the mouse queued as inputs (`web-inputs`)."
(hide (define* web-poll! (subr cmd-eff () unit)
  (lambda ()
    (let ((ss (get web-server)))
      (if (null? ss) #u
          (let* ((token (extract (car ss) #:token))
                 (value-in query-value)
                 (allow? (lambda ((r request)) (string=? (value-in (extract r #:query) "t") token)))
                 (polled (poll (car ss) allow?))
                 (s (extract polled #:server)))
            (begin
              (set web-server (list s))
              (loop each cmd-eff ((evs events (extract polled #:events))) unit
                (if (null? evs) #u
                    (begin
                      (tagcase (car evs)
                        (#:request q
                          (let ((id (extract q #:conn)) (req (extract q #:request)))
                            (cond ((not (string=? (extract req #:method) "GET")) (respond! s id 405 "text/plain" "GET only"))
                                  ((string=? (extract req #:path) "/favicon.ico") (respond! s id 204 "image/x-icon" ""))
                                  ;; The 3D viewer's files (front/viewer): the same for all, and asked for without the token.
                                  ((not (string=? (viewer-file (extract req #:path)) ""))
                                   (let ((file (string-append "../front/viewer/" (viewer-file (extract req #:path)))))
                                     (tagcase (file-info file)
                                       (#:info i (respond-file! s id "text/javascript; charset=utf-8" file (extract i #:size)))
                                       (#:failed e (respond! s id 404 "text/plain" "the viewer's file is not there")))))
                                  ((not (allow? req)) (respond! s id 403 "text/plain" "This address needs the token heist-edit printed (?t=...)."))
                                  ((string=? (extract req #:path) "/") (respond! s id 200 "text/html; charset=utf-8" (text-of-file "web.html")))
                                  ;; An image shown, by its number: no other file can be asked for.
                                  ((string-prefix? "/image/" (extract req #:path))
                                   (let* ((path (extract req #:path))
                                          (found (image-numbered (number (substring path 7 (string-length path))))))
                                     (cond ((null? found) (respond! s id 404 "text/plain" "no such image"))
                                           ;; An image literal's: its bytes, from its base64.
                                           ;; An `#Lsvg` literal's: its text, as UTF-8.
                                           ;; An `#Lhtml` literal's: its text, as text. Never as a page: asked for
                                           ;; by its address it would be one of the editor's own, and run as such.
                                           ((and (string=? (extract (car found) #:file) "") (html? (extract (car found) #:data)))
                                            (respond! s id 200 "text/plain; charset=utf-8" (text->bytes (extract (car found) #:data))))
                                           ((and (string=? (extract (car found) #:file) "") (svg? (extract (car found) #:data)))
                                            (respond! s id 200 "image/svg+xml" (text->bytes (extract (car found) #:data))))
                                           ((string=? (extract (car found) #:file) "")
                                            (let ((bytes (base64-decode (extract (car found) #:data))))
                                              (respond! s id 200 (bytes-image-type bytes) bytes)))
                                           (else
                                            (let ((file (extract (car found) #:file)))
                                              (tagcase (file-info file)
                                                (#:info i (respond-file! s id (image-type file) file (extract i #:size)))
                                                (#:failed e (respond! s id 404 "text/plain" "no such image"))))))))
                                  (else (respond! s id 404 "text/plain" "not found")))))
                        (#:opened q
                          (begin
                            (set web-sockets (cons (extract q #:conn) (get web-sockets)))
                            (set web-unanswered #t)
                            ;; The whole screen, as it is, to the page just opened.
                            (if (pair? (get web-shown))
                                (send! s (extract q #:conn) (screen-json blank-screen (car (get web-shown)) #t))
                                #u)))
                        (#:closed id (begin (set web-sockets (without (get web-sockets) id)) (set-heard! id -1)))
                        (#:message m
                          (let* ((heard (begin (set-heard! (extract m #:conn) (+ 1 (heard-of (extract m #:conn)))) (set web-unanswered #t) #u))
                                 (ws (string-split (extract m #:text) #\space))
                                 (word (if (pair? ws) (car ws) ""))
                                 (ns (loop go spin ((l (listof string acyclic) (if (pair? ws) (cdr ws) nil))) (listof int acyclic)
                                       (if (null? l) nil (cons (number (car l)) (go (cdr l)))))))
                            (cond ((and (string=? word "k") (pair? ws) (pair? (cdr ws)))
                                   (set web-inputs (append (get web-inputs) (keys-of (hex-decode (car (cdr ws)))))))
                                  ((and (string=? word "r") (= (length ns) 2) (>= (car ns) 3) (>= (car (cdr ns)) 10)
                                        (<= (car ns) 500) (<= (car (cdr ns)) 1000))
                                   (begin (set web-rows (car ns)) (set web-columns (car (cdr ns)))
                                          (set web-inputs (append (get web-inputs)
                                                                  (list (the input (sum #:resize (product (#:rows (car ns)) (#:columns (car (cdr ns)))))))))))
                                  ((and (string=? word "m") (= (length ns) 4)
                                        (>= (car ns) 0) (>= (car (cdr ns)) 0) (>= (car (cdr (cdr ns))) 0) (>= (car (cdr (cdr (cdr ns)))) 0))
                                   (set web-inputs (append (get web-inputs)
                                                           (list (the input (sum #:mouse (product (#:row (car ns)) (#:column (car (cdr ns)))
                                                                                                  (#:to-row (car (cdr (cdr ns))))
                                                                                                  (#:to-column (car (cdr (cdr (cdr ns))))))))))))
                                  (else #u)))))
                      (each (cdr evs))))))))))))

"The pages told the editor has ended, and the server stopped."
(hide (define* web-stop! (subr front-end-eff () unit)
  (lambda ()
    (let ((ss (get web-server)))
      (if (null? ss) #u
          (begin
            (loop go front-end-eff ((l (listof int acyclic) (get web-sockets))) unit
              (if (null? l) #u (begin (send! (car ss) (car l) "{\"t\":\"bye\"}") (go (cdr l)))))
            ;; A moment for the relay to send that.
            (sleep-until (i64+ (clock) (int->i64 100000000)))
            (stop! (car ss))
            (set web-server nil)))))))

"The oldest input waiting, taken; `none` if there is none."
(hide (define* take-input! (subr (maxeff (read @ed) (write @ed)) () input)
  (lambda ()
    (let ((l (get web-inputs)))
      (if (null? l) (the input (sum #:none #u))
          (begin (set web-inputs (cdr l)) (car l)))))))

"A page in a browser, served on `port` (0: any free port), as a front end."
(define* web-front-end (subr pure (int) front-end)
  (lambda (port)
    (product
     (#:start (lambda () (web-start! port)))
     (#:stop (lambda () (web-stop!)))
     (#:size (lambda () (product (#:rows (get web-rows)) (#:columns (get web-columns)))))
     (#:next (lambda ((timeout int))
               (begin
                 (web-poll!)
                 (cond ((pair? (get web-inputs)) (begin (set web-unanswered #f) (take-input!)))
                       ((<= timeout 0) (the input (sum #:none #u)))
                       ;; A message that was no input, or a page just opened: `news`, so
                       ;; that the editor says it has settled again, to that page too.
                       ((get web-unanswered) (begin (set web-unanswered #f) (the input (sum #:news #u))))
                       (else
                        ;; A process's news: the relay's, taken here, or another's, the editor's to take.
                        (pselect ((process-news) p
                                  (begin (web-poll!)
                                         (set web-unanswered #f)
                                         (if (pair? (get web-inputs)) (take-input!) (the input (sum #:news #u)))))
                          ((sleep-until (i64+ (clock) (int->i64 (* timeout 1000000)))) u (the input (sum #:none #u)))))))))
     (#:paint web-paint)
     ;; Every page told, each with how many messages it has sent: a page shows
     ;; it is working from a message until this covers it, and what drives a
     ;; page (a test) waits for it with its own count, not for a quiet.
     (#:settled (lambda ()
                  (let ((ss (get web-server)))
                    (if (null? ss) #u
                        (loop go front-end-eff ((l (listof int acyclic) (get web-sockets))) unit
                          (if (null? l) #u
                              (begin (send! (car ss) (car l)
                                            (string-append "{\"t\":\"settled\",\"messages\":" (int->string (heard-of (car l))) "}"))
                                     (go (cdr l))))))))))))
