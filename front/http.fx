;;; http.fx: HTTP/1.1 requests and responses, and WebSocket frames (RFC
;;; 9112, RFC 6455), as values: what a connection has sent so far goes in,
;;; and a request or a frame comes out with what is left over; what to send
;;; comes out as a byte string. Nothing here reads or writes: server.fx
;;; does, through the relay.
;;;
;;; Bytes are byte strings (wire.fx). A request's parts are kept as sent,
;;; but its headers' names, which are lower-cased.
;;;
;;; Not here: chunked request bodies, `Expect: 100-continue`, compression,
;;; WebSocket extensions and subprotocols, TLS.
;;;
;;; A module file of no state: (define http (load-module "front/http.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings reverse-list->string string-prefix?))
(hide (define kit-numbers (load-module "../kit/numbers.fx"))
      (import kit-numbers string->integer))
(hide (define wire (load-module "wire.fx"))
      (import wire sha1 base64))

(hide (define-type chars (listof char acyclic)))

(define-type header (productof (#:name string) (#:value string)))
(define-type headers (listof header acyclic))
"A request: `target` as sent (`/a?b=c`), `path` and `query` its two parts
(`/a` and `b=c`)."
(define-type request
  (productof (#:method string) (#:target string) (#:path string) (#:query string) (#:headers headers) (#:body string)))

"`s` without the spaces and tabs at its ends."
(hide (define trim (subr pure (string) string)
  (lambda (s)
    (let* ((n (string-length s))
           (blank? (lambda ((i int)) (let ((c (string-ref s i))) (or (char=? c #\space) (char=? c #\tab)))))
           (a (loop go pure ((i int 0)) int (if (and (< i n) (blank? i)) (go (+ i 1)) i)))
           (b (loop go pure ((i int n)) int (if (and (> i a) (blank? (- i 1))) (go (- i 1)) i))))
      (substring s a b)))))

"The value of header `name` (lower case) of `r`; \"\" if it has none."
(define header-of (subr pure (request string) string)
  (lambda (r name)
    (loop go pure ((hs headers (extract r #:headers))) string
      (cond ((null? hs) "")
            ((string=? (extract (car hs) #:name) name) (extract (car hs) #:value))
            (else (go (cdr hs)))))))

"The value of `key` in query `q` (`a=1&b=2`), as sent (not unescaped); \"\"
if it is not there."
(define query-value (subr spin (string string) string)
  (lambda (q key)
    (let ((n (string-length q)) (want (string-append key "=")))
      (loop go spin ((i int 0)) string
        (if (>= i n) ""
            (let* ((amp (string-search q "&" i))
                   (end (if (< amp 0) n amp))
                   (part (substring q i end)))
              (if (string-prefix? want part)
                  (substring part (string-length want) (string-length part))
                  (go (+ end 1)))))))))

(define-type parsed-request
  (sumof (#:more unit) (#:bad string) (#:request (productof (#:request request) (#:rest string)))))

"The request at the start of `buffer`, what a connection has sent: `more`
if it is not all there yet, `bad` and why if it is no request; else the
request, and what follows it."
(define parse-request (subr spin (string) parsed-request)
  (lambda (buffer)
    (let ((end (string-search buffer "\r\n\r\n" 0)))
      (cond ((and (< end 0) (> (string-length buffer) 65536)) (sum #:bad "headers too long"))
            ((< end 0) (sum #:more #u))
            (else
             (let* ((head (substring buffer 0 end))
                    (eol (string-search head "\r\n" 0))
                    (line (if (< eol 0) head (substring head 0 eol)))
                    (sp1 (string-search line " " 0))
                    (sp2 (if (< sp1 0) -1 (string-search line " " (+ sp1 1)))))
               (if (or (< sp1 0) (< sp2 0)) (sum #:bad "no request line")
                   (let* ((method (substring line 0 sp1))
                          (target (substring line (+ sp1 1) sp2))
                          (q (string-search target "?" 0))
                          (hs (loop go spin ((i int (if (< eol 0) (string-length head) (+ eol 2))) (acc headers nil)) headers
                                (if (>= i (string-length head)) acc
                                    (let* ((e (string-search head "\r\n" i))
                                           (e (if (< e 0) (string-length head) e))
                                           (l (substring head i e))
                                           (colon (string-search l ":" 0)))
                                      (go (+ e 2)
                                          (if (< colon 0) acc
                                              (cons (product (#:name (string-downcase (trim (substring l 0 colon))))
                                                             (#:value (trim (substring l (+ colon 1) (string-length l)))))
                                                    acc)))))))
                          (r0 (product (#:method method) (#:target target)
                                       (#:path (if (< q 0) target (substring target 0 q)))
                                       (#:query (if (< q 0) "" (substring target (+ q 1) (string-length target))))
                                       (#:headers hs) (#:body "")))
                          (cl (header-of r0 "content-length"))
                          (len (if (string=? cl "") 0 (let ((v (string->integer cl 10))) (typecase v (int k k) (else z -1)))))
                          (start (+ end 4)))
                     (cond ((or (< len 0) (> len 16777216)) (sum #:bad "bad content-length"))
                           ((< (- (string-length buffer) start) len) (sum #:more #u))
                           (else
                            (sum #:request
                                 (product (#:request (product (#:method method) (#:target target) (#:path (extract r0 #:path))
                                                              (#:query (extract r0 #:query)) (#:headers hs)
                                                              (#:body (substring buffer start (+ start len)))))
                                          (#:rest (substring buffer (+ start len) (string-length buffer)))))))))))))))

"What a status code is called."
(hide (define status-text (subr pure (int) string)
  (lambda (code)
    (case code
      ((200) "OK") ((204) "No Content") ((400) "Bad Request") ((403) "Forbidden") ((404) "Not Found")
      ((405) "Method Not Allowed") ((426) "Upgrade Required") ((500) "Internal Server Error")
      (else "Status")))))

"A response: its status, the type of its body, and the body (a byte
string). Never cached."
(define response (subr pure (int string string) string)
  (lambda (code content-type body)
    (string-append "HTTP/1.1 " (int->string code) " " (status-text code) "\r\n"
                   "Content-Type: " content-type "\r\n"
                   "Content-Length: " (int->string (string-length body)) "\r\n"
                   "Cache-Control: no-store\r\n"
                   "\r\n"
                   body)))

;;; ------------------------------------------------------------ WebSocket

"Whether `r` asks to become a WebSocket."
(define upgrade? (subr pure (request) bool)
  (lambda (r)
    (and (string=? (string-downcase (header-of r "upgrade")) "websocket")
         (not (string=? (header-of r "sec-websocket-key") "")))))

"The response that makes `r`'s connection a WebSocket."
(define upgrade-response (subr pure (request) string)
  (lambda (r)
    (string-append "HTTP/1.1 101 Switching Protocols\r\n"
                   "Upgrade: websocket\r\n"
                   "Connection: Upgrade\r\n"
                   "Sec-WebSocket-Accept: "
                   (base64 (sha1 (string-append (header-of r "sec-websocket-key") "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")))
                   "\r\n\r\n")))

"A frame's kinds (its opcode)."
(define op-continuation int 0)
(define op-text int 1)
(define op-binary int 2)
(define op-close int 8)
(define op-ping int 9)
(define op-pong int 10)

(define-type parsed-frame
  (sumof (#:more unit) (#:bad string)
         (#:frame (productof (#:fin bool) (#:opcode int) (#:payload string) (#:rest string)))))

"The frame at the start of `buffer`, what a WebSocket's client has sent
(masked, as a client's must be): `more` if it is not all there yet."
(define parse-frame (subr pure (string) parsed-frame)
  (lambda (buffer)
    (let ((n (string-length buffer))
          (byte (lambda ((i int)) (char->integer (string-ref buffer i)))))
      (if (< n 2) (sum #:more #u)
          (let* ((b0 (byte 0)) (b1 (byte 1))
                 (masked (>= b1 128))
                 (len7 (bitwise-and b1 127))
                 (ext (cond ((= len7 126) 2) ((= len7 127) 8) (else 0))))
            (cond ((not masked) (sum #:bad "a client's frame not masked"))
                  ((< n (+ 2 ext)) (sum #:more #u))
                  (else
                   (let* ((len (if (= ext 0) len7
                                   (loop go pure ((i int 0) (v int 0)) int
                                     (if (>= i ext) v (go (+ i 1) (+ (* v 256) (byte (+ 2 i))))))))
                          (at (+ (+ 2 ext) 4)))
                     (cond ((> len 16777216) (sum #:bad "frame too long"))
                           ((< n (+ at len)) (sum #:more #u))
                           (else
                            (let ((m (+ 2 ext)))
                              (sum #:frame
                                   (product (#:fin (>= b0 128))
                                            (#:opcode (bitwise-and b0 15))
                                            (#:payload
                                             (reverse-list->string
                                              (loop go pure ((i int 0) (acc chars nil)) chars
                                                (if (>= i len) acc
                                                    (go (+ i 1)
                                                        (cons (integer->char (bitwise-xor (byte (+ at i)) (byte (+ m (remainder i 4))))) acc))))))
                                            (#:rest (substring buffer (+ at len) n)))))))))))))))

"A frame to send a client (not masked, as a server's must not be): whole
(`fin`), of kind `opcode`, with `payload`."
(define frame (subr pure (int string) string)
  (lambda (opcode payload)
    (let* ((n (string-length payload))
           (c (lambda ((k int)) (integer->char (bitwise-and k 255))))
           (head (cond ((< n 126) (list (c (+ 128 opcode)) (c n)))
                       ((< n 65536) (list (c (+ 128 opcode)) (c 126) (c (arithmetic-shift n -8)) (c n)))
                       (else (list (c (+ 128 opcode)) (c 127) (c 0) (c 0) (c 0) (c 0)
                                   (c (arithmetic-shift n -24)) (c (arithmetic-shift n -16)) (c (arithmetic-shift n -8)) (c n))))))
      (string-append (list->string head) payload))))
