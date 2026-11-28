;;; front/http.fx: requests parsed, responses and frames made.

(define http (load-module "../http.fx"))
(import http parse-request header-of query-value response upgrade? upgrade-response parse-frame frame
        op-text op-close (type request))
(define wire (load-module "../wire.fx"))
(import wire hex-decode hex-encode)

(define get string "GET /a/b?t=xyz&u=1 HTTP/1.1\r\nHost: localhost:80\r\nX-Thing:  spaced \r\n\r\nNEXT")
(define post string "POST /p HTTP/1.1\r\nContent-Length: 5\r\n\r\nhello")
(define ws string "GET /ws HTTP/1.1\r\nUpgrade: WebSocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n")

(define* check (subr spin () unit)
  (lambda ()
    (begin
      (tagcase (parse-request "GET / HT") (#:more u #u) (else x (assert #f)))
      (tagcase (parse-request "nonsense\r\n\r\n") (#:bad m #u) (else x (assert #f)))
      (tagcase (parse-request get)
        (#:request p
          (let ((r (extract p #:request)))
            (begin
              (assert (string=? (extract r #:method) "GET"))
              (assert (string=? (extract r #:target) "/a/b?t=xyz&u=1"))
              (assert (string=? (extract r #:path) "/a/b"))
              (assert (string=? (query-value (extract r #:query) "t") "xyz"))
              (assert (string=? (query-value (extract r #:query) "u") "1"))
              (assert (string=? (query-value (extract r #:query) "v") ""))
              (assert (string=? (header-of r "host") "localhost:80"))
              (assert (string=? (header-of r "x-thing") "spaced"))
              (assert (string=? (header-of r "none") ""))
              (assert (not (upgrade? r)))
              (assert (string=? (extract p #:rest) "NEXT")))))
        (else x (assert #f)))
      ;; A body is waited for, then taken.
      (tagcase (parse-request (substring post 0 (- (string-length post) 2))) (#:more u #u) (else x (assert #f)))
      (tagcase (parse-request post)
        (#:request p (assert (string=? (extract (extract p #:request) #:body) "hello")))
        (else x (assert #f)))
      (tagcase (parse-request ws)
        (#:request p
          (begin
            (assert (upgrade? (extract p #:request)))
            (assert (>= (string-search (upgrade-response (extract p #:request)) "Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n" 0) 0))))
        (else x (assert #f)))
      (assert (string=? (response 200 "text/plain" "hi")
                        "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 2\r\nCache-Control: no-store\r\n\r\nhi"))
      ;; RFC 6455, 5.7: "Hello", not masked (a server's) and masked (a client's).
      (assert (string=? (hex-encode (frame op-text "Hello")) "810548656c6c6f"))
      (tagcase (parse-frame (hex-decode "818537fa213d7f9f4d5158ff"))
        (#:frame f
          (begin (assert (extract f #:fin))
                 (assert (= (extract f #:opcode) op-text))
                 (assert (string=? (extract f #:payload) "Hello"))
                 (assert (string=? (hex-encode (extract f #:rest)) "ff"))))
        (else x (assert #f)))
      (tagcase (parse-frame (hex-decode "818537fa213d7f9f4d")) (#:more u #u) (else x (assert #f)))
      (tagcase (parse-frame (hex-decode "810548656c6c6f")) (#:bad m #u) (else x (assert #f)))
      ;; A length of two bytes: 300 bytes.
      (assert (string=? (substring (hex-encode (frame op-text (make-string 300 #\a))) 0 8) "817e012c"))
      (assert (= (string-length (frame op-text (make-string 70000 #\a))) 70010)))))

(check)
(write-out "http: ok\n")
