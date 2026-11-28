;;; front/wire.fx: each encoding's answers, against known ones.

(define wire (load-module "../wire.fx"))
(import wire hex-encode hex-decode sha1 base64 json-string percent-decode utf8-decode utf8-bytes)

(define* check (subr spin () unit)
  (lambda ()
    (begin
      (assert (string=? (hex-encode "") ""))
      (assert (string=? (hex-encode "Hi\n") "48690a"))
      (assert (string=? (hex-encode (list->string (list (integer->char 255) (integer->char 0)))) "ff00"))
      (assert (string=? (hex-decode "48690A") "Hi\n"))
      (assert (string=? (hex-decode "486") ""))
      (assert (string=? (hex-decode "4g") ""))
      (assert (= (char->integer (string-ref (hex-decode "ff") 0)) 255))
      ;; FIPS 180's examples, and lengths around a block's padding.
      (assert (string=? (hex-encode (sha1 "abc")) "a9993e364706816aba3e25717850c26c9cd0d89d"))
      (assert (string=? (hex-encode (sha1 "")) "da39a3ee5e6b4b0d3255bfef95601890afd80709"))
      (assert (string=? (hex-encode (sha1 "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))
                        "84983e441c3bd26ebaae4aa1f95129e5e54670f1"))
      (assert (string=? (hex-encode (sha1 "0123456789012345678901234567890123456789012345678901234"))
                        "9f3a4ce7f66b1b74c34da2c5d732c39f81e0f8df"))
      (assert (string=? (hex-encode (sha1 "0123456789012345678901234567890123456789012345678901234567890123"))
                        "cf0800f7644ace3cb4c3fa33388d3ba0ea3c8b6e"))
      ;; RFC 4648's.
      (assert (string=? (base64 "") ""))
      (assert (string=? (base64 "f") "Zg=="))
      (assert (string=? (base64 "fo") "Zm8="))
      (assert (string=? (base64 "foo") "Zm9v"))
      (assert (string=? (base64 "foobar") "Zm9vYmFy"))
      ;; RFC 6455's handshake: the key and its answer.
      (assert (string=? (base64 (sha1 "dGhlIHNhbXBsZSBub25jZQ==258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))
                        "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="))
      (assert (string=? (json-string "a\"b\\c\nd") "\"a\\\"b\\\\c\\nd\""))
      (assert (string=? (json-string (list->string (list #\a (integer->char 955) (integer->char 9)))) "\"a\\u03bb\\u0009\""))
      (assert (string=? (json-string (list->string (list (integer->char 128512)))) "\"\\ud83d\\ude00\""))
      ;; encodeURIComponent("a b\u03bb%") is "a%20b%CE%BB%25".
      (assert (string=? (hex-encode (percent-decode "a%20b%CE%BB%25")) "612062cebb25"))
      (assert (string=? (percent-decode "50%") "50%"))
      (assert (string=? (percent-decode "%4") "%4"))
      (assert (string=? (utf8-decode (percent-decode "a%CE%BB%F0%9F%98%80!")) (list->string (list #\a (integer->char 955) (integer->char 128512) #\!))))
      (assert (string=? (hex-encode (utf8-bytes (list->string (list #\a (integer->char 955) (integer->char 8364) (integer->char 128512))))) "61cebbe282acf09f9880"))
      (assert (string=? (utf8-decode (percent-decode "a%CEb%FF")) (list->string (list #\a (integer->char 65533) #\b (integer->char 65533))))))))

(check)
(write-out "wire: ok\n")
