;;; json.fx: values read, written again, and looked in.
(define j (load-module "../json.fx"))
(import j json-parse json-write json-quote json-ref json-ref-string json-ref-int json-elements
        json-str json-int json-object json-array json-field (type json))

(define* check (subr (io stdout) (string bool) unit)
  (lambda (what ok) (if ok #u (begin (write-out (string-append "FAIL " what "\n")) #u))))

"`s` read and written again."
(define* again (subr spin (string) string)
  (lambda (s) (tagcase (json-parse s) (#:ok v (json-write v)) (#:bad why (string-append "BAD " why)))))

(check "atoms" (string=? (again " [true, false, null, -12.5e3, 0] ") "[true,false,null,-12.5e3,0]"))
(check "object" (string=? (again "{\"a\": {\"b\": []}, \"c\": {}}") "{\"a\":{\"b\":[]},\"c\":{}}"))
(check "escapes" (string=? (again "\"a\\n\\t\\\"\\\\\\/b\"") "\"a\\n\\t\\\"\\\\/b\""))
(check "unicode" (string=? (again "\"\\u00e9\\ud83d\\ude00\"") (string-append "\"" (char->string (integer->char 233))
                                                                        (char->string (integer->char 128512)) "\"")))
(check "control" (string=? (json-quote (char->string (integer->char 1))) "\"\\u0001\""))
(check "bad" (tagcase (json-parse "[1,") (#:bad w #t) (#:ok v #f)))
(check "trailing" (tagcase (json-parse "1 2") (#:bad w #t) (#:ok v #f)))

(define v json (tagcase (json-parse "{\"type\":\"message\",\"usage\":{\"input_tokens\":42},\"content\":[{\"type\":\"text\",\"text\":\"hi\"}]}")
                 (#:ok v v) (#:bad w (json-str w))))
(check "ref-string" (string=? (json-ref-string v "type") "message"))
(check "ref-int" (= (tagcase (json-ref v "usage") (#:some u (json-ref-int u "input_tokens" -1)) (#:none u -1)) 42))
(check "elements" (= (length (tagcase (json-ref v "content") (#:some c (json-elements c)) (#:none u nil))) 1))
(check "made" (string=? (json-write (json-object (list (json-field "n" (json-int 3)) (json-field "s" (json-str "x\"y")))))
                        "{\"n\":3,\"s\":\"x\\\"y\"}"))
