;;; json.fx: JSON read and written (RFC 8259), for what the editor sends
;;; to Claude's API and what it answers (claude.fx).
;;;
;;; A number is kept as its text, so that one read is written again as it
;;; came: nothing here does arithmetic on one. An object keeps its members
;;; in their order, duplicates too.
;;;
;;; A module file of no state: (define json-m (load-module "json.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))

(define-type json
  (sumof (#:null unit) (#:bool bool) (#:number string) (#:string string)
         (#:array (listof json acyclic))
         (#:object (listof (productof (#:key string) (#:value json)) acyclic))))
(define-type json-member (productof (#:key string) (#:value json)))
(define-type json-members (listof json-member acyclic))
(define-type jsons (listof json acyclic))
(define-type strings (listof string acyclic))

;;; ------------------------------------------------------------ making

(define* json-str (subr pure (string) json) (lambda (s) (sum #:string s)))
(define* json-int (subr pure (int) json) (lambda (n) (sum #:number (int->string n))))
(define* json-bool (subr pure (bool) json) (lambda (b) (sum #:bool b)))
(define json-null json (sum #:null #u))
(define* json-array (subr pure (jsons) json) (lambda (l) (sum #:array l)))
(define* json-object (subr pure (json-members) json) (lambda (l) (sum #:object l)))
(define* json-field (subr pure (string json) json-member) (lambda (k v) (product (#:key k) (#:value v))))

;;; ------------------------------------------------------------ looking in

"Member `key` of object `j`: the first of that name."
(define* json-ref (subr spin (json string) (sumof (#:none unit) (#:some json)))
  (lambda (j key)
    (tagcase j
      (#:object ms (loop go spin ((ms json-members ms)) (sumof (#:none unit) (#:some json))
                   (cond ((null? ms) (sum #:none #u))
                         ((string=? (extract (car ms) #:key) key) (sum #:some (extract (car ms) #:value)))
                         (else (go (cdr ms))))))
      (else y (sum #:none #u)))))

"Member `key` of `j` as a string; \"\" if it has none, or one of another kind."
(define* json-ref-string (subr spin (json string) string)
  (lambda (j key)
    (tagcase (json-ref j key)
      (#:some v (tagcase v (#:string s s) (#:number n n) (else y "")))
      (#:none u ""))))

"Member `key` of `j` as an int; `default` if it has none that reads as one."
(define* json-ref-int (subr spin (json string int) int)
  (lambda (j key default)
    (tagcase (json-ref j key)
      (#:some v (tagcase v
                (#:number n (let ((k (string-length n)))
                            (if (= k 0) default
                                (loop go spin ((i int (if (char=? (string-ref n 0) #\-) 1 0)) (acc int 0)) int
                                  (cond ((>= i k) (if (char=? (string-ref n 0) #\-) (- 0 acc) acc))
                                        ((char-numeric? (string-ref n i))
                                         (go (+ i 1) (+ (* 10 acc) (- (char->integer (string-ref n i)) 48))))
                                        (else default))))))
                (else y default)))
      (#:none u default))))

"The elements of `j`, an array; none if it is not one."
(define* json-elements (subr pure (json) jsons)
  (lambda (j) (tagcase j (#:array l l) (else y nil))))

;;; ------------------------------------------------------------ writing

(hide (define* hex4 (subr pure (int) string)
  (lambda (k)
    (let ((d (lambda ((i int)) (char->string (string-ref "0123456789abcdef" (remainder (quotient k i) 16))))))
      (string-append "\\u" (d 4096) (d 256) (d 16) (d 1))))))

"How character `c` is written inside a JSON string; \"\" if as itself."
(hide (define* escape-of (subr pure (char) string)
  (lambda (c)
    (let ((k (char->integer c)))
      (cond ((char=? c #\") "\\\"") ((char=? c #\\) "\\\\")
            ((= k 10) "\\n") ((= k 13) "\\r") ((= k 9) "\\t") ((= k 8) "\\b") ((= k 12) "\\f")
            ((< k 32) (hex4 k))
            (else ""))))))

"The pieces of `s` written as a JSON string, its quotes too, newest first,
onto `acc`: its runs of plain characters taken whole."
(hide (define* quoted-onto (subr spin (string strings) strings)
  (lambda (s acc)
    (let ((n (string-length s)))
      (loop go spin ((i int 0) (from int 0) (acc strings (cons "\"" acc))) strings
        (if (>= i n)
            (cons "\"" (if (> i from) (cons (substring s from i) acc) acc))
            (let ((e (escape-of (string-ref s i))))
              (if (string=? e "")
                  (go (+ i 1) from acc)
                  (go (+ i 1) (+ i 1) (cons e (if (> i from) (cons (substring s from i) acc) acc)))))))))))

"`s` as a JSON string, in quotes."
(define* json-quote (subr spin (string) string)
  (lambda (s) (apply string-append (the strings (reverse (quoted-onto s nil))))))

"The pieces of `j` written, newest first, onto `acc`."
(hide (define* written-onto (subr spin (json strings) strings)
  (lambda (j acc)
    (tagcase j
      (#:null u (cons "null" acc))
      (#:bool b (cons (if b "true" "false") acc))
      (#:number n (cons n acc))
      (#:string s (quoted-onto s acc))
      (#:array l (cons "]" (loop go spin ((l jsons l) (acc strings (cons "[" acc)) (first bool #t)) strings
                           (if (null? l) acc
                               (go (cdr l) (written-onto (car l) (if first acc (cons "," acc))) #f)))))
      (#:object ms (cons "}" (loop go spin ((ms json-members ms) (acc strings (cons "{" acc)) (first bool #t)) strings
                             (if (null? ms) acc
                                 (go (cdr ms)
                                     (written-onto (extract (car ms) #:value)
                                                   (cons ":" (quoted-onto (extract (car ms) #:key) (if first acc (cons "," acc)))))
                                     #f)))))))))

"`j` written as JSON, with no spaces."
(define* json-write (subr spin (json) string)
  (lambda (j) (apply string-append (the strings (reverse (written-onto j nil))))))

;;; ------------------------------------------------------------ reading

"What reading from a place gives: a value and where it ended, or why not
and where."
(define-type json-read (sumof (#:ok (productof (#:value json) (#:end int))) (#:bad (productof (#:at int) (#:why string)))))

(hide (define* bad-at (subr pure (int string) json-read)
  (lambda (i why) (sum #:bad (product (#:at i) (#:why why))))))
(hide (define* ok-at (subr pure (json int) json-read)
  (lambda (v i) (sum #:ok (product (#:value v) (#:end i))))))

"Where the whitespace from `i` in `s` ends."
(hide (define* skip-space (subr spin (string int) int)
  (lambda (s i)
    (if (and (< i (string-length s)) (char-in? (string-ref s i) " \t\n\r")) (skip-space s (+ i 1)) i))))

(hide (define* hex-value (subr pure (char) int)
  (lambda (c)
    (let ((k (char->integer c)))
      (cond ((and (>= k 48) (<= k 57)) (- k 48))
            ((and (>= k 97) (<= k 102)) (- k 87))
            ((and (>= k 65) (<= k 70)) (- k 55))
            (else -1))))))

"The four hex digits at `i` in `s` as a number; -1 if they are not."
(hide (define* hex-at (subr spin (string int) int)
  (lambda (s i)
    (if (> (+ i 4) (string-length s)) -1
        (loop go spin ((j int i) (acc int 0)) int
          (if (>= j (+ i 4)) acc
              (let ((h (hex-value (string-ref s j))))
                (if (< h 0) -1 (go (+ j 1) (+ (* 16 acc) h))))))))))

"The string whose opening quote is before `i` in `s`."
(hide (define* read-string-at (subr spin (string int) json-read)
  (lambda (s i)
    (let ((n (string-length s)))
      (loop go spin ((i int i) (from int i) (acc strings nil)) json-read
        (let ((acc2 (lambda ((to int)) (if (> to from) (cons (substring s from to) acc) acc))))
          (cond ((>= i n) (bad-at i "The string does not end"))
                ((char=? (string-ref s i) #\")
                 (ok-at (json-str (apply string-append (the strings (reverse (acc2 i))))) (+ i 1)))
                ((char=? (string-ref s i) #\\)
                 (if (>= (+ i 1) n) (bad-at i "The string does not end")
                     (let ((c (string-ref s (+ i 1))))
                       (cond ((char=? c #\u)
                              (let ((k (hex-at s (+ i 2))))
                                (cond ((< k 0) (bad-at i "A \\u without four hex digits"))
                                      ;; A high surrogate, and its low one after it.
                                      ((and (>= k 55296) (<= k 56319)
                                            (< (+ i 11) n) (char=? (string-ref s (+ i 6)) #\\) (char=? (string-ref s (+ i 7)) #\u)
                                            (let ((l (hex-at s (+ i 8)))) (and (>= l 56320) (<= l 57343))))
                                       (let ((l (hex-at s (+ i 8))))
                                         (go (+ i 12) (+ i 12)
                                             (cons (char->string (integer->char (+ 65536 (+ (* (- k 55296) 1024) (- l 56320)))))
                                                   (acc2 i)))))
                                      ;; A lone surrogate: U+FFFD.
                                      ((and (>= k 55296) (<= k 57343))
                                       (go (+ i 6) (+ i 6) (cons (char->string (integer->char 65533)) (acc2 i))))
                                      (else (go (+ i 6) (+ i 6) (cons (char->string (integer->char k)) (acc2 i)))))))
                             (else
                              (let ((e (cond ((char=? c #\n) "\n") ((char=? c #\t) "\t") ((char=? c #\r) "\r")
                                             ((char=? c #\b) (char->string (integer->char 8))) ((char=? c #\f) (char->string (integer->char 12)))
                                             ((char=? c #\") "\"") ((char=? c #\\) "\\") ((char=? c #\/) "/")
                                             (else ""))))
                                (if (string=? e "") (bad-at i "An unknown escape")
                                    (go (+ i 2) (+ i 2) (cons e (acc2 i))))))))))
                (else (go (+ i 1) from acc)))))))))

"Whether `s` has `word` at `i`."
(hide (define* word-at? (subr spin (string int string) bool)
  (lambda (s i word)
    (let ((k (string-length word)))
      (and (<= (+ i k) (string-length s)) (string=? (substring s i (+ i k)) word))))))

"The value at `i` in `s`, after any whitespace."
(define* json-read-at (subr spin (string int) json-read)
  (lambda (s i0)
    (let* ((n (string-length s))
           (i (skip-space s i0)))
      (if (>= i n) (bad-at i "A value is missing")
          (let ((c (string-ref s i)))
            (cond ((char=? c #\") (read-string-at s (+ i 1)))
                  ((char=? c #\[)
                   (let ((j (skip-space s (+ i 1))))
                     (if (and (< j n) (char=? (string-ref s j) #\])) (ok-at (json-array nil) (+ j 1))
                         (loop go spin ((j int j) (acc jsons nil)) json-read
                           (tagcase (json-read-at s j)
                             (#:bad b (sum #:bad b))
                             (#:ok r (let-fields r ((end #:end) (value #:value)) (let ((k (skip-space s end))
                                         (acc2 (cons value acc)))
                                     (cond ((>= k n) (bad-at k "The array does not end"))
                                           ((char=? (string-ref s k) #\,) (go (+ k 1) acc2))
                                           ((char=? (string-ref s k) #\]) (ok-at (json-array (the jsons (reverse acc2))) (+ k 1)))
                                           (else (bad-at k "A , or ] is expected")))))))))))
                  ((char=? c #\{)
                   (let ((j (skip-space s (+ i 1))))
                     (if (and (< j n) (char=? (string-ref s j) #\})) (ok-at (json-object nil) (+ j 1))
                         (loop go spin ((j int j) (acc json-members nil)) json-read
                           (let ((j (skip-space s j)))
                             (if (or (>= j n) (not (char=? (string-ref s j) #\"))) (bad-at j "A member's name is expected")
                                 (tagcase (read-string-at s (+ j 1))
                                   (#:bad b (sum #:bad b))
                                   (#:ok kr
                                     (let-fields kr ((kr-end #:end) (kr-value #:value)) (let ((k (skip-space s kr-end))
                                           (key (tagcase kr-value (#:string t t) (else y ""))))
                                       (if (or (>= k n) (not (char=? (string-ref s k) #\:))) (bad-at k "A : is expected")
                                           (tagcase (json-read-at s (+ k 1))
                                             (#:bad b (sum #:bad b))
                                             (#:ok r (let-fields r ((end #:end) (value #:value)) (let ((m (skip-space s end))
                                                         (acc2 (cons (json-field key value) acc)))
                                                     (cond ((>= m n) (bad-at m "The object does not end"))
                                                           ((char=? (string-ref s m) #\,) (go (+ m 1) acc2))
                                                           ((char=? (string-ref s m) #\}) (ok-at (json-object (the json-members (reverse acc2))) (+ m 1)))
                                                           (else (bad-at m "A , or } is expected"))))))))))))))))))
                  ((word-at? s i "true") (ok-at (json-bool #t) (+ i 4)))
                  ((word-at? s i "false") (ok-at (json-bool #f) (+ i 5)))
                  ((word-at? s i "null") (ok-at json-null (+ i 4)))
                  ((or (char-numeric? c) (char=? c #\-))
                   (let ((e (loop go spin ((j int i)) int
                              (if (and (< j n) (char-in? (string-ref s j) "0123456789+-.eE")) (go (+ j 1)) j))))
                     (ok-at (sum #:number (substring s i e)) e)))
                  (else (bad-at i "A value is expected"))))))))

"Text `s`, all of it, read as one JSON value; or why not."
(define* json-parse (subr spin (string) (sumof (#:ok json) (#:bad string)))
  (lambda (s)
    (tagcase (json-read-at s 0)
      (#:bad b (let-fields b ((why #:why) (at #:at)) (sum #:bad (string-append why " at " (int->string at)))))
      (#:ok r (let-fields r ((end #:end) (value #:value)) (if (< (skip-space s end) (string-length s))
                (sum #:bad (string-append "Text after the value at " (int->string end)))
                (sum #:ok value)))))))
