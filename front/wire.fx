;;; wire.fx: front's encodings -- bytes as hexadecimal (the relay's lines),
;;; SHA-1 and base64 (a WebSocket's handshake), and a string as JSON.
;;;
;;; Bytes are a string whose characters are each below 256: a byte string.
;;; What crosses to a browser is kept to ASCII: `json-string` writes every
;;; other character as `\uXXXX`, so a byte string of JSON is the text it
;;; says, in any encoding.
;;;
;;; A module file of no state: (define wire (load-module "front/wire.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings reverse-list->string))

(hide (define-type chars (listof char acyclic)))
(hide (define hex-chars string "0123456789abcdef"))

"Byte string `s` as hexadecimal, two digits a byte."
(define hex-encode (subr pure (string) string)
  (lambda (s)
    (let ((n (string-length s)))
      (reverse-list->string
       (loop go pure ((i int 0) (acc chars nil)) chars
         (if (>= i n) acc
             (let ((b (bitwise-and (char->integer (string-ref s i)) 255)))
               (go (+ i 1) (cons (string-ref hex-chars (bitwise-and b 15))
                                 (cons (string-ref hex-chars (arithmetic-shift b -4)) acc))))))))))

"A hexadecimal digit's value; -1 if `c` is none."
(hide (define hex-digit (subr pure (char) int)
  (lambda (c)
    (let ((k (char->integer c)))
      (cond ((and (>= k 48) (<= k 57)) (- k 48))
            ((and (>= k 97) (<= k 102)) (- k 87))
            ((and (>= k 65) (<= k 70)) (- k 55))
            (else -1))))))

"The byte string hexadecimal `h` says; \"\" if it is not hexadecimal of
whole bytes."
(define hex-decode (subr pure (string) string)
  (lambda (h)
    (let ((n (string-length h)))
      (if (= (remainder n 2) 1) ""
          (reverse-list->string
           (loop go pure ((i int 0) (acc chars nil)) chars
             (if (>= i n) acc
                 (let ((a (hex-digit (string-ref h i))) (b (hex-digit (string-ref h (+ i 1)))))
                   (if (or (< a 0) (< b 0)) nil
                       (go (+ i 2) (cons (integer->char (+ (* a 16) b)) acc)))))))))))

;;; ------------------------------------------------------------ SHA-1

(hide (define-type words (listof u32 acyclic)))
(hide (define rotl (subr pure (u32 int) u32)
  (lambda (x k) (u32-or (u32-shl x k) (u32-shr x (- 32 k))))))
(hide (define word-at (subr pure (words int) u32)
  (lambda (l i) (if (= i 0) (car l) (word-at (cdr l) (- i 1))))))
(hide (define byte-char (subr pure (int) char) (lambda (b) (integer->char (bitwise-and b 255)))))

"`n` as `count` bytes, the most significant first, onto `acc` (last first)."
(hide (define push-be (subr pure (int int chars) chars)
  (lambda (n count acc)
    (loop go pure ((k int (- count 1)) (acc chars acc)) chars
      (if (< k 0) acc
          (go (- k 1) (cons (byte-char (arithmetic-shift n (- 0 (* 8 k)))) acc)))))))

"The SHA-1 of byte string `s`: 20 bytes."
(define sha1 (subr pure (string) string)
  (lambda (s)
    (let* ((n (string-length s))
           ;; The message, a 1 bit, zeros to 56 mod 64, and its length in bits as 8 bytes.
           (zeros (remainder (- 119 (remainder n 64)) 64))
           (padded (string-append
                    s
                    (reverse-list->string
                     (push-be (* n 8) 8
                              (loop go pure ((k int zeros) (acc chars (list (integer->char 128)))) chars
                                (if (<= k 0) acc (go (- k 1) (cons (integer->char 0) acc))))))))
           (blocks (quotient (string-length padded) 64))
           (word (lambda ((at int))
                   (int->u32 (+ (* 16777216 (char->integer (string-ref padded at)))
                                (+ (* 65536 (char->integer (string-ref padded (+ at 1))))
                                   (+ (* 256 (char->integer (string-ref padded (+ at 2))))
                                      (char->integer (string-ref padded (+ at 3)))))))))
           (state
            (loop block pure ((b int 0) (h0 u32 (int->u32 1732584193)) (h1 u32 (int->u32 4023233417)) (h2 u32 (int->u32 2562383102))
                              (h3 u32 (int->u32 271733878)) (h4 u32 (int->u32 3285377520))) words
              (if (>= b blocks) (list h0 h1 h2 h3 h4)
                  ;; `recent`: the last 16 words of the schedule, the newest first.
                  (loop round pure ((t int 0) (recent words nil) (a u32 h0) (bb u32 h1) (c u32 h2) (d u32 h3) (e u32 h4)) words
                    (if (>= t 80)
                        (block (+ b 1) (u32+ h0 a) (u32+ h1 bb) (u32+ h2 c) (u32+ h3 d) (u32+ h4 e))
                        (let* ((w (if (< t 16) (word (+ (* b 64) (* t 4)))
                                      (rotl (u32-xor (u32-xor (word-at recent 2) (word-at recent 7))
                                                     (u32-xor (word-at recent 13) (word-at recent 15)))
                                            1)))
                               (f (cond ((< t 20) (u32-or (u32-and bb c) (u32-and (u32-not bb) d)))
                                        ((< t 40) (u32-xor bb (u32-xor c d)))
                                        ((< t 60) (u32-or (u32-or (u32-and bb c) (u32-and bb d)) (u32-and c d)))
                                        (else (u32-xor bb (u32-xor c d)))))
                               (k (int->u32 (cond ((< t 20) 1518500249) ((< t 40) 1859775393) ((< t 60) 2400959708) (else 3395469782))))
                               (temp (u32+ (u32+ (rotl a 5) f) (u32+ (u32+ e k) w))))
                          (round (+ t 1)
                                 (cons w (if (< t 16) recent
                                             (loop keep pure ((l words recent) (left int 15)) words
                                               (if (or (<= left 0) (null? l)) nil (cons (car l) (keep (cdr l) (- left 1)))))))
                                 temp a (rotl bb 30) c d))))))))
      (reverse-list->string
       (loop go pure ((ws words state) (acc chars nil)) chars
         (if (null? ws) acc (go (cdr ws) (push-be (u32->int (car ws)) 4 acc))))))))

;;; ------------------------------------------------------------ base64

(hide (define base64-chars string "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))

"Byte string `s` in base64, padded with `=`."
(define base64 (subr pure (string) string)
  (lambda (s)
    (let ((n (string-length s))
          (byte (lambda ((i int)) (char->integer (string-ref s i))))
          (digit (lambda ((v int)) (string-ref base64-chars (bitwise-and v 63)))))
      (reverse-list->string
       (loop go pure ((i int 0) (acc chars nil)) chars
         (cond ((>= i n) acc)
               ((= (- n i) 1)
                (let ((v (* (byte i) 65536)))
                  (cons #\= (cons #\= (cons (digit (arithmetic-shift v -12)) (cons (digit (arithmetic-shift v -18)) acc))))))
               ((= (- n i) 2)
                (let ((v (+ (* (byte i) 65536) (* (byte (+ i 1)) 256))))
                  (cons #\= (cons (digit (arithmetic-shift v -6)) (cons (digit (arithmetic-shift v -12)) (cons (digit (arithmetic-shift v -18)) acc))))))
               (else
                (let ((v (+ (* (byte i) 65536) (+ (* (byte (+ i 1)) 256) (byte (+ i 2))))))
                  (go (+ i 3)
                      (cons (digit v) (cons (digit (arithmetic-shift v -6)) (cons (digit (arithmetic-shift v -12)) (cons (digit (arithmetic-shift v -18)) acc)))))))))))))

;;; ------------------------------------------------------------ JSON

"`\\uXXXX` of `k` (below 65536), onto `acc` (last first)."
(hide (define push-u (subr pure (int chars) chars)
  (lambda (k acc)
    (cons (string-ref hex-chars (bitwise-and k 15))
          (cons (string-ref hex-chars (bitwise-and (arithmetic-shift k -4) 15))
                (cons (string-ref hex-chars (bitwise-and (arithmetic-shift k -8) 15))
                      (cons (string-ref hex-chars (bitwise-and (arithmetic-shift k -12) 15))
                            (cons #\u (cons #\\ acc)))))))))

"String `s` as a JSON string, in ASCII: its quotes, `\\` and control
characters escaped, and every character past `~` as `\\uXXXX` (a pair of
them past U+FFFF)."
(define json-string (subr pure (string) string)
  (lambda (s)
    (let ((n (string-length s)))
      (reverse-list->string
       (cons #\"
             (loop go pure ((i int 0) (acc chars (list #\"))) chars
               (if (>= i n) acc
                   (let* ((c (string-ref s i)) (k (char->integer c)))
                     (go (+ i 1)
                         (cond ((= k 34) (cons #\" (cons #\\ acc)))
                               ((= k 92) (cons #\\ (cons #\\ acc)))
                               ((= k 10) (cons #\n (cons #\\ acc)))
                               ((or (< k 32) (and (> k 126) (< k 65536))) (push-u k acc))
                               ((>= k 65536)
                                (let ((v (- k 65536)))
                                  (push-u (+ 56320 (bitwise-and v 1023)) (push-u (+ 55296 (arithmetic-shift v -10)) acc))))
                               (else (cons c acc))))))))))))

;;; ------------------------------------------------------------ text from a browser

"`s` with each `%XX` the byte it says: what JavaScript's
`encodeURIComponent` made, back as a byte string (of UTF-8)."
(define percent-decode (subr spin (string) string)
  (lambda (s)
    (let ((n (string-length s)))
      (reverse-list->string
       (loop go spin ((i int 0) (acc chars nil)) chars
         (cond ((>= i n) acc)
               ((and (char=? (string-ref s i) #\%) (< (+ i 2) n)
                     (>= (hex-digit (string-ref s (+ i 1))) 0) (>= (hex-digit (string-ref s (+ i 2))) 0))
                (go (+ i 3) (cons (integer->char (+ (* 16 (hex-digit (string-ref s (+ i 1)))) (hex-digit (string-ref s (+ i 2))))) acc)))
               (else (go (+ i 1) (cons (string-ref s i) acc)))))))))

"The text byte string `s` is in UTF-8; a byte that begins no character, or
a character cut short, is U+FFFD."
(define utf8-decode (subr spin (string) string)
  (lambda (s)
    (let ((n (string-length s))
          (byte (lambda ((i int)) (char->integer (string-ref s i)))))
      (reverse-list->string
       (loop go spin ((i int 0) (acc chars nil)) chars
         (if (>= i n) acc
             (let* ((b (byte i))
                    (count (cond ((< b 128) 0) ((and (>= b 194) (< b 224)) 1) ((and (>= b 224) (< b 240)) 2) ((and (>= b 240) (< b 245)) 3) (else -1)))
                    (ok (and (>= count 0) (<= (+ i count) (- n 1))
                             (loop each pure ((k int 1)) bool
                               (or (> k count) (and (= (bitwise-and (byte (+ i k)) 192) 128) (each (+ k 1)))))))
                    (cp (if (not ok) 65533
                            (loop each pure ((k int 1) (v int (cond ((= count 0) b) ((= count 1) (bitwise-and b 31)) ((= count 2) (bitwise-and b 15)) (else (bitwise-and b 7))))) int
                              (if (> k count) v (each (+ k 1) (+ (* v 64) (bitwise-and (byte (+ i k)) 63)))))))
                    (cp (if (or (> cp 1114111) (and (>= cp 55296) (< cp 57344))) 65533 cp)))
               (go (+ i (if ok (+ count 1) 1)) (cons (integer->char cp) acc)))))))))

"String `s` as a byte string of its UTF-8."
(define utf8-bytes (subr pure (string) string)
  (lambda (s)
    (let ((n (string-length s))
          (c (lambda ((k int)) (integer->char (bitwise-and k 255)))))
      (reverse-list->string
       (loop go pure ((i int 0) (acc chars nil)) chars
         (if (>= i n) acc
             (let ((k (char->integer (string-ref s i))))
               (go (+ i 1)
                   (cond ((< k 128) (cons (c k) acc))
                         ((< k 2048) (cons (c (+ 128 (bitwise-and k 63))) (cons (c (+ 192 (arithmetic-shift k -6))) acc)))
                         ((< k 65536) (cons (c (+ 128 (bitwise-and k 63)))
                                            (cons (c (+ 128 (bitwise-and (arithmetic-shift k -6) 63)))
                                                  (cons (c (+ 224 (arithmetic-shift k -12))) acc))))
                         (else (cons (c (+ 128 (bitwise-and k 63)))
                                     (cons (c (+ 128 (bitwise-and (arithmetic-shift k -6) 63)))
                                           (cons (c (+ 128 (bitwise-and (arithmetic-shift k -12) 63)))
                                                 (cons (c (+ 240 (arithmetic-shift k -18))) acc))))))))))))))
