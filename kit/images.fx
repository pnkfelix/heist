;;; images.fx: kit's procedures on images as bytes -- base64, both ways,
;;; and an image's width and height read from its file's first bytes (PNG,
;;; JPEG, GIF, BMP, WebP) or, of an SVG, from its first tag. Nothing here
;;; decodes a picture.
;;;
;;; Bytes are a byte string: a string whose characters are each below 256.
;;; An image is written in a text as a tagged literal (literals.fx):
;;; `#Limg"…"`, the base64 of its file; or, an SVG image, `#Lsvg"…"`, the
;;; SVG itself (docs/front.md).
;;;
;;; A module file of no state: (define images (load-module "kit/images.fx")).

(hide (define kit-macros (load-module "macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "strings.fx"))
      (import kit-strings reverse-list->string))
(hide (define kit-literals (load-module "literals.fx"))
      (import kit-literals literal-written))

(hide (define-type chars (listof char acyclic)))
(hide (define base64-chars string "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))

"Byte string `s` in base64, padded with `=`."
(define base64-encode (subr pure (string) string)
  (lambda (s)
    (let ((n (string-length s))
          (byte (lambda ((i int)) (bitwise-and (char->integer (string-ref s i)) 255)))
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

"A base64 digit's value; -1 if `c` is none (`=`, a space, anything else)."
(hide (define base64-value (subr pure (char) int)
  (lambda (c)
    (let ((k (char->integer c)))
      (cond ((and (>= k 65) (<= k 90)) (- k 65))
            ((and (>= k 97) (<= k 122)) (- k 71))
            ((and (>= k 48) (<= k 57)) (+ k 4))
            ((or (= k 43) (= k 45)) 62)       ; + and, as in an address, -
            ((or (= k 47) (= k 95)) 63)       ; / and _
            (else -1))))))

"The bytes the first `limit` characters of base64 `b` say (all of it, if
`limit` is negative): what is no base64 digit is passed over, and digits
left over that make no whole byte are dropped."
(define base64-decode-prefix (subr pure (string int) string)
  (lambda (b limit)
    (let ((n (if (or (< limit 0) (> limit (string-length b))) (string-length b) limit)))
      (reverse-list->string
       ;; `v`: the digits taken and not yet made bytes, `k` of them.
       (loop go pure ((i int 0) (v int 0) (k int 0) (acc chars nil)) chars
         (if (>= i n)
             (cond ((= k 2) (cons (integer->char (bitwise-and (arithmetic-shift v -4) 255)) acc))
                   ((= k 3) (cons (integer->char (bitwise-and (arithmetic-shift v -2) 255))
                                  (cons (integer->char (bitwise-and (arithmetic-shift v -10) 255)) acc)))
                   (else acc))
             (let ((d (base64-value (string-ref b i))))
               (cond ((< d 0) (go (+ i 1) v k acc))
                     ((= k 3)
                      (let ((w (+ (* v 64) d)))
                        (go (+ i 1) 0 0
                            (cons (integer->char (bitwise-and w 255))
                                  (cons (integer->char (bitwise-and (arithmetic-shift w -8) 255))
                                        (cons (integer->char (bitwise-and (arithmetic-shift w -16) 255)) acc))))))
                     (else (go (+ i 1) (+ (* v 64) d) (+ k 1) acc))))))))))

"The bytes base64 `b` says."
(define base64-decode (subr pure (string) string)
  (lambda (b) (base64-decode-prefix b -1)))

"Whether `b` is base64 and nothing else: its digits, then at most two `=`."
(define base64? (subr pure (string) bool)
  (lambda (b)
    (let ((n (string-length b)))
      (loop go pure ((i int 0)) bool
        (cond ((>= i n) #t)
              ((>= (base64-value (string-ref b i)) 0) (go (+ i 1)))
              ((char=? (string-ref b i) #\=)
               (or (= (+ i 1) n) (and (= (+ i 2) n) (char=? (string-ref b (+ i 1)) #\=))))
              (else #f))))))

(define-type dimensions (productof (#:width int) (#:height int)))
(hide (define unknown dimensions (product (#:width 0) (#:height 0))))

"The width and height in pixels of the image whose file begins with byte
string `s` (PNG, GIF, BMP, WebP: their first 32 bytes say; JPEG: where its
frame's header is, which may be far in); 0 and 0 if `s` does not say, or
is no such image."
(define image-dimensions (subr spin (string) dimensions)
  (lambda (s)
    (let* ((n (string-length s))
           (byte (lambda ((i int)) (if (< i n) (bitwise-and (char->integer (string-ref s i)) 255) 0)))
           (be16 (lambda ((i int)) (+ (* 256 (byte i)) (byte (+ i 1)))))
           (le16 (lambda ((i int)) (+ (byte i) (* 256 (byte (+ i 1))))))
           (be32 (lambda ((i int)) (+ (* 65536 (be16 i)) (be16 (+ i 2)))))
           (le32 (lambda ((i int)) (+ (le16 i) (* 65536 (le16 (+ i 2))))))
           (is (lambda ((at int) (text string))
                 (and (<= (+ at (string-length text)) n) (string=? (substring s at (+ at (string-length text))) text)))))
      (cond ((and (>= n 24) (= (byte 0) 137) (is 1 "PNG")) (product (#:width (be32 16)) (#:height (be32 20))))
            ((and (>= n 10) (is 0 "GIF8")) (product (#:width (le16 6)) (#:height (le16 8))))
            ((and (>= n 26) (is 0 "BM")) (product (#:width (le32 18)) (#:height (let ((h (le32 22))) (if (>= h 2147483648) (- 4294967296 h) h)))))
            ((and (>= n 30) (is 0 "RIFF") (is 8 "WEBP"))
             (cond ((is 12 "VP8X") (product (#:width (+ 1 (+ (le16 24) (* 65536 (byte 26))))) (#:height (+ 1 (+ (le16 27) (* 65536 (byte 29)))))))
                   ((is 12 "VP8 ") (product (#:width (bitwise-and (le16 26) 16383)) (#:height (bitwise-and (le16 28) 16383))))
                   ((is 12 "VP8L") (let ((v (le32 21)))
                                     (product (#:width (+ 1 (bitwise-and v 16383))) (#:height (+ 1 (bitwise-and (arithmetic-shift v -14) 16383))))))
                   (else unknown)))
            ((and (>= n 4) (= (byte 0) 255) (= (byte 1) 216))
             ;; JPEG: its segments, each FF, a kind and a length, until a frame's header (SOF0 to SOF15, but DHT, JPG and DAC).
             (loop go spin ((i int 2)) dimensions
               (cond ((>= (+ i 9) n) unknown)
                     ((not (= (byte i) 255)) unknown)
                     (else
                      (let ((kind (byte (+ i 1))))
                        (cond ((= kind 255) (go (+ i 1)))
                              ((and (>= kind 192) (<= kind 207) (not (= kind 196)) (not (= kind 200)) (not (= kind 204)))
                               (product (#:width (be16 (+ i 7))) (#:height (be16 (+ i 5)))))
                              (else (go (+ (+ i 2) (max 2 (be16 (+ i 2))))))))))))
            (else unknown)))))

"As `image-dimensions`, an SVG image's too (`svg-dimensions`)."
(define any-image-dimensions (subr spin (string) dimensions)
  (lambda (s)
    (let ((d (image-dimensions s)))
      (if (> (extract d #:width) 0) d (svg-dimensions s)))))

"The width and height of the image base64 `b` is the file of, reading no
more of it than says: 0 and 0 if it does not say."
(define base64-image-dimensions (subr spin (string) dimensions)
  (lambda (b)
    (let ((head (base64-decode-prefix b 44)))
      (if (and (>= (string-length head) 2) (= (char->integer (string-ref head 0)) 255) (= (char->integer (string-ref head 1)) 216))
          ;; JPEG: its frame's header is after what the camera wrote of itself: 4 KB of it tried, then 64 KB.
          (let ((d (image-dimensions (base64-decode-prefix b 5464))))
            (if (> (extract d #:width) 0) d (image-dimensions (base64-decode-prefix b 87384))))
          (let ((d (image-dimensions head)))
            (if (> (extract d #:width) 0) d
                ;; Not one of those: an SVG, perhaps, whose first tag says.
                (svg-dimensions (base64-decode-prefix b 5464))))))))

;;; ------------------------------------------------------------ text and bytes

"String `s` as a byte string of its UTF-8."
(define text->bytes (subr pure (string) string)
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

"The text byte string `s` is in UTF-8; a byte that begins no character, or
a character cut short, is U+FFFD."
(define bytes->text (subr spin (string) string)
  (lambda (s)
    (let ((n (string-length s))
          (byte (lambda ((i int)) (bitwise-and (char->integer (string-ref s i)) 255))))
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

;;; ------------------------------------------------------------ SVG

"Where the `<svg` element's tag starts in `s` (text, or bytes: its tags are
ASCII), looking no further than its first 4096 characters; -1 if nowhere."
(hide (define svg-start (subr pure (string) int)
  (lambda (s)
    (let ((at (string-search s "<svg" 0)))
      (if (and (>= at 0) (< at 4096)
               (< (+ at 4) (string-length s))
               (let ((c (string-ref s (+ at 4)))) (or (char=? c #\space) (char=? c #\>) (char=? c #\newline) (char=? c #\tab) (char=? c #\return))))
          at -1)))))

"Whether `s` (text or bytes) is an SVG image: an `<svg` element begins it,
after at most a declaration, comments and a doctype."
(define svg? (subr pure (string) bool) (lambda (s) (>= (svg-start s) 0)))

"The number at the start of `s` (digits, a point, more digits), rounded up
to a whole one; -1 if `s` does not begin with a digit or a point."
(hide (define leading-number (subr pure (string) int)
  (lambda (s)
    (let ((n (string-length s)))
      (loop go pure ((i int 0) (whole int 0) (any bool #f) (fraction bool #f) (more bool #f)) int
        (if (>= i n) (if any (+ whole (if more 1 0)) -1)
            (let* ((c (string-ref s i)) (k (char->integer c)))
              (cond ((and (>= k 48) (<= k 57))
                     (if fraction (go (+ i 1) whole #t #t (or more (> k 48)))
                         (go (+ i 1) (+ (* whole 10) (- k 48)) #t #f #f)))
                    ((and (char=? c #\.) (not fraction)) (go (+ i 1) whole any #t #f))
                    (else (if any (+ whole (if more 1 0)) -1)))))))))

"The value of attribute `name` in tag `tag` (its text from `<` to `>`),
between its quotes; \"\" if it has none."
(hide (define attribute (subr spin (string string) string)
  (lambda (tag name)
    (let ((n (string-length tag)))
      (loop go spin ((i int 0)) string
        (let ((at (string-search tag name i)))
          (if (< at 0) ""
              (let ((after (+ at (string-length name))))
                ;; The name whole (a space before it), then `=` and a quote.
                (if (and (> at 0) (let ((c (string-ref tag (- at 1)))) (or (char=? c #\space) (char=? c #\newline) (char=? c #\tab)))
                         (< (+ after 1) n) (char=? (string-ref tag after) #\=)
                         (let ((q (string-ref tag (+ after 1)))) (or (char=? q #\") (char=? q #\'))))
                    (let* ((q (string-ref tag (+ after 1)))
                           (end (string-search tag (list->string (list q)) (+ after 2))))
                      (if (< end 0) "" (substring tag (+ after 2) end)))
                    (go (+ at 1))))))))))))

"The width and height of the SVG image `s` (text or bytes), in pixels,
rounded up: its `width` and `height` if they are plain numbers (or in
`px`), else its `viewBox`'s, else 300 by 150, a browser's. 0 and 0 if `s`
is no SVG."
(define svg-dimensions (subr spin (string) dimensions)
  (lambda (s)
    (let ((at (svg-start s)))
      (if (< at 0) unknown
          (let* ((close (string-search s ">" at))
                 (tag (substring s at (if (< close 0) (string-length s) close)))
                 (plain (lambda ((v string))
                          ;; A number, with nothing after it or `px`.
                          (let ((k (leading-number v))
                                (n (string-length v)))
                            (if (or (< k 0) (and (> n 0) (char=? (string-ref v (- n 1)) #\%))
                                    (and (>= n 2) (let ((unit (substring v (- n 2) n)))
                                                    (or (string=? unit "em") (string=? unit "ex") (string=? unit "vw") (string=? unit "vh")))))
                                -1 k))))
                 (w (plain (attribute tag "width")))
                 (h (plain (attribute tag "height")))
                 ;; viewBox="min-x min-y width height", by spaces or commas.
                 (box (attribute tag "viewBox"))
                 (parts (loop go spin ((i int 0) (acc (listof int acyclic) nil)) (listof int acyclic)
                          (if (>= i (string-length box)) (reverse acc)
                              (let ((c (string-ref box i)))
                                (if (or (char=? c #\space) (char=? c #\,)) (go (+ i 1) acc)
                                    (let ((end (loop find pure ((j int i)) int
                                                 (if (or (>= j (string-length box)) (char=? (string-ref box j) #\space) (char=? (string-ref box j) #\,)) j (find (+ j 1))))))
                                      (go end (cons (leading-number (let ((p (substring box i end)))
                                                                      (if (and (> (string-length p) 0) (char=? (string-ref p 0) #\-)) (substring p 1 (string-length p)) p)))
                                                    acc))))))))
                 (bw (if (= (length parts) 4) (car (cdr (cdr parts))) -1))
                 (bh (if (= (length parts) 4) (car (cdr (cdr (cdr parts)))) -1)))
            (cond ((and (> w 0) (> h 0)) (product (#:width w) (#:height h)))
                  ((and (> bw 0) (> bh 0))
                   ;; One of the two given: the other by the box's shape.
                   (cond ((> w 0) (product (#:width w) (#:height (max 1 (quotient (* w bh) bw)))))
                         ((> h 0) (product (#:width (max 1 (quotient (* h bw) bh))) (#:height h)))
                         (else (product (#:width bw) (#:height bh)))))
                  (else (product (#:width (if (> w 0) w 300)) (#:height (if (> h 0) h 150))))))))))

"Whether base64 `b` is of a binary glTF file (a `.glb`: it begins `glTF`):
a 3D model, as an `#Lglb` literal has one."
(define glb? (subr pure (string) bool)
  (lambda (b) (and (>= (string-length b) 6) (string=? (substring b 0 6) "Z2xURg"))))

"The size a 3D model is shown at in a text, in pixels: 480 by 360 (it has
none of its own). 0 and 0 if base64 `b` is no `.glb`."
(define glb-dimensions (subr pure (string) dimensions)
  (lambda (b) (if (glb? b) (product (#:width 480) (#:height 360)) unknown)))

"Where the `<html` element's tag starts in `s`, looking no further than
its first 200 characters (a doctype and a comment may come before it); -1
if nowhere."
(hide (define html-start (subr pure (string) int)
  (lambda (s)
    (let ((at (string-search s "<html" 0)))
      (if (and (>= at 0) (< at 200)) at -1)))))

"Whether `s` is an HTML page: an `<html` element begins it."
(define html? (subr pure (string) bool) (lambda (s) (>= (html-start s) 0)))

"The width and height an HTML page `s` asks to be shown at, in pixels:
its `<html>` element's `data-width` and `data-height`, else 480 by 320. 0
and 0 if `s` is no HTML page."
(define html-dimensions (subr spin (string) dimensions)
  (lambda (s)
    (let ((at (html-start s)))
      (if (< at 0) unknown
          (let* ((close (string-search s ">" at))
                 (tag (substring s at (if (< close 0) (string-length s) close)))
                 (w (leading-number (attribute tag "data-width")))
                 (h (leading-number (attribute tag "data-height"))))
            (product (#:width (if (> w 0) w 480)) (#:height (if (> h 0) h 320))))))))

"HTML `text` as its literal, `#Lhtml\"…\"` (literals.fx)."
(define html-literal (subr pure (string) string)
  (lambda (text) (literal-written "html" text)))

"SVG `text` as its literal, `#Lsvg\"…\"` (literals.fx)."
(define svg-literal (subr pure (string) string)
  (lambda (text) (literal-written "svg" text)))
