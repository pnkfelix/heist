;;; literals.fx: tagged literals, `#Ltag"text"`: the one rule by which a
;;; text can hold a value of a kind its language's syntax has no form for
;;; (an image, `#Limg"…"`; an SVG image, `#Lsvg"…"`; docs/front.md).
;;;
;;;   #L      the marker: what follows is a tagged literal. `#l` too (a
;;;           reader that folds case reads them alike)
;;;   tag     letters, digits and `-`, at least one: what kind of value
;;;   "text"  a string, written as a string is: `\"` a quote, `\\` a
;;;           backslash, `\n`, `\t`, `\r`, `\xHH;`. What it means is the
;;;           tag's to say
;;;
;;; The marker is there because `#` and a letter already mean things:
;;; `#f"x"` is false and then a string. After `#L` every name is a tag's.
;;; Nothing here knows any tag: a reader can read a literal, and write it
;;; back as it was, without knowing what it is.
;;;
;;; A module file of no state: (define literals (load-module "kit/literals.fx")).

(hide (define kit-macros (load-module "macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "strings.fx"))
      (import kit-strings reverse-list->string))

(hide (define-type chars (listof char acyclic)))

"Where the string that opens at `i` of `s` (the character after its
quote) closes: its closing quote's place, a `\\` taking the character
after it; -1 if it does not close."
(define string-close (subr spin (string int) int)
  (lambda (s i)
    (let ((n (string-length s)))
      (loop go spin ((i int i)) int
        (cond ((>= i n) -1)
              ((char=? (string-ref s i) #\") i)
              ((char=? (string-ref s i) #\\) (go (+ i 2)))
              (else (go (+ i 1))))))))

"Whether `c` may be in a tag: a letter, a digit or `-`."
(hide (define tag-char? (subr pure (char) bool)
  (lambda (c)
    (let ((k (char->integer c)))
      (or (and (>= k 97) (<= k 122)) (and (>= k 65) (<= k 90)) (and (>= k 48) (<= k 57)) (= k 45))))))

"A tagged literal in a text: where it starts (its `#`) and ends (after its
closing quote), its tag, and where its text is (between its quotes)."
(define-type literal-span
  (productof (#:start int) (#:end int) (#:tag string) (#:text-start int) (#:text-end int)))

"The tagged literal that starts at `i` of `s`, whole: none or one."
(define literal-at (subr spin (string int) (listof literal-span acyclic))
  (lambda (s i)
    (let ((n (string-length s)))
      (if (or (< i 0) (>= (+ i 3) n) (not (char=? (string-ref s i) #\#))
              (not (or (char=? (string-ref s (+ i 1)) #\L) (char=? (string-ref s (+ i 1)) #\l))))
          nil
          (let ((q (loop go pure ((j int (+ i 2))) int
                     (if (and (< j n) (tag-char? (string-ref s j))) (go (+ j 1)) j))))
            (if (or (= q (+ i 2)) (>= q n) (not (char=? (string-ref s q) #\"))) nil
                (let ((close (string-close s (+ q 1))))
                  (if (< close 0) nil
                      (list (product (#:start i) (#:end (+ close 1)) (#:tag (substring s (+ i 2) q))
                                     (#:text-start (+ q 1)) (#:text-end close)))))))))))

"The first tagged literal of `s` that starts at or after `i`: none or one."
(define find-literal (subr spin (string int) (listof literal-span acyclic))
  (lambda (s i)
    (loop go spin ((i int i)) (listof literal-span acyclic)
      (let ((at (string-search s "#" i)))
        (if (< at 0) nil
            (let ((l (literal-at s at)))
              (if (pair? l) l (go (+ at 1)))))))))

"The tagged literals of `s`, in order: those whole in it, none inside
another's text."
(define literals-in (subr spin (string) (listof literal-span acyclic))
  (lambda (s)
    (loop go spin ((i int 0)) (listof literal-span acyclic)
      (let ((l (find-literal s i)))
        (if (null? l) nil (cons (car l) (go (extract (car l) #:end))))))))

"A literal's text (what is between its quotes, written as a string is) as
the text it says."
(define literal-unescape (subr spin (string) string)
  (lambda (s)
    (let ((n (string-length s)))
      (reverse-list->string
       (loop go spin ((i int 0) (acc chars nil)) chars
         (cond ((>= i n) acc)
               ((and (char=? (string-ref s i) #\\) (< (+ i 1) n))
                (let ((c (string-ref s (+ i 1))))
                  (cond ((char=? c #\n) (go (+ i 2) (cons #\newline acc)))
                        ((char=? c #\t) (go (+ i 2) (cons #\tab acc)))
                        ((char=? c #\r) (go (+ i 2) (cons #\return acc)))
                        ((char=? c #\x)
                         (let ((semi (string-search s ";" (+ i 2))))
                           (if (or (< semi 0) (> (- semi i) 10)) (go (+ i 2) (cons c acc))
                               (go (+ semi 1)
                                   (cons (integer->char
                                          (loop hex pure ((j int (+ i 2)) (v int 0)) int
                                            (if (>= j semi) (if (and (>= v 0) (< v 1114112) (not (and (>= v 55296) (< v 57344)))) v 65533)
                                                (let ((k (char->integer (string-ref s j))))
                                                  (hex (+ j 1)
                                                       (+ (* v 16) (cond ((and (>= k 48) (<= k 57)) (- k 48))
                                                                         ((and (>= k 97) (<= k 102)) (- k 87))
                                                                         ((and (>= k 65) (<= k 70)) (- k 55))
                                                                         (else 0))))))))
                                         acc)))))
                        (else (go (+ i 2) (cons c acc))))))
               (else (go (+ i 1) (cons (string-ref s i) acc)))))))))

"Text `text` as the literal of tag `tag`, on one line: `#L`, the tag, and
the text with its quotes and backslashes escaped, its newlines, tabs and
returns as `\\n`, `\\t` and `\\r`."
(define literal-written (subr pure (string string) string)
  (lambda (tag text)
    (let ((n (string-length text)))
      (string-append
       "#L" tag
       (reverse-list->string
        (cons #\"
              (loop go pure ((i int 0) (acc chars (list #\"))) chars
                (if (>= i n) acc
                    (let ((c (string-ref text i)))
                      (go (+ i 1)
                          (cond ((char=? c #\") (cons #\" (cons #\\ acc)))
                                ((char=? c #\\) (cons #\\ (cons #\\ acc)))
                                ((char=? c #\newline) (cons #\n (cons #\\ acc)))
                                ((char=? c #\tab) (cons #\t (cons #\\ acc)))
                                ((char=? c #\return) (cons #\r (cons #\\ acc)))
                                (else (cons c acc)))))))))))))
