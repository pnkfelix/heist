;;; view.fx: a window's view of a buffer (cahoots' `(yank actor view)`
;;; and `(yank actor columns)`, c337e2a).
;;;
;;; A view is an actor of the display class: it runs only when no key
;;; waits, and is told each snapshot of its buffer with one key, so of a
;;; burst of keys it lays out only the last. It keeps the last snapshot,
;;; to lay out again when its window changes size. What it shows -- rows,
;;; a mode line, and where the cursor is -- it reports through a closure
;;; the frame gave it, so it need not know the frame.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)))
(hide (import m-lower m-base m-buffer))
(hide (import m-base tell tell-latest set-class! display spawn-actor same reply-with rope-length rope-substring rope-line-start
 rope-line-end rope-line-of rope-line-count make-row blank-row
 (type actor msg reply cmd cmds rope row rows spans image-places) (effect turn-eff)))
(hide (import m-buffer matching-paren wraps? literals-shown? set-view-maker! (type reporter text-face text-faces snapshot)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings reverse-list->string))
(hide (define kit-images (load-module "../kit/images.fx"))
      (import kit-images base64-image-dimensions svg-dimensions html-dimensions glb-dimensions))
(hide (define kit-literals (load-module "../kit/literals.fx"))
      (import kit-literals find-literal literal-unescape))

"Words added to the mode line of a buffer of a name, by a file after this
one (claude.fx: Claude's model, and what it has cost)."
(hide (define mode-notes (ref (listof (productof (#:name string) (#:note string)) acyclic) @ed) (new nil)))
(define* set-mode-note! (subr (maxeff (read @ed) (write @ed) spin) (string string) unit)
  (lambda (name note)
    (set mode-notes (cons (product (#:name name) (#:note note))
                          (loop go spin ((l (listof (productof (#:name string) (#:note string)) acyclic) (get mode-notes)))
                                (listof (productof (#:name string) (#:note string)) acyclic)
                            (cond ((null? l) nil)
                                  ((string=? (extract (car l) #:name) name) (go (cdr l)))
                                  (else (cons (car l) (go (cdr l))))))))))
(hide (define* mode-note-of (subr (maxeff (read @ed) spin) (string) string)
  (lambda (name)
    (loop go spin ((l (listof (productof (#:name string) (#:note string)) acyclic) (get mode-notes))) string
      (cond ((null? l) "")
            ((string=? (extract (car l) #:name) name) (extract (car l) #:note))
            (else (go (cdr l))))))))

"A view's report: its window, its rows, its mode line's text, and the
cursor's row and column in it."
(define-type view
  (productof (#:window int) (#:report reporter) (#:top int) (#:height int) (#:width int)
             (#:hscroll int)                        ; the first column shown
             (#:last (sumof (#:none unit) (#:some snapshot)))))

(hide (define tab-width int 8))

"Where the character at `i` of `s` shows: the columns before it, tabs
taken to the next stop."
(hide (define* column-of (subr spin (string int) int)
  (lambda (s i)
    (loop go spin ((j int 0) (col int 0)) int
      (if (>= j i)
          col
          (go (+ j 1) (if (char=? (string-ref s j) #\tab)
                          (* tab-width (+ 1 (quotient col tab-width)))
                          (+ col 1))))))))

"`s` as it shows: each tab as spaces to the next stop."
(hide (define* expand-tabs (subr spin (string) string)
  (lambda (s)
    (letrec ((go (subr spin (int int (listof char acyclic)) (listof char acyclic))
               ;; From `j`, at column `col`, the characters shown, last first.
               (lambda (j col acc)
                 (cond ((>= j (string-length s)) acc)
                       ((char=? (string-ref s j) #\tab)
                        (let ((next (* tab-width (+ 1 (quotient col tab-width)))))
                          (go (+ j 1) next (pad (- next col) acc))))
                       (else (go (+ j 1) (+ col 1) (cons (string-ref s j) acc))))))
             (pad (subr spin (int (listof char acyclic)) (listof char acyclic))
               (lambda (n acc) (if (<= n 0) acc (pad (- n 1) (cons #\space acc))))))
      (reverse-list->string (go 0 0 nil))))))

"The spans of line `text` (from `ls` to `le` in the buffer) that show the
snapshot's highlighted match."
(hide (define* highlight-spans (subr spin (snapshot int int string) spans)
  (lambda (snap ls le text)
    (let-fields snap ((highlight-start #:highlight-start) (highlight-end #:highlight-end)) (let ((hs (max highlight-start ls))
          (he (min highlight-end le)))
      (if (and (>= highlight-start 0) (< hs he))
          (list (product (#:start (column-of text (- hs ls))) (#:end (column-of text (- he ls))) (#:face 'isearch)))
          nil))))))

"The faces of `fs` (sorted by start) that reach into `from`..`to`."
(hide (define* faces-between (subr spin (text-faces int int) text-faces)
  (lambda (fs from to)
    (cond ((null? fs) nil)
          ((>= (extract (car fs) #:start) to) nil)
          ((<= (extract (car fs) #:end) from) (faces-between (cdr fs) from to))
          (else (cons (car fs) (faces-between (cdr fs) from to)))))))

(hide (define* append-faces (subr spin (text-faces text-faces) text-faces)
  (lambda (a b) (if (null? a) b (cons (car a) (append-faces (cdr a) b))))))
(hide (define* merge-by-start (subr spin (text-faces text-faces) text-faces)
  (lambda (a b)
    (cond ((null? a) b)
          ((null? b) a)
          ((<= (extract (car a) #:start) (extract (car b) #:start)) (cons (car a) (merge-by-start (cdr a) b)))
          (else (cons (car b) (merge-by-start a (cdr b))))))))

"Faces `top` laid over faces `base` (both sorted, positions in the text):
where they overlap, `top`'s win, and `base`'s are cut around them."
(hide (define* overlay-faces (subr spin (text-faces text-faces) text-faces)
  (lambda (base top)
    (letrec ((cut (subr spin (text-face text-faces) text-faces)
               ;; `f`'s pieces outside every face of `top`.
               (lambda (f top)
                 (let-fields f ((start #:start) (end #:end) (face #:face)) (cond ((null? top) (list f))
                       ((<= (extract (car top) #:end) start) (cut f (cdr top)))
                       ((>= (extract (car top) #:start) end) (list f))
                       (else
                        (append-faces
                         (if (< start (extract (car top) #:start))
                             (list (product (#:start start) (#:end (extract (car top) #:start)) (#:face face)))
                             nil)
                         (if (> end (extract (car top) #:end))
                             (cut (product (#:start (extract (car top) #:end)) (#:end end) (#:face face)) (cdr top))
                             nil)))))))
             (all (subr spin (text-faces) text-faces)
               (lambda (bs) (if (null? bs) nil (append-faces (cut (car bs) top) (all (cdr bs)))))))
      (merge-by-start (all base) top)))))

"The spans of line `text` (from `ls` to `le` in the buffer): the faces `fs`
the syntax gave, under the uses marked (M-?) and the parens matched, under
a search's match."
(hide (define* line-spans (subr spin (snapshot text-faces text-faces int int string) spans)
  (lambda (snap fs over ls le text)
    (let ((hl (highlight-spans snap ls le text)))
      (if (pair? hl)
          hl
          (loop go spin ((fs text-faces (overlay-faces (faces-between fs ls (+ le 1)) (faces-between over ls (+ le 1))))) spans
            (if (null? fs)
                nil
                (let* ((f (car fs))
                       (a (max ls (extract f #:start)))
                       (b (min le (extract f #:end))))
                  (if (< a b)
                      (cons (product (#:start (column-of text (- a ls))) (#:end (column-of text (- b ls)))
                                     (#:face (extract f #:face)))
                            (go (cdr fs)))
                      (go (cdr fs)))))))))))

"Row `w` wide of a line shown as `shown` with spans `ss`, from column `hs`."
(hide (define* scrolled-row (subr spin (int string spans int) row)
  (lambda (w shown ss hs)
    (if (= hs 0)
        (make-row w shown ss)
        (make-row w
                  (if (> (string-length shown) hs) (substring shown hs (string-length shown)) "")
                  (loop go spin ((ss spans ss)) spans
                    (cond ((null? ss) nil)
                          ((<= (extract (car ss) #:end) hs) (go (cdr ss)))
                          (else (cons (product (#:start (max 0 (- (extract (car ss) #:start) hs)))
                                               (#:end (- (extract (car ss) #:end) hs))
                                               (#:face (extract (car ss) #:face)))
                                      (go (cdr ss)))))))))))

"A wrapped line's row `j`, `w` wide: the line shown as `shown` with spans
`ss`, from column `j` times `sw` (the window's width but one), and a `\`
in the last column if the line goes on in the row below."
(hide (define* segment-row (subr spin (int string spans int int bool) row)
  (lambda (w shown ss sw j more)
    (let* ((from (* j sw))
           (n (string-length shown))
           (to (min n (+ from sw))))
      (make-row w
                (string-append (if (< from n) (substring shown from to) "") (if more "\\" ""))
                (loop go spin ((ss spans ss)) spans
                  (cond ((null? ss) nil)
                        ((or (<= (extract (car ss) #:end) from) (>= (extract (car ss) #:start) to)) (go (cdr ss)))
                        (else (cons (product (#:start (max 0 (- (extract (car ss) #:start) from)))
                                             (#:end (- (min to (extract (car ss) #:end)) from))
                                             (#:face (extract (car ss) #:face)))
                                    (go (cdr ss)))))))))))

"`v`'s rows for snapshot `snap`, scrolled to show point: the view after,
and the command that reports it."
;;; ------------------------------------------------------------ image literals
;;;
;;; An image literal in a text -- `#Limg"…"`, the base64 of an image's file,
;;; or `#Lsvg"…"`, an SVG image's text (tagged literals: kit/literals.fx)
;;; -- is shown as the image, in a buffer whose language reads them
;;; (buffer.fx's `literals-shown?`): in its line, the literal's place
;;; is as many columns as the image is wide, left blank for it, and the
;;; line is as many rows as the image is high, its text in the first. The
;;; frame is told where (the view's report), and the front end draws the
;;; image there. One to a line: a second image's literal in a line shows as
;;; text. Not in a wrapped buffer. A cell is taken to be 10 by 20 pixels, and an
;;; image higher than its window less two rows, or wider than it, is shown
;;; smaller. A literal whose base64 does not begin an image's file (its
;;; size cannot be read) is text.

"An image literal in a line: where its text starts and ends in the line,
its base64, and how many rows and columns it is shown over."
(define-type inline-image (productof (#:start int) (#:end int) (#:data string) (#:rows int) (#:columns int)))
(define-type inline-images (listof inline-image acyclic))

"The first image literal of line `text`, shown over at most `max-rows` by
`max-columns`: none or one. `#Limg\"…\"`: its base64. `#Lsvg\"…\"`: the
SVG its text says (an image's `#:data` that begins `<` is SVG text).
`#Lhtml\"…\"`: a page's text, shown as the literal policy says (buffer.fx).
`#Lglb\"…\"`: a 3D model, the base64 of its binary glTF file. A
literal of another tag, or whose text is no image, is passed over."
(define* line-image (subr spin (string int int) inline-images)
  (lambda (text max-rows max-columns)
    (loop go spin ((from int 0)) inline-images
      (let ((l (find-literal text from)))
        (if (null? l) nil
            (let* ((x (car l))
                   (tag (string-downcase (extract x #:tag)))
                   (html (string=? tag "html"))
                   (svg (or html (string=? tag "svg")))
                   (raw (substring text (extract x #:text-start) (extract x #:text-end))))
              (if (not (or svg (string=? tag "img") (string=? tag "glb"))) (go (extract x #:end))
                  (let* ((data (if svg (literal-unescape raw) raw))
                         (d (cond (html (html-dimensions data)) (svg (svg-dimensions data)) ((string=? tag "glb") (glb-dimensions data)) (else (base64-image-dimensions data))))
                         (pw (extract d #:width))
                         (ph (extract d #:height)))
                    (if (or (<= pw 0) (<= ph 0)) (go (extract x #:end))
                        (let* ((rows0 (quotient (+ ph 19) 20))
                               (columns0 (quotient (+ pw 9) 10))
                               (mr (max 1 max-rows))
                               (mc (max 1 max-columns))
                               ;; Too high: as many columns fewer. Then too wide: as many rows fewer.
                               (columns1 (if (> rows0 mr) (max 1 (quotient (* columns0 mr) rows0)) columns0))
                               (rows1 (min rows0 mr))
                               (rows2 (if (> columns1 mc) (max 1 (quotient (* rows1 mc) columns1)) rows1))
                               (columns2 (min columns1 mc)))
                          (list (product (#:start (extract x #:start)) (#:end (extract x #:end)) (#:data data)
                                         (#:rows rows2) (#:columns columns2)))))))))))))

"Where the character at `i` of line `text` shows, the line having image
`im`: the literal's characters all at its start, what follows it after
the image's columns."
(define* image-column (subr spin (string inline-image int) int)
  (lambda (text im i)
    (let ((s (extract im #:start)) (e (extract im #:end)))
      (cond ((<= i s) (column-of text i))
            ((< i e) (column-of text s))
            (else (+ (+ (column-of text s) (extract im #:columns)) (- (column-of text i) (column-of text e))))))))

"Line `text` as it shows with image `im`: the literal as blank columns."
(define* image-shown (subr spin (string inline-image) string)
  (lambda (text im)
    (string-append (expand-tabs (substring text 0 (extract im #:start)))
                   (make-string (extract im #:columns) #\space)
                   (expand-tabs (substring text (extract im #:end) (string-length text))))))

"Spans `ss` of line `text` (by the columns it shows at as plain text), as
they are with image `im`: none over the image, those after it moved."
(define* image-spans (subr spin (string inline-image spans) spans)
  (lambda (text im ss)
    (let* ((a (column-of text (extract im #:start)))
           (b (column-of text (extract im #:end)))
           (shift (- (+ a (extract im #:columns)) b)))
      (loop go spin ((ss spans ss)) spans
        (if (null? ss) nil
            (let* ((x (car ss)) (xs (extract x #:start)) (xe (extract x #:end)) (f (extract x #:face)))
              (cond ((<= xe a) (cons x (go (cdr ss))))
                    ((>= xs b) (cons (product (#:start (+ xs shift)) (#:end (+ xe shift)) (#:face f)) (go (cdr ss))))
                    (else
                     (append (if (< xs a) (list (product (#:start xs) (#:end a) (#:face f))) nil)
                             (append (if (> xe b) (list (product (#:start (+ b shift)) (#:end (+ xe shift)) (#:face f))) nil)
                                     (go (cdr ss))))))))))))

(hide (define* lay-out (subr turn-eff (view snapshot) (reply view))
  (lambda (v snap)
    (let-fields snap ((snap-text #:text) (point #:point) (annotation #:annotation) (name #:name) (marks #:marks) (modified #:modified)) (let-fields v ((report #:report) (window #:window) (height #:height) (width #:width) (v-top #:top) (hscroll #:hscroll)) (let* ((t snap-text)
           (h (max 1 height))
           (w (max 1 width))
           (pline (rope-line-of t point))
           (ann annotation)
           (wrap (wraps? name))
           ;; Wrapped: a line of n columns shows in 1 + n / sw rows.
           (sw (max 1 (- w 1)))
           ;; Line `n`'s image literal, shown (none, wrapped): the line is as many rows as it.
           (literals (literals-shown? (extract snap #:kind) name))
           (image-of (lambda ((n int))
                       (if (or wrap (not literals)) (the inline-images nil)
                           (line-image (rope-substring t (rope-line-start t n) (rope-line-end t n)) (max 1 (- h 2)) (- w 2)))))
           (rows-of (lambda ((n int))
                      (if wrap
                          (+ 1 (quotient (string-length (expand-tabs (rope-substring t (rope-line-start t n) (rope-line-end t n)))) sw))
                          (let ((im (image-of n))) (if (pair? im) (extract (car im) #:rows) 1)))))
           (rows-from (lambda ((a int) (b int))
                        (loop go spin ((n int a) (acc int 0)) int (if (>= n b) acc (go (+ n 1) (+ acc (rows-of n)))))))
           (start (rope-line-start t pline))
           (line-text (rope-substring t start (rope-line-end t pline)))
           (point-image (image-of pline))
           (true-column (if (pair? point-image)
                            (image-column line-text (car point-image) (- point start))
                            (column-of line-text (- point start))))
           ;; Point's row in its line, and its column there.
           (prow (if wrap (quotient true-column sw) 0))
           ;; Point off the window: recentered, as Emacs does -- point's row
           ;; put half the window down, at the start of a line. A picture's
           ;; line above is kept whole if the window has the room, though
           ;; that puts point lower: what a REPL has just shown stays in view.
           (top (if (or (< pline v-top) (>= (+ (rows-from v-top pline) prow) h))
                    (loop go spin ((n int pline) (above int prow)) int
                      (if (<= n 0) n
                          (let ((r (rows-of (- n 1))))
                            (if (> (+ above r) (if (and (not wrap) (> r 1)) (- h 1) (quotient h 2))) n
                                (go (- n 1) (+ above r))))))
                    v-top))
           ;; Cut, the cursor off the window sideways: scrolled to put it in the middle.
           (hs (cond (wrap 0)
                     ((and (>= true-column hscroll) (< true-column (+ hscroll (- w 1))))
                      hscroll)
                     ((< true-column (- w 1)) 0)
                     (else (- true-column (quotient w 2)))))
           (column (if wrap (remainder true-column sw) (- true-column hs)))
           (crow (min (- h 1) (+ (rows-from top pline) prow)))
           ;; Over the syntax's faces: the uses marked, and the paren next to
           ;; point with its match.
           (pm (matching-paren t point))
           (here (cond ((< pm 0) -1)
                       ((< pm point) (- point 1))
                       (else point)))
           (over (merge-by-start marks
                                 (if (< pm 0) nil
                                     (list (product (#:start (min pm here)) (#:end (+ 1 (min pm here))) (#:face 'paren))
                                           (product (#:start (max pm here)) (#:end (+ 1 (max pm here))) (#:face 'paren))))))
           (shown-from (rope-line-start t top))
           (shown-faces (faces-between (extract ann #:faces) shown-from
                                       (rope-line-end t (min (- (rope-line-count t) 1) (+ top h)))))
           (lines (loop go turn-eff ((n int top) (left int h)) rows
                    (cond ((<= left 0) nil)
                          ((>= n (rope-line-count t)) (cons (blank-row w) (go n (- left 1))))
                          (else
                           (let* ((ls (rope-line-start t n))
                                  (le (rope-line-end t n))
                                  (text (rope-substring t ls le))
                                  (shown (expand-tabs text))
                                  (ss (line-spans snap shown-faces over ls le text)))
                             (if wrap
                                 (let ((k (+ 1 (quotient (string-length shown) sw))))
                                   (loop seg turn-eff ((j int 0) (left int left)) rows
                                     (cond ((<= left 0) nil)
                                           ((>= j k) (go (+ n 1) left))
                                           (else (cons (segment-row w shown ss sw j (< (+ j 1) k)) (seg (+ j 1) (- left 1)))))))
                                 (let ((im (image-of n)))
                                   (if (null? im)
                                       (cons (scrolled-row w shown ss hs) (go (+ n 1) (- left 1)))
                                       ;; Its text in the first row, the image's place blank; blank rows under, the image's others.
                                       (cons (scrolled-row w (image-shown text (car im)) (image-spans text (car im) ss) hs)
                                             (loop under turn-eff ((k int (- (extract (car im) #:rows) 1)) (left int (- left 1))) rows
                                               (if (or (<= k 0) (<= left 0)) (go (+ n 1) left)
                                                   (cons (blank-row w) (under (- k 1) (- left 1))))))))))))))
           ;; Where the images are, by the window's rows and columns: none whose start is scrolled off to the left.
           (places (loop go spin ((n int top) (r int 0)) image-places
                     (if (or (>= r h) (>= n (rope-line-count t))) nil
                         (let ((im (image-of n)))
                           (if (null? im) (go (+ n 1) (+ r (rows-of n)))
                               (let* ((i (car im))
                                      (col (- (column-of (rope-substring t (rope-line-start t n) (rope-line-end t n)) (extract i #:start)) hs))
                                      (rest (go (+ n 1) (+ r (extract i #:rows)))))
                                 (if (< col 0) rest
                                     (cons (product (#:file "") (#:data (extract i #:data)) (#:row r) (#:column col)
                                                    (#:rows (extract i #:rows)) (#:columns (extract i #:columns)))
                                           rest))))))))
           (mode (string-append (if modified "-**- " "---- ")
                                name
                                "   L" (int->string (+ pline 1))
                                (mode-note-of name)
                                (if (string=? (extract ann #:problem) "")
                                    ""
                                    (string-append "   ! " (extract ann #:problem) " (L"
                                                   (int->string (+ 1 (rope-line-of t (max 0 (extract ann #:problem-at)))))
                                                   ")"))))
           (v2 (product (#:window window) (#:report report) (#:top top)
                        (#:height height) (#:width width) (#:hscroll hs)
                        (#:last (sum #:some snap)))))
      (reply-with v2 (list (report window lines mode crow column places)))))))))

;;; ------------------------------------------------------------ live

"How views lay themselves out: `lay-out`, until a definition of it is
staged while the editor runs (C-M-x, `eval-defun-live` in eval.fx), checked
against this type and `view-api`'s names alone."
(define-type lay-out-type (subr turn-eff (view snapshot) (reply view)))
(define live-lay-out (ref lay-out-type @ed) (new lay-out))

;; What a definition of `lay-out` staged sees, beside the standard names:
;; the types and procedures view.fx's own sees, by the same names. Each
;; given through a name outside the module, since one inside naming
;; itself would be its own definition.
(hide
  (define-type live-view view) (define-type live-snapshot snapshot) (define-type live-rows rows)
  (define-type live-row row) (define-type live-spans spans) (define-type live-text-faces text-faces)
  (define-type live-rope rope) (define-type live-cmds cmds) (define-effect live-turn-eff turn-eff)
  (define live-rope-length (subr pure (rope) int) rope-length)
  (define live-rope-line-of (subr spin (rope int) int) rope-line-of)
  (define live-rope-line-start (subr spin (rope int) int) rope-line-start)
  (define live-rope-line-end (subr spin (rope int) int) rope-line-end)
  (define live-rope-line-count (subr pure (rope) int) rope-line-count)
  (define live-rope-substring (subr spin (rope int int) string) rope-substring)
  (define live-paren-match (subr (maxeff (read @ed) spin) (rope int) int) matching-paren)
  (define live-make-row (subr spin (int string spans) row) make-row)
  (define live-blank-row (subr spin (int) row) blank-row)
  (define live-reply-with (subr pure (view cmds) (reply view)) (proj reply-with view))
  (define live-column-of (subr spin (string int) int) column-of)
  (define live-expand-tabs (subr spin (string) string) expand-tabs)
  (define live-faces-between (subr spin (text-faces int int) text-faces) faces-between)
  (define live-merge-by-start (subr spin (text-faces text-faces) text-faces) merge-by-start)
  (define live-line-spans (subr spin (snapshot text-faces text-faces int int string) spans) line-spans)
  (define live-scrolled-row (subr spin (int string spans int) row) scrolled-row)
  (define live-segment-row (subr spin (int string spans int int bool) row) segment-row)
  (define live-wraps? (subr (maxeff (read @ed) spin) (string) bool) wraps?)
  (define live-mode-note-of (subr (maxeff (read @ed) spin) (string) string) mode-note-of)
  (define-type live-image-places image-places) (define-type live-inline-image inline-image) (define-type live-inline-images inline-images)
  (define live-literals-shown? (subr (read @ed) (string string) bool) literals-shown?)
  (define live-line-image (subr spin (string int int) inline-images) line-image)
  (define live-image-column (subr spin (string inline-image int) int) image-column)
  (define live-image-shown (subr spin (string inline-image) string) image-shown)
  (define live-image-spans (subr spin (string inline-image spans) spans) image-spans))
(define-type view-api-type
  (moduleof (desc view view) (desc snapshot snapshot) (desc rows rows) (desc row row) (desc spans spans)
            (desc text-faces text-faces) (desc rope rope) (desc cmds cmds) (desc turn-eff turn-eff)
            (val rope-length (subr pure (rope) int))
            (val rope-line-of (subr spin (rope int) int))
            (val rope-line-start (subr spin (rope int) int))
            (val rope-line-end (subr spin (rope int) int))
            (val rope-line-count (subr pure (rope) int))
            (val rope-substring (subr spin (rope int int) string))
            (val matching-paren (subr (maxeff (read @ed) spin) (rope int) int))
            (val make-row (subr spin (int string spans) row))
            (val blank-row (subr spin (int) row))
            (val reply-with (subr pure (view cmds) (reply view)))
            (val column-of (subr spin (string int) int))
            (val expand-tabs (subr spin (string) string))
            (val faces-between (subr spin (text-faces int int) text-faces))
            (val merge-by-start (subr spin (text-faces text-faces) text-faces))
            (val line-spans (subr spin (snapshot text-faces text-faces int int string) spans))
            (val scrolled-row (subr spin (int string spans int) row))
            (val segment-row (subr spin (int string spans int int bool) row))
            (val wraps? (subr (maxeff (read @ed) spin) (string) bool))
            (val mode-note-of (subr (maxeff (read @ed) spin) (string) string))
            (desc image-places image-places) (desc inline-image inline-image) (desc inline-images inline-images)
            (val literals-shown? (subr (read @ed) (string string) bool))
            (val line-image (subr spin (string int int) inline-images))
            (val image-column (subr spin (string inline-image int) int))
            (val image-shown (subr spin (string inline-image) string))
            (val image-spans (subr spin (string inline-image spans) spans))))
(define view-api view-api-type
  (module
    (define-type view live-view) (define-type snapshot live-snapshot) (define-type rows live-rows)
    (define-type row live-row) (define-type spans live-spans) (define-type text-faces live-text-faces)
    (define-type rope live-rope) (define-type cmds live-cmds) (define-effect turn-eff live-turn-eff)
    (define rope-length (subr pure (rope) int) live-rope-length)
    (define rope-line-of (subr spin (rope int) int) live-rope-line-of)
    (define rope-line-start (subr spin (rope int) int) live-rope-line-start)
    (define rope-line-end (subr spin (rope int) int) live-rope-line-end)
    (define rope-line-count (subr pure (rope) int) live-rope-line-count)
    (define rope-substring (subr spin (rope int int) string) live-rope-substring)
    (define matching-paren (subr (maxeff (read @ed) spin) (rope int) int) live-paren-match)
    (define make-row (subr spin (int string spans) row) live-make-row)
    (define blank-row (subr spin (int) row) live-blank-row)
    (define reply-with (subr pure (view cmds) (reply view)) live-reply-with)
    (define column-of (subr spin (string int) int) live-column-of)
    (define expand-tabs (subr spin (string) string) live-expand-tabs)
    (define faces-between (subr spin (text-faces int int) text-faces) live-faces-between)
    (define merge-by-start (subr spin (text-faces text-faces) text-faces) live-merge-by-start)
    (define line-spans (subr spin (snapshot text-faces text-faces int int string) spans) live-line-spans)
    (define scrolled-row (subr spin (int string spans int) row) live-scrolled-row)
    (define segment-row (subr spin (int string spans int int bool) row) live-segment-row)
    (define wraps? (subr (maxeff (read @ed) spin) (string) bool) live-wraps?)
    (define mode-note-of (subr (maxeff (read @ed) spin) (string) string) live-mode-note-of)
    (define-type image-places live-image-places) (define-type inline-image live-inline-image) (define-type inline-images live-inline-images)
    (define literals-shown? (subr (read @ed) (string string) bool) live-literals-shown?)
    (define line-image (subr spin (string int int) inline-images) live-line-image)
    (define image-column (subr spin (string inline-image int) int) live-image-column)
    (define image-shown (subr spin (string inline-image) string) live-image-shown)
    (define image-spans (subr spin (string inline-image spans) spans) live-image-spans)))

"Message for a view: a snapshot of its buffer."
(define* view-snapshot (subr pure (snapshot) (msg view))
  (lambda (snap) (lambda ((v view)) ((get live-lay-out) v snap))))

"Message for a view: its window's text area is now `h` rows by `w`."
(define* view-resize (subr pure (int int) (msg view))
  (lambda (h w)
    (lambda ((v view))
      (let-fields v ((last #:last) (window #:window) (report #:report) (top #:top) (hscroll #:hscroll)) (let ((v2 (product (#:window window) (#:report report) (#:top top)
                         (#:height h) (#:width w) (#:hscroll hscroll) (#:last last))))
        (tagcase last
          (#:some snap ((get live-lay-out) v2 snap))
          (#:none u (same v2))))))))

"The position in the text `v` shows that is drawn at row `row`, column
`col` of its window: the character there, or the end of its line if the
column is past it, or the end of the text if the row is; -1 if `v` has
shown nothing yet."
(define* position-at (subr (maxeff (read @ed) spin) (view int int) int)
  (lambda (v row col)
    (tagcase (extract v #:last)
      (#:none u -1)
      (#:some snap
        (let* ((t (extract snap #:text))
               (wrap (wraps? (extract snap #:name)))
               (lits (literals-shown? (extract snap #:kind) (extract snap #:name)))
               (sw (max 1 (- (extract v #:width) 1)))
               (count (rope-line-count t))
               (line (lambda ((n int)) (rope-substring t (rope-line-start t n) (rope-line-end t n))))
               ;; In line `n`, the first character at or past display column `target`.
               (at (lambda ((n int) (target int))
                     (let* ((text (line n)) (len (string-length text)))
                       (+ (rope-line-start t n)
                          (loop go spin ((i int 0)) int
                            (if (or (>= i len) (>= (column-of text i) target)) i (go (+ i 1)))))))))
          (if wrap
              (loop go spin ((n int (extract v #:top)) (left int (max 0 row))) int
                (if (>= n count) (rope-length t)
                    (let ((k (+ 1 (quotient (string-length (expand-tabs (line n))) sw))))
                      (if (< left k) (at n (+ (* left sw) col)) (go (+ n 1) (- left k))))))
              ;; Not wrapped: a line is a row, but one with an image literal, which is the image's rows.
              (loop go spin ((n int (extract v #:top)) (left int (max 0 row))) int
                (if (>= n count) (rope-length t)
                    (let ((im (if lits
                                  (line-image (line n) (max 1 (- (extract v #:height) 2)) (- (max 1 (extract v #:width)) 2))
                                  (the inline-images nil))))
                      (cond ((null? im) (if (<= left 0) (at n (+ col (extract v #:hscroll))) (go (+ n 1) (- left 1))))
                            ((>= left (extract (car im) #:rows)) (go (+ n 1) (- left (extract (car im) #:rows))))
                            ;; Under the image's first row: the literal itself.
                            ((> left 0) (+ (rope-line-start t n) (extract (car im) #:start)))
                            (else
                             (let* ((text (line n)) (len (string-length text)) (target (+ col (extract v #:hscroll))))
                               (+ (rope-line-start t n)
                                  (loop find spin ((i int 0)) int
                                    (if (or (>= i len) (>= (image-column text (car im) i) target)) i (find (+ i 1)))))))))))))))))

"Message for a view: the positions at two cells of its window, given to
`then` (a mouse pressed at one, let go at the other)."
(define* view-click (subr pure (int int int int (subr pure (int int) cmd)) (msg view))
  (lambda (r1 c1 r2 c2 then)
    (lambda ((v view))
      (let ((p1 (position-at v r1 c1)) (p2 (position-at v r2 c2)))
        (reply-with v (if (or (< p1 0) (< p2 0)) nil (list (then p1 p2))))))))

"A new view, of the display class, for window `id`."
(define* make-view (subr (alloc @ed) (int reporter int int) (actor view))
  (lambda (id report h w)
    (spawn-actor (string-append "view " (int->string id))
                 (product (#:window id) (#:report report) (#:top 0) (#:height h) (#:width w) (#:hscroll 0)
                          (#:last (the (sumof (#:none unit) (#:some snapshot)) (sum #:none #u)))))))

;; The frame's views (buffer.fx's `make-window-view`): this file's, made
;; and told by message.
(set-view-maker! (lambda ((id int) (r reporter) (h int) (w int))
                   (let ((v (make-view id r h w)))
                     (product (#:resize (lambda ((h2 int) (w2 int)) (tell v (view-resize h2 w2))))
                              (#:watch (lambda ((s snapshot)) (tell-latest v "snapshot" (view-snapshot s))))
                              (#:start (list (lambda () (set-class! v display))))
                              (#:click (lambda ((r1 int) (c1 int) (r2 int) (c2 int) (then (subr pure (int int) cmd)))
                                         (tell v (view-click r1 c1 r2 c2 then))))))))
