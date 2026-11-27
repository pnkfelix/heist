;;; view.fx: a window's view of a buffer (cahoots' `(yank actor view)`
;;; and `(yank actor columns)`, c337e2a).
;;;
;;; A view is an actor of the display class: it runs only when no key
;;; waits, and is told each snapshot of its buffer with one key, so of a
;;; burst of keys it lays out only the last. It keeps the last snapshot,
;;; to lay out again when its window changes size. What it shows -- rows,
;;; a mode line, and where the cursor is -- it reports through a closure
;;; the frame gave it, so it need not know the frame.
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)
                    (m-buffer (load-moduleof "buffer.fx" m-base) #:qualified)
                    (m-sexp (load-moduleof "sexp.fx" m-base m-buffer) #:qualified)))
(hide (import m-base spawn-actor same reply-with rope-length rope-substring rope-line-start
              rope-line-end rope-line-of rope-line-count make-row blank-row
              (type actor msg reply cmd cmds rope row rows spans) (effect turn-eff)))
(hide (import m-buffer (type text-face text-faces snapshot)))
(hide (import m-sexp paren-match))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings reverse-list->string))

"Words added to the mode line of a buffer of a name, by a file after this
one (claude.fx: Claude's model, and what it has cost)."
(hide (define mode-notes (ref (listof (productof (name string) (note string)) acyclic) @ed) (new nil)))
(define* set-mode-note! (subr (maxeff (read @ed) (write @ed) spin) (string string) unit)
  (lambda (name note)
    (set mode-notes (cons (product (name name) (note note))
                          (loop go spin ((l (listof (productof (name string) (note string)) acyclic) (get mode-notes)))
                                (listof (productof (name string) (note string)) acyclic)
                            (cond ((null? l) nil)
                                  ((string=? (extract (car l) name) name) (go (cdr l)))
                                  (else (cons (car l) (go (cdr l))))))))))
(hide (define* mode-note-of (subr (maxeff (read @ed) spin) (string) string)
  (lambda (name)
    (loop go spin ((l (listof (productof (name string) (note string)) acyclic) (get mode-notes))) string
      (cond ((null? l) "")
            ((string=? (extract (car l) name) name) (extract (car l) note))
            (else (go (cdr l))))))))

"Whether a buffer's lines too long for its window go on in the rows below
(Emacs's `truncate-lines` off), by the buffer's name: as set for it
(M-x toggle-truncate-lines, frame.fx; claude.fx for *claude*), else not:
cut at the window's edge, the window scrolled sideways to show point."
(hide (define wrapping (ref (listof (productof (name string) (wrap bool)) acyclic) @ed) (new nil)))
(define* set-wrap! (subr (maxeff (read @ed) (write @ed) spin) (string bool) unit)
  (lambda (name wrap)
    (set wrapping (cons (product (name name) (wrap wrap))
                        (loop go spin ((l (listof (productof (name string) (wrap bool)) acyclic) (get wrapping)))
                              (listof (productof (name string) (wrap bool)) acyclic)
                          (cond ((null? l) nil)
                                ((string=? (extract (car l) name) name) (go (cdr l)))
                                (else (cons (car l) (go (cdr l))))))))))
(define* wraps? (subr (maxeff (read @ed) spin) (string) bool)
  (lambda (name)
    (loop go spin ((l (listof (productof (name string) (wrap bool)) acyclic) (get wrapping))) bool
      (cond ((null? l) #f)
            ((string=? (extract (car l) name) name) (extract (car l) wrap))
            (else (go (cdr l)))))))

"A view's report: its window, its rows, its mode line's text, and the
cursor's row and column in it."
(define-type reporter (subr turn-eff (int rows string int int) cmd))
(define-type view
  (productof (window int) (report reporter) (top int) (height int) (width int)
             (hscroll int)                        ; the first column shown
             (last (sumof (none unit) (some snapshot)))))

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
    (let ((hs (max (extract snap highlight-start) ls))
          (he (min (extract snap highlight-end) le)))
      (if (and (>= (extract snap highlight-start) 0) (< hs he))
          (list (product (start (column-of text (- hs ls))) (end (column-of text (- he ls))) (face 'isearch)))
          nil)))))

"The faces of `fs` (sorted by start) that reach into `from`..`to`."
(hide (define* faces-between (subr spin (text-faces int int) text-faces)
  (lambda (fs from to)
    (cond ((null? fs) nil)
          ((>= (extract (car fs) start) to) nil)
          ((<= (extract (car fs) end) from) (faces-between (cdr fs) from to))
          (else (cons (car fs) (faces-between (cdr fs) from to)))))))

(hide (define* append-faces (subr spin (text-faces text-faces) text-faces)
  (lambda (a b) (if (null? a) b (cons (car a) (append-faces (cdr a) b))))))
(hide (define* merge-by-start (subr spin (text-faces text-faces) text-faces)
  (lambda (a b)
    (cond ((null? a) b)
          ((null? b) a)
          ((<= (extract (car a) start) (extract (car b) start)) (cons (car a) (merge-by-start (cdr a) b)))
          (else (cons (car b) (merge-by-start a (cdr b))))))))

"Faces `top` laid over faces `base` (both sorted, positions in the text):
where they overlap, `top`'s win, and `base`'s are cut around them."
(hide (define* overlay-faces (subr spin (text-faces text-faces) text-faces)
  (lambda (base top)
    (letrec ((cut (subr spin (text-face text-faces) text-faces)
               ;; `f`'s pieces outside every face of `top`.
               (lambda (f top)
                 (cond ((null? top) (list f))
                       ((<= (extract (car top) end) (extract f start)) (cut f (cdr top)))
                       ((>= (extract (car top) start) (extract f end)) (list f))
                       (else
                        (append-faces
                         (if (< (extract f start) (extract (car top) start))
                             (list (product (start (extract f start)) (end (extract (car top) start)) (face (extract f face))))
                             nil)
                         (if (> (extract f end) (extract (car top) end))
                             (cut (product (start (extract (car top) end)) (end (extract f end)) (face (extract f face))) (cdr top))
                             nil))))))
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
                       (a (max ls (extract f start)))
                       (b (min le (extract f end))))
                  (if (< a b)
                      (cons (product (start (column-of text (- a ls))) (end (column-of text (- b ls)))
                                     (face (extract f face)))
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
                          ((<= (extract (car ss) end) hs) (go (cdr ss)))
                          (else (cons (product (start (max 0 (- (extract (car ss) start) hs)))
                                               (end (- (extract (car ss) end) hs))
                                               (face (extract (car ss) face)))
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
                        ((or (<= (extract (car ss) end) from) (>= (extract (car ss) start) to)) (go (cdr ss)))
                        (else (cons (product (start (max 0 (- (extract (car ss) start) from)))
                                             (end (- (min to (extract (car ss) end)) from))
                                             (face (extract (car ss) face)))
                                    (go (cdr ss)))))))))))

"`v`'s rows for snapshot `snap`, scrolled to show point: the view after,
and the command that reports it."
(hide (define* lay-out (subr turn-eff (view snapshot) (reply view))
  (lambda (v snap)
    (let* ((t (extract snap text))
           (h (max 1 (extract v height)))
           (w (max 1 (extract v width)))
           (pline (rope-line-of t (extract snap point)))
           (ann (extract snap annotation))
           (wrap (wraps? (extract snap name)))
           ;; Wrapped: a line of n columns shows in 1 + n / sw rows.
           (sw (max 1 (- w 1)))
           (rows-of (lambda ((n int))
                      (if wrap
                          (+ 1 (quotient (string-length (expand-tabs (rope-substring t (rope-line-start t n) (rope-line-end t n)))) sw))
                          1)))
           (rows-from (lambda ((a int) (b int))
                        (loop go spin ((n int a) (acc int 0)) int (if (>= n b) acc (go (+ n 1) (+ acc (rows-of n)))))))
           (start (rope-line-start t pline))
           (line-text (rope-substring t start (rope-line-end t pline)))
           (true-column (column-of line-text (- (extract snap point) start)))
           ;; Point's row in its line, and its column there.
           (prow (if wrap (quotient true-column sw) 0))
           ;; Point off the window: recentered, as Emacs does -- point's row
           ;; put half the window down, at the start of a line.
           (top (if (or (< pline (extract v top)) (>= (+ (rows-from (extract v top) pline) prow) h))
                    (loop go spin ((n int pline) (above int prow)) int
                      (if (or (<= n 0) (> (+ above (rows-of (- n 1))) (quotient h 2))) n
                          (go (- n 1) (+ above (rows-of (- n 1))))))
                    (extract v top)))
           ;; Cut, the cursor off the window sideways: scrolled to put it in the middle.
           (hs (cond (wrap 0)
                     ((and (>= true-column (extract v hscroll)) (< true-column (+ (extract v hscroll) (- w 1))))
                      (extract v hscroll))
                     ((< true-column (- w 1)) 0)
                     (else (- true-column (quotient w 2)))))
           (column (if wrap (remainder true-column sw) (- true-column hs)))
           (crow (min (- h 1) (+ (rows-from top pline) prow)))
           ;; Over the syntax's faces: the uses marked, and the paren next to
           ;; point with its match.
           (pm (paren-match t (extract snap point)))
           (here (cond ((< pm 0) -1)
                       ((< pm (extract snap point)) (- (extract snap point) 1))
                       (else (extract snap point))))
           (over (merge-by-start (extract snap marks)
                                 (if (< pm 0) nil
                                     (list (product (start (min pm here)) (end (+ 1 (min pm here))) (face 'paren))
                                           (product (start (max pm here)) (end (+ 1 (max pm here))) (face 'paren))))))
           (shown-from (rope-line-start t top))
           (shown-faces (faces-between (extract ann faces) shown-from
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
                                 (cons (scrolled-row w shown ss hs) (go (+ n 1) (- left 1)))))))))
           (mode (string-append (if (extract snap modified) "-**- " "---- ")
                                (extract snap name)
                                "   L" (int->string (+ pline 1))
                                (mode-note-of (extract snap name))
                                (if (string=? (extract ann problem) "")
                                    ""
                                    (string-append "   ! " (extract ann problem) " (L"
                                                   (int->string (+ 1 (rope-line-of t (max 0 (extract ann problem-at)))))
                                                   ")"))))
           (v2 (product (window (extract v window)) (report (extract v report)) (top top)
                        (height (extract v height)) (width (extract v width)) (hscroll hs)
                        (last (sum some snap)))))
      (reply-with v2 (list ((extract v report) (extract v window) lines mode crow column)))))))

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
  (define live-paren-match (subr spin (rope int) int) paren-match)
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
  (define live-mode-note-of (subr (maxeff (read @ed) spin) (string) string) mode-note-of))
(define-type view-api-type
  (moduleof (desc view view) (desc snapshot snapshot) (desc rows rows) (desc row row) (desc spans spans)
            (desc text-faces text-faces) (desc rope rope) (desc cmds cmds) (desc turn-eff turn-eff)
            (val rope-length (subr pure (rope) int))
            (val rope-line-of (subr spin (rope int) int))
            (val rope-line-start (subr spin (rope int) int))
            (val rope-line-end (subr spin (rope int) int))
            (val rope-line-count (subr pure (rope) int))
            (val rope-substring (subr spin (rope int int) string))
            (val paren-match (subr spin (rope int) int))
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
            (val mode-note-of (subr (maxeff (read @ed) spin) (string) string))))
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
    (define paren-match (subr spin (rope int) int) live-paren-match)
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
    (define mode-note-of (subr (maxeff (read @ed) spin) (string) string) live-mode-note-of)))

"Message for a view: a snapshot of its buffer."
(define* view-snapshot (subr pure (snapshot) (msg view))
  (lambda (snap) (lambda ((v view)) ((get live-lay-out) v snap))))

"Message for a view: its window's text area is now `h` rows by `w`."
(define* view-resize (subr pure (int int) (msg view))
  (lambda (h w)
    (lambda ((v view))
      (let ((v2 (product (window (extract v window)) (report (extract v report)) (top (extract v top))
                         (height h) (width w) (hscroll (extract v hscroll)) (last (extract v last)))))
        (tagcase (extract v last)
          (some snap ((get live-lay-out) v2 snap))
          (none u (same v2)))))))

"A new view, of the display class, for window `id`."
(define* make-view (subr (alloc @ed) (int reporter int int) (actor view))
  (lambda (id report h w)
    (spawn-actor (string-append "view " (int->string id))
                 (product (window id) (report report) (top 0) (height h) (width w) (hscroll 0)
                          (last (the (sumof (none unit) (some snapshot)) (sum none #u)))))))
