;;; vault.fx: vault, a world of boxes in boxes, in space: consender
;;; (github.com/pnkfelix/consender, the user's own) in three dimensions.
;;; docs/vault.md has what was settled with the user of what that means.
;;;
;;;   fixpt run vault.fx -- [--port N] [--host NAME] --relay RELAY --page PAGE [FILE]   it serves the world
;;;   fixpt run vault.fx -- --outline FILE                                              the world, as text
;;;
;;; A box is a space of its own, seen from its parent's as a volume there:
;;; a place and a size in its parent's space (x, y, z and w, h, d: whole
;;; numbers, abstract), a turn (degrees about x, y, z), open (its inside
;;; seen through its walls, clipped by them) or shut (a small token). Its
;;; title is its parent's name for it; its text is its own. Its children
;;; are in an order, the order they are listed in. An alias is a box that
;;; is a window onto another (`to`), and has no inside of its own. The
;;; world is box 0.
;;;
;;; A box is configured by its children, by their names, as consender's
;;; are: the server knows nothing of that (the page reads a child named
;;; `scale`, `colour`, `arrows`, `turn`, `grab`: vault.html).
;;;
;;; The world is kept here; a page (vault.html) shows it and asks for
;;; changes, and every page open sees each change. Each page is an agent,
;;; with a name and the box it has chosen, which the others are told: a
;;; person at a desk, one in a headset, a program.
;;;
;;; What a page sends (a WebSocket text; a title, a text or a name is sent
;;; as encodeURIComponent makes it):
;;;   a PARENT X Y Z        a new box in PARENT, there
;;;   l TO PARENT X Y Z     a new alias of box TO, in PARENT, there
;;;   m ID X Y Z            box ID moved
;;;   s ID W H D            its size
;;;   e ID RX RY RZ         its turn
;;;   p ID PARENT X Y Z     put in another box (not one inside itself; last there)
;;;   k ID INDEX            made the INDEXth of its parent's children
;;;   g PARENT ID ID ...    those children of PARENT put in a new box of it, round them
;;;   x ID                  collapsed: what is in it is in its parent, its text added to its parent's
;;;   n ID TITLE            its title        t ID TEXT     its text
;;;   o ID 0|1              shut, or open
;;;   d ID                  taken away, with all in it (not the world), and every alias of what goes
;;;   u    r                undo, redo       q             stop serving
;;;   i NAME                this page's name (an agent's)
;;;   c ID                  the box this agent has chosen (0: none but the world)
;;; What it is sent:
;;;   {"t":"world","version":N,"undo":K,"redo":K,"saved":"FILE",
;;;    "boxes":[{"id":I,"parent":P,"to":T,"x":…,"y":…,"z":…,"w":…,"h":…,"d":…,"rx":…,"ry":…,"rz":…,
;;;              "open":B,"title":"…","text":"…"},…]}
;;;       after each change and when it opens: a parent before its children, children in their order
;;;   {"t":"agents","you":K,"agents":[{"id":K,"name":"…","chosen":I},…]}
;;;       when it opens, and when an agent comes, goes, is named or chooses
;;;   {"t":"bye"} at the end.
;;;
;;; Undo is of the whole world: each change keeps the world as it was (a
;;; list, so nothing is copied), the last 200. FILE, if one is named, is
;;; written after each change and read at the start: a line for each box,
;;;   box ID PARENT X Y Z W H D OPEN =TITLE =TEXT TO RX RY RZ      (the two as %XX where not plain;
;;;                                                                the last four may be missing: none, 0)

(define wire (load-module "../front/wire.fx"))
(import wire json-string percent-decode utf8-decode utf8-bytes hex-encode)
(define server-m (load-module "../front/server.fx"))
(import server-m start poll respond! respond-file! send! stop! viewer-file (type server event events) (effect front-eff))
(define http-m server-m::http)
(import http-m query-value (type request))
(define kit-macros (load-module "../kit/macros.fx"))
(import-with-syntax kit-macros (only loop))
(define kit-numbers (load-module "../kit/numbers.fx"))
(import kit-numbers string->integer)

(define-type strings (listof string acyclic))
(define-type ints (listof int acyclic))
(define-effect main-eff (maxeff front-eff nondet (io clock) (io stdout) (io stderr) (io fs-read) (io fs-write) (io args)
                                (alloc @a) (read @a) (alloc @v) (read @v)))

(define-type box
  (productof (#:id int) (#:parent int) (#:x int) (#:y int) (#:z int) (#:w int) (#:h int) (#:d int) (#:open bool)
             (#:title string) (#:text string) (#:to int) (#:rx int) (#:ry int) (#:rz int)))
(define-type boxes (listof box acyclic))

(define the-world box
  (product (#:id 0) (#:parent -1) (#:x 0) (#:y 0) (#:z 0) (#:w 1600) (#:h 1000) (#:d 1000) (#:open #t) (#:title "world") (#:text "")
           (#:to -1) (#:rx 0) (#:ry 0) (#:rz 0)))

(define* find (subr spin (boxes int) boxes)
  (lambda (bs id) (cond ((null? bs) nil) ((= (extract (car bs) #:id) id) (list (car bs))) (else (find (cdr bs) id)))))

"Whether box `id` is `in` or inside it."
(define* within? (subr spin (boxes int int) bool)
  (lambda (bs id in)
    (cond ((= id in) #t)
          ((< id 0) #f)
          (else (let ((b (find bs id))) (if (null? b) #f (within? bs (extract (car b) #:parent) in)))))))

"`bs` with `new` in the place of the box of its id."
(define* change (subr spin (boxes box) boxes)
  (lambda (bs new)
    (cond ((null? bs) nil)
          ((= (extract (car bs) #:id) (extract new #:id)) (cons new (cdr bs)))
          (else (cons (car bs) (change (cdr bs) new))))))

(define* box-but (subr pure (box int int int int int int int bool string string) box)
  (lambda (b parent x y z w h d open title text)
    (product (#:id (extract b #:id)) (#:parent parent) (#:x x) (#:y y) (#:z z) (#:w w) (#:h h) (#:d d) (#:open open) (#:title title) (#:text text)
             (#:to (extract b #:to)) (#:rx (extract b #:rx)) (#:ry (extract b #:ry)) (#:rz (extract b #:rz)))))
(define* turned (subr pure (box int int int) box)
  (lambda (b rx ry rz)
    (product (#:id (extract b #:id)) (#:parent (extract b #:parent)) (#:x (extract b #:x)) (#:y (extract b #:y)) (#:z (extract b #:z))
             (#:w (extract b #:w)) (#:h (extract b #:h)) (#:d (extract b #:d)) (#:open (extract b #:open)) (#:title (extract b #:title))
             (#:text (extract b #:text)) (#:to (extract b #:to)) (#:rx rx) (#:ry ry) (#:rz rz))))

"The boxes in their one order: each parent, then its children as they are
listed among `bs`, each with its own after it."
(define* in-order (subr spin (boxes) boxes)
  (lambda (bs)
    (loop under spin ((id int 0)) boxes
      (let ((b (find bs id)))
        (if (null? b) nil
            (cons (car b)
                  (loop kids spin ((l boxes bs)) boxes
                    (cond ((null? l) nil)
                          ((= (extract (car l) #:parent) id) (append (under (extract (car l) #:id)) (kids (cdr l))))
                          (else (kids (cdr l)))))))))))

;;; ------------------------------------------------------------ text

(define* number (subr pure (string) int)
  (lambda (s) (let ((v (string->integer s 10))) (typecase v (int k k) (else z -1000000000)))))

"The words of `s`: what is between its spaces."
(define* words (subr spin (string) strings)
  (lambda (s)
    (loop go spin ((from int 0) (acc strings nil)) strings
      (let ((at (string-search s " " from)))
        (if (< at 0) (reverse (if (< from (string-length s)) (cons (substring s from (string-length s)) acc) acc))
            (go (+ at 1) (if (> at from) (cons (substring s from at) acc) acc)))))))

"`s` with every byte of its UTF-8 that is not a letter, a digit or one of
-_.~ as %XX: what `encodeURIComponent` makes, nearly, and what
`percent-decode` and `utf8-decode` undo."
(define* percent (subr spin (string) string)
  (lambda (s)
    (let ((b (utf8-bytes s)))
      (apply string-append
             (loop go spin ((i int (- (string-length b) 1)) (acc strings nil)) strings
               (if (< i 0) acc
                   (let* ((c (string-ref b i)) (k (char->integer c)))
                     (go (- i 1)
                         (cons (if (or (and (>= k 48) (<= k 57)) (and (>= k 65) (<= k 90)) (and (>= k 97) (<= k 122))
                                       (char=? c #\-) (char=? c #\_) (char=? c #\.) (char=? c #\~))
                                   (substring b i (+ i 1))
                                   (string-append "%" (hex-encode (substring b i (+ i 1)))))
                               acc)))))))))
(define* unpercent (subr spin (string) string) (lambda (s) (utf8-decode (percent-decode s))))

(define* world-json (subr spin (boxes int int int string) string)
  (lambda (bs version undos redos file)
    (apply string-append
           (append (list "{\"t\":\"world\",\"version\":" (int->string version) ",\"undo\":" (int->string undos) ",\"redo\":" (int->string redos)
                         ",\"saved\":" (json-string file) ",\"boxes\":[")
                   (loop go spin ((l boxes bs) (first bool #t)) strings
                     (if (null? l) nil
                         (let ((b (car l)) (n (lambda ((k int)) (int->string k))))
                           (cons (string-append (if first "" ",")
                                                "{\"id\":" (n (extract b #:id)) ",\"parent\":" (n (extract b #:parent)) ",\"to\":" (n (extract b #:to))
                                                ",\"rx\":" (n (extract b #:rx)) ",\"ry\":" (n (extract b #:ry)) ",\"rz\":" (n (extract b #:rz))
                                                ",\"x\":" (n (extract b #:x)) ",\"y\":" (n (extract b #:y)) ",\"z\":" (n (extract b #:z))
                                                ",\"w\":" (n (extract b #:w)) ",\"h\":" (n (extract b #:h)) ",\"d\":" (n (extract b #:d))
                                                ",\"open\":" (if (extract b #:open) "true" "false")
                                                ",\"title\":" (json-string (extract b #:title)) ",\"text\":" (json-string (extract b #:text)) "}")
                                 (go (cdr l) #f)))))
                   (list "]}")))))

"The world as a file's text; and a file's text as a world (the world alone, if it has none)."
(define* world-text (subr spin (boxes) string)
  (lambda (bs)
    (apply string-append
           (loop go spin ((l boxes bs)) strings
             (if (null? l) nil
                 (let ((b (car l)) (n (lambda ((k int)) (string-append " " (int->string k)))))
                   (cons (string-append "box" (n (extract b #:id)) (n (extract b #:parent)) (n (extract b #:x)) (n (extract b #:y)) (n (extract b #:z))
                                        (n (extract b #:w)) (n (extract b #:h)) (n (extract b #:d)) (if (extract b #:open) " 1" " 0")
                                        " =" (percent (extract b #:title)) " =" (percent (extract b #:text))
                                        (n (extract b #:to)) (n (extract b #:rx)) (n (extract b #:ry)) (n (extract b #:rz)) "\n")
                         (go (cdr l)))))))))
(define* text-world (subr spin (string) boxes)
  (lambda (text)
    (let ((got (loop go spin ((from int 0) (acc boxes nil)) boxes
                 (if (>= from (string-length text)) (reverse acc)
                     (let* ((nl (string-search text "\n" from))
                            (end (if (< nl 0) (string-length text) nl))
                            (ws (words (substring text from end)))
                            (at (lambda ((k int)) (loop w spin ((l strings ws) (k int k)) string
                                                    (cond ((null? l) "") ((= k 0) (car l)) (else (w (cdr l) (- k 1)))))))
                            (rest (lambda ((s string)) (if (string=? s "") "" (unpercent (substring s 1 (string-length s)))))))
                       (go (+ end 1)
                           (if (and (string=? (at 0) "box") (> (number (at 1)) -1000000000))
                               (cons (product (#:id (number (at 1))) (#:parent (number (at 2))) (#:x (number (at 3))) (#:y (number (at 4))) (#:z (number (at 5)))
                                              (#:w (number (at 6))) (#:h (number (at 7))) (#:d (number (at 8))) (#:open (string=? (at 9) "1"))
                                              (#:title (rest (at 10))) (#:text (rest (at 11)))
                                              (#:to (if (string=? (at 12) "") -1 (number (at 12))))
                                              (#:rx (if (string=? (at 13) "") 0 (number (at 13))))
                                              (#:ry (if (string=? (at 14) "") 0 (number (at 14))))
                                              (#:rz (if (string=? (at 15) "") 0 (number (at 15)))))
                                     acc)
                               acc)))))))
      (if (null? (find got 0)) (list the-world) (in-order got)))))

"The world as an outline: each box under its parent, its title, its place and size, and its text."
(define* outline (subr spin (boxes) string)
  (lambda (bs)
    (loop under spin ((id int 0) (indent string "")) string
      (let ((b (find bs id)))
        (if (null? b) ""
            (let ((b (car b)) (n (lambda ((k int)) (int->string k))))
              (apply string-append
                     (cons (string-append indent (extract b #:title) (if (extract b #:open) "" " (shut)")
                                          (if (< (extract b #:to) 0) ""
                                              (let ((t (find bs (extract b #:to)))) (string-append " -> " (if (null? t) "(gone)" (extract (car t) #:title)))))
                                          "  at " (n (extract b #:x)) " " (n (extract b #:y)) " " (n (extract b #:z))
                                          ", " (n (extract b #:w)) " by " (n (extract b #:h)) " by " (n (extract b #:d))
                                          (if (string=? (extract b #:text) "") "" (string-append ": " (extract b #:text))) "\n")
                           (loop kids spin ((l boxes bs)) strings
                             (cond ((null? l) nil)
                                   ((= (extract (car l) #:parent) id) (cons (under (extract (car l) #:id) (string-append indent "  ")) (kids (cdr l))))
                                   (else (kids (cdr l)))))))))))))

;;; ------------------------------------------------------------ changes

"What a page's message makes of the world: the world after (the same list
if it changes nothing or asks what cannot be), and the next free id."
(define-type changed (productof (#:boxes boxes) (#:next int)))
(define* apply-message (subr spin (boxes int string) changed)
  (lambda (bs next text)
    (let* ((ws (words text))
           (at (lambda ((k int)) (loop w spin ((l strings ws) (k int k)) string (cond ((null? l) "") ((= k 0) (car l)) (else (w (cdr l) (- k 1)))))))
           (num (lambda ((k int)) (number (at k))))
           (ok (lambda ((k int)) (> (num k) -1000000000)))
           (kind (at 0)) (id (num 1))
           (there (not (null? (find bs id))))
           (b (let ((f (find bs id))) (if (null? f) the-world (car f))))
           (same (product (#:boxes bs) (#:next next)))
           (to (lambda ((new boxes)) (product (#:boxes new) (#:next next))))
           (size (lambda ((k int)) (max 40 (min 100000 (num k))))))
      (cond ((and (string=? kind "a") there (< (extract b #:to) 0) (ok 2) (ok 3) (ok 4))
             (product (#:boxes (append bs (list (product (#:id next) (#:parent id) (#:x (num 2)) (#:y (num 3)) (#:z (num 4)) (#:w 320) (#:h 220) (#:d 220)
                                                         (#:open #t) (#:title (string-append "box " (int->string next))) (#:text "")
                                                         (#:to -1) (#:rx 0) (#:ry 0) (#:rz 0)))))
                      (#:next (+ next 1))))
            ;; An alias: a window onto box (at 1), which is not itself an alias; in box (at 2).
            ((and (string=? kind "l") there (< (extract b #:to) 0) (ok 2) (ok 3) (ok 4) (ok 5) (not (null? (find bs (num 2)))))
             (product (#:boxes (in-order (append bs (list (product (#:id next) (#:parent (num 2)) (#:x (num 3)) (#:y (num 4)) (#:z (num 5)) (#:w 320) (#:h 220) (#:d 220)
                                                                   (#:open #t) (#:title (string-append "to " (extract b #:title))) (#:text "")
                                                                   (#:to id) (#:rx 0) (#:ry 0) (#:rz 0))))))
                      (#:next (+ next 1))))
            ((and (string=? kind "e") there (> id 0) (ok 2) (ok 3) (ok 4))
             (to (change bs (turned b (remainder (num 2) 360) (remainder (num 3) 360) (remainder (num 4) 360)))))
            ;; The kth of its parent's children: taken out, and put before the one that was kth of the rest.
            ((and (string=? kind "k") there (> id 0) (ok 2))
             (let* ((rest (loop go spin ((l boxes bs)) boxes
                            (cond ((null? l) nil) ((= (extract (car l) #:id) id) (go (cdr l))) (else (cons (car l) (go (cdr l)))))))
                    (placed (loop go spin ((l boxes rest) (k int (max 0 (num 2))) (done bool #f)) boxes
                              (cond ((null? l) (if done nil (list b)))
                                    ((and (not done) (= (extract (car l) #:parent) (extract b #:parent)))
                                     (if (= k 0) (cons b (go l 0 #t)) (cons (car l) (go (cdr l) (- k 1) #f))))
                                    (else (cons (car l) (go (cdr l) k done)))))))
               (to (in-order placed))))
            ((and (string=? kind "m") there (> id 0) (ok 2) (ok 3) (ok 4))
             (to (change bs (box-but b (extract b #:parent) (num 2) (num 3) (num 4) (extract b #:w) (extract b #:h) (extract b #:d)
                                                          (extract b #:open) (extract b #:title) (extract b #:text)))))
            ((and (string=? kind "s") there (ok 2) (ok 3) (ok 4))
             (to (change bs (box-but b (extract b #:parent) (extract b #:x) (extract b #:y) (extract b #:z) (size 2) (size 3) (size 4)
                                                          (extract b #:open) (extract b #:title) (extract b #:text)))))
            ;; Into another box: not into itself or what is inside it. It goes to the end, so a parent stays before its boxes.
            ((and (string=? kind "p") there (> id 0) (ok 2) (ok 3) (ok 4) (ok 5) (not (null? (find bs (num 2)))) (not (within? bs (num 2) id))
                  (< (extract (car (find bs (num 2))) #:to) 0))
             (let* ((moved (change bs (box-but b (num 2) (num 3) (num 4) (num 5) (extract b #:w) (extract b #:h) (extract b #:d)
                                                                    (extract b #:open) (extract b #:title) (extract b #:text))))
                    (inside (loop go spin ((l boxes moved)) boxes
                              (cond ((null? l) nil) ((within? moved (extract (car l) #:id) id) (cons (car l) (go (cdr l)))) (else (go (cdr l))))))
                    (others (loop go spin ((l boxes moved)) boxes
                              (cond ((null? l) nil) ((within? moved (extract (car l) #:id) id) (go (cdr l))) (else (cons (car l) (go (cdr l))))))))
               (to (in-order (append others inside)))))
            ((and (string=? kind "n") there)
             (to (change bs (box-but b (extract b #:parent) (extract b #:x) (extract b #:y) (extract b #:z) (extract b #:w) (extract b #:h)
                                                          (extract b #:d) (extract b #:open) (unpercent (at 2)) (extract b #:text)))))
            ((and (string=? kind "t") there)
             (to (change bs (box-but b (extract b #:parent) (extract b #:x) (extract b #:y) (extract b #:z) (extract b #:w) (extract b #:h)
                                                          (extract b #:d) (extract b #:open) (extract b #:title) (unpercent (at 2))))))
            ((and (string=? kind "o") there (> id 0))
             (to (change bs (box-but b (extract b #:parent) (extract b #:x) (extract b #:y) (extract b #:z) (extract b #:w) (extract b #:h)
                                                          (extract b #:d) (string=? (at 2) "1") (extract b #:title) (extract b #:text)))))
            ;; Grouped: boxes (at 2), (at 3) ... of box (at 1), put in a new box of it round them all (a shut one
            ;; counted as its token's size), each where it was in the room.
            ((and (string=? kind "g") there (< (extract b #:to) 0) (pair? ws) (pair? (cdr ws)) (pair? (cdr (cdr ws))))
             (let* ((ids (loop go spin ((l strings (cdr (cdr ws)))) ints (if (null? l) nil (cons (number (car l)) (go (cdr l))))))
                    (member (lambda ((k int)) (loop go spin ((l ints ids)) bool (cond ((null? l) #f) ((= (car l) k) #t) (else (go (cdr l)))))))
                    (all-there (loop go spin ((l ints ids)) bool
                                 (cond ((null? l) #t)
                                       ((let ((f (find bs (car l)))) (and (not (null? f)) (= (extract (car f) #:parent) id))) (go (cdr l)))
                                       (else #f))))
                    (big 1000000000)
                    ;; The least corner and the greatest of them all.
                    (span (loop go spin ((l boxes bs) (x0 int big) (y0 int big) (z0 int big) (x1 int (- 0 big)) (y1 int (- 0 big)) (z1 int (- 0 big)))
                                (productof (#:x0 int) (#:y0 int) (#:z0 int) (#:x1 int) (#:y1 int) (#:z1 int))
                            (cond ((null? l) (product (#:x0 x0) (#:y0 y0) (#:z0 z0) (#:x1 x1) (#:y1 y1) (#:z1 z1)))
                                  ((member (extract (car l) #:id))
                                   (let* ((c (car l)) (o (extract c #:open))
                                          (w (if o (extract c #:w) 90)) (h (if o (extract c #:h) 90)) (d (if o (extract c #:d) 90)))
                                     (go (cdr l) (min x0 (extract c #:x)) (min y0 (extract c #:y)) (min z0 (extract c #:z))
                                         (max x1 (+ (extract c #:x) w)) (max y1 (+ (extract c #:y) h)) (max z1 (+ (extract c #:z) d)))))
                                  (else (go (cdr l) x0 y0 z0 x1 y1 z1)))))
                    (gx (- (extract span #:x0) 40)) (gy (- (extract span #:y0) 40)) (gz (- (extract span #:z0) 40)))
               (if (not all-there) same
                   (product (#:boxes (in-order
                                      (append (loop go spin ((l boxes bs)) boxes
                                                (cond ((null? l) nil)
                                                      ((member (extract (car l) #:id))
                                                       (let ((c (car l)))
                                                         (cons (box-but c next (- (extract c #:x) gx) (- (extract c #:y) gy) (- (extract c #:z) gz)
                                                                        (extract c #:w) (extract c #:h) (extract c #:d) (extract c #:open) (extract c #:title) (extract c #:text))
                                                               (go (cdr l)))))
                                                      (else (cons (car l) (go (cdr l))))))
                                              (list (product (#:id next) (#:parent id) (#:x gx) (#:y gy) (#:z gz)
                                                             (#:w (+ (- (extract span #:x1) (extract span #:x0)) 80))
                                                             (#:h (+ (- (extract span #:y1) (extract span #:y0)) 80))
                                                             (#:d (+ (- (extract span #:z1) (extract span #:z0)) 80))
                                                             (#:open #t) (#:title (string-append "group " (int->string next))) (#:text "")
                                                             (#:to -1) (#:rx 0) (#:ry 0) (#:rz 0))))))
                            (#:next (+ next 1))))))
            ;; Collapsed into its parent: what was in it is in its parent, each where it was in the room; its text
            ;; is added to its parent's; it goes, and every alias of it.
            ((and (string=? kind "x") there (> id 0) (< (extract b #:to) 0))
             (let* ((up (extract b #:parent))
                    (p (car (find bs up)))
                    (words-of (extract b #:text))
                    (p2 (box-but p (extract p #:parent) (extract p #:x) (extract p #:y) (extract p #:z) (extract p #:w) (extract p #:h) (extract p #:d)
                                 (extract p #:open) (extract p #:title)
                                 (cond ((string=? words-of "") (extract p #:text))
                                       ((string=? (extract p #:text) "") words-of)
                                       (else (string-append (extract p #:text) " " words-of))))))
               (to (in-order
                    (loop go spin ((l boxes bs)) boxes
                      (cond ((null? l) nil)
                            ((= (extract (car l) #:id) id) (go (cdr l)))
                            ((= (extract (car l) #:to) id) (go (cdr l)))
                            ((= (extract (car l) #:id) up) (cons p2 (go (cdr l))))
                            ((= (extract (car l) #:parent) id)
                             (let ((c (car l)))
                               (cons (box-but c up (+ (extract c #:x) (extract b #:x)) (+ (extract c #:y) (extract b #:y)) (+ (extract c #:z) (extract b #:z))
                                              (extract c #:w) (extract c #:h) (extract c #:d) (extract c #:open) (extract c #:title) (extract c #:text))
                                     (go (cdr l)))))
                            (else (cons (car l) (go (cdr l))))))))))
            ((and (string=? kind "d") there (> id 0))
             (to (loop go spin ((l boxes bs)) boxes
                   (cond ((null? l) nil)
                         ((within? bs (extract (car l) #:id) id) (go (cdr l)))
                         ((and (>= (extract (car l) #:to) 0) (within? bs (extract (car l) #:to) id)) (go (cdr l)))
                         (else (cons (car l) (go (cdr l))))))))
            (else same)))))

;;; ------------------------------------------------------------ the server

"An agent: a page open (its connection), its name, and the box it has chosen."
(define-type agent (productof (#:conn int) (#:name string) (#:chosen int)))
(define-type agents (listof agent acyclic))
(define-type vault
  (productof (#:server server) (#:sockets ints) (#:boxes boxes) (#:next int) (#:version int)
             (#:undo (listof boxes acyclic)) (#:redo (listof boxes acyclic)) (#:agents agents)))

(define* agents-json (subr spin (agents int) string)
  (lambda (as you)
    (apply string-append
           (append (list "{\"t\":\"agents\",\"you\":" (int->string you) ",\"agents\":[")
                   (loop go spin ((l agents as) (first bool #t)) strings
                     (if (null? l) nil
                         (cons (string-append (if first "" ",") "{\"id\":" (int->string (extract (car l) #:conn)) ",\"name\":" (json-string (extract (car l) #:name))
                                              ",\"chosen\":" (int->string (extract (car l) #:chosen)) "}")
                               (go (cdr l) #f))))
                   (list "]}")))))
"`as` with the agent of connection `conn` made (name, chosen): `name` \"\" keeps its name, `chosen` -1 its choice."
(define* agent-set (subr spin (agents int string int) agents)
  (lambda (as conn name chosen)
    (cond ((null? as) nil)
          ((= (extract (car as) #:conn) conn)
           (cons (product (#:conn conn) (#:name (if (string=? name "") (extract (car as) #:name) name))
                          (#:chosen (if (< chosen 0) (extract (car as) #:chosen) chosen)))
                 (cdr as)))
          (else (cons (car as) (agent-set (cdr as) conn name chosen))))))
(define* agent-gone (subr spin (agents int) agents)
  (lambda (as conn) (cond ((null? as) nil) ((= (extract (car as) #:conn) conn) (cdr as)) (else (cons (car as) (agent-gone (cdr as) conn))))))

(define* option (subr spin (string strings) string)
  (lambda (name as)
    (cond ((or (null? as) (null? (cdr as))) "")
          ((string=? (car as) name) (car (cdr as)))
          (else (option name (cdr as))))))
"`as` after its options (`--name value` pairs): the file, or none."
(define* file-of (subr spin (strings) string)
  (lambda (as)
    (cond ((null? as) "")
          ((and (> (string-length (car as)) 2) (string=? (substring (car as) 0 2) "--")) (if (null? (cdr as)) "" (file-of (cdr (cdr as)))))
          (else (car as)))))

(define* file-text (subr (maxeff (io fs-read) spin) (string) string)
  (lambda (f)
    (tagcase (read-file f)
      (#:data d (tagcase (bytes->utf8 d) (#:text u (utf8->string u)) (else y "")))
      (#:failed e ""))))
(define* save! (subr (maxeff (io fs-write) (alloc @v) (read @v) spin) (string boxes) unit)
  (lambda (file bs)
    (if (string=? file "") #u
        (tagcase (write-file file (the (bytevectorof @v) (utf8->bytes (string->utf8 (world-text bs))))) (#:done u #u) (#:failed e #u)))))

(define* without (subr spin (ints int) ints)
  (lambda (l x) (cond ((null? l) nil) ((= (car l) x) (cdr l)) (else (cons (car l) (without (cdr l) x))))))
(define* count (subr spin ((listof boxes acyclic)) int)
  (lambda (l) (if (null? l) 0 (+ 1 (count (cdr l))))))
(define* first-of (subr spin ((listof boxes acyclic) int) (listof boxes acyclic))
  (lambda (l k) (if (or (null? l) (<= k 0)) nil (cons (car l) (first-of (cdr l) (- k 1))))))
(define* next-id (subr spin (boxes) int)
  (lambda (bs) (loop go spin ((l boxes bs) (m int 0)) int (if (null? l) (+ m 1) (go (cdr l) (max m (extract (car l) #:id)))))))

(define* main (subr main-eff () int)
  (lambda ()
    (let* ((as (loop go main-eff ((l (listof string @a) (the (listof string @a) (args)))) strings
                 (if (null? l) nil (cons (car l) (go (cdr l))))))
           (port (let ((v (string->integer (option "--port" as) 10))) (typecase v (int k k) (else z 0))))
           (page (option "--page" as))
           (told (option "--outline" as))
           (file (file-of as))
           (say (lambda ((s string)) (tagcase (write-out s) (#:done u #u) (#:failed e #u)))))
      (cond ((not (string=? told "")) (begin (say (outline (text-world (file-text told)))) 0))
            ((string=? page "")
             (begin (write-err "usage: vault.fx -- [--port N] [--host NAME] --relay RELAY --page PAGE [FILE]   or   --outline FILE\n") 2))
            (else
             (tagcase (start (option "--relay" as) port)
               (#:failed why (begin (write-err (string-append "vault: " why "\n")) 1))
               (#:server s0
                 (let* ((token (extract s0 #:token))
                        (value-in query-value)
                        (allow? (lambda ((r request)) (string=? (value-in (extract r #:query) "t") token)))
                        (boxes0 (if (string=? file "") (list the-world) (text-world (file-text file))))
                        (json (lambda ((v vault)) (world-json (extract v #:boxes) (extract v #:version) (count (extract v #:undo)) (count (extract v #:redo)) file)))
                        (tell-all! (lambda ((v vault))
                                     (let ((j (json v)))
                                       (loop go main-eff ((l ints (extract v #:sockets))) unit
                                         (if (null? l) #u (begin (send! (extract v #:server) (car l) j) (go (cdr l))))))))
                        (vault-of (lambda ((v vault) (s server) (sockets ints) (bs boxes) (next int) (version int) (undo (listof boxes acyclic)) (redo (listof boxes acyclic)))
                                    (product (#:server s) (#:sockets sockets) (#:boxes bs) (#:next next) (#:version version) (#:undo undo) (#:redo redo)
                                             (#:agents (extract v #:agents)))))
                        (with-agents (lambda ((v vault) (as agents))
                                       (product (#:server (extract v #:server)) (#:sockets (extract v #:sockets)) (#:boxes (extract v #:boxes))
                                                (#:next (extract v #:next)) (#:version (extract v #:version)) (#:undo (extract v #:undo))
                                                (#:redo (extract v #:redo)) (#:agents as))))
                        ;; Every page told who is here and what each has chosen (and which of them it is).
                        (tell-agents! (lambda ((v vault))
                                        (loop go main-eff ((l ints (extract v #:sockets))) unit
                                          (if (null? l) #u
                                              (begin (send! (extract v #:server) (car l) (agents-json (extract v #:agents) (car l))) (go (cdr l))))))))
                   (begin
                     (say (string-append "http://" (if (string=? (option "--host" as) "") "127.0.0.1" (option "--host" as)) ":"
                                         (int->string (extract s0 #:port)) "/?t=" token "\n"))
                     (loop serve main-eff ((v vault (product (#:server s0) (#:sockets (the ints nil)) (#:boxes boxes0) (#:next (next-id boxes0)) (#:version 0)
                                                             (#:undo (the (listof boxes acyclic) nil)) (#:redo (the (listof boxes acyclic) nil))
                                                             (#:agents (the agents nil)))))
                           int
                       (begin
                         (pselect ((process-news) p #u)
                                  ((sleep-until (i64+ (clock) (int->i64 1000000000))) u #u))
                         (let* ((polled (poll (extract v #:server) allow?))
                                (v (vault-of v (extract polled #:server) (extract v #:sockets) (extract v #:boxes) (extract v #:next) (extract v #:version)
                                             (extract v #:undo) (extract v #:redo))))
                           (loop each main-eff ((evs events (extract polled #:events)) (v vault v)) int
                             (if (null? evs) (serve v)
                                 (let ((s (extract v #:server)))
                                   (tagcase (car evs)
                                     (#:request q
                                       (let ((id (extract q #:conn)) (req (extract q #:request)))
                                         (begin
                                           (cond ((not (string=? (extract req #:method) "GET")) (respond! s id 405 "text/plain" "GET only"))
                                                 ((string=? (extract req #:path) "/favicon.ico") (respond! s id 204 "image/x-icon" ""))
                                                 ;; three.js (front/viewer), the same for all: asked for without the token.
                                                 ((not (string=? (viewer-file (extract req #:path)) ""))
                                                  (let ((f (string-append "../front/viewer/" (viewer-file (extract req #:path)))))
                                                    (tagcase (file-info f)
                                                      (#:info i (respond-file! s id "text/javascript; charset=utf-8" f (extract i #:size)))
                                                      (#:failed e (respond! s id 404 "text/plain" "that file is not there")))))
                                                 ((not (allow? req)) (respond! s id 403 "text/plain" "This address needs the token vault printed (?t=...)."))
                                                 ((string=? (extract req #:path) "/") (respond! s id 200 "text/html; charset=utf-8" (file-text page)))
                                                 (else (respond! s id 404 "text/plain" "not found")))
                                           (each (cdr evs) v))))
                                     (#:opened q
                                       (let* ((conn (extract q #:conn))
                                              (v (vault-of v s (cons conn (extract v #:sockets)) (extract v #:boxes) (extract v #:next)
                                                           (extract v #:version) (extract v #:undo) (extract v #:redo)))
                                              (v (with-agents v (append (extract v #:agents)
                                                                        (list (product (#:conn conn) (#:name (string-append "agent " (int->string conn))) (#:chosen 0)))))))
                                         (begin (send! s conn (json v)) (tell-agents! v) (each (cdr evs) v))))
                                     (#:closed id
                                       (let ((v (with-agents (vault-of v s (without (extract v #:sockets) id) (extract v #:boxes) (extract v #:next) (extract v #:version)
                                                                       (extract v #:undo) (extract v #:redo))
                                                             (agent-gone (extract v #:agents) id))))
                                         (begin (tell-agents! v) (each (cdr evs) v))))
                                     (#:message m
                                       (let ((text (extract m #:text)) (bs (extract v #:boxes)))
                                         (cond ((string=? text "q")
                                                (begin (loop go main-eff ((l ints (extract v #:sockets))) unit
                                                         (if (null? l) #u (begin (send! s (car l) "{\"t\":\"bye\"}") (go (cdr l)))))
                                                       (sleep-until (i64+ (clock) (int->i64 100000000)))
                                                       (stop! s)
                                                       0))
                                               ;; An agent's name, and what it has chosen: told to all, and no change to the world.
                                               ((and (> (string-length text) 2) (string=? (substring text 0 2) "i "))
                                                (let ((v (with-agents v (agent-set (extract v #:agents) (extract m #:conn)
                                                                                   (unpercent (substring text 2 (string-length text))) -1))))
                                                  (begin (tell-agents! v) (each (cdr evs) v))))
                                               ((and (> (string-length text) 2) (string=? (substring text 0 2) "c "))
                                                (let ((v (with-agents v (agent-set (extract v #:agents) (extract m #:conn) ""
                                                                                   (max 0 (number (substring text 2 (string-length text))))))))
                                                  (begin (tell-agents! v) (each (cdr evs) v))))
                                               ((string=? text "u")
                                                (if (null? (extract v #:undo)) (each (cdr evs) v)
                                                    (let ((v (vault-of v s (extract v #:sockets) (car (extract v #:undo)) (extract v #:next) (+ (extract v #:version) 1)
                                                                       (cdr (extract v #:undo)) (cons bs (extract v #:redo)))))
                                                      (begin (save! file (extract v #:boxes)) (tell-all! v) (each (cdr evs) v)))))
                                               ((string=? text "r")
                                                (if (null? (extract v #:redo)) (each (cdr evs) v)
                                                    (let ((v (vault-of v s (extract v #:sockets) (car (extract v #:redo)) (extract v #:next) (+ (extract v #:version) 1)
                                                                       (cons bs (extract v #:undo)) (cdr (extract v #:redo)))))
                                                      (begin (save! file (extract v #:boxes)) (tell-all! v) (each (cdr evs) v)))))
                                               (else
                                                (let* ((c (apply-message bs (extract v #:next) text))
                                                       (new (extract c #:boxes)))
                                                  ;; The same list: nothing was changed (or what was asked could not be).
                                                  (if (eq? new bs) (each (cdr evs) v)
                                                      (let ((v (vault-of v s (extract v #:sockets) new (extract c #:next) (+ (extract v #:version) 1)
                                                                         (first-of (cons bs (extract v #:undo)) 200) (the (listof boxes acyclic) nil))))
                                                        (begin (save! file new) (tell-all! v) (each (cdr evs) v)))))))))))))))))))))))))

(exit (main))
