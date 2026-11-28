;;; svg.fx: blueprint's drawing: the pieces of an SVG image, as strings, and
;;; the ways out of a program for one (its tagged literal, `#Lsvg"…"`, which
;;; Heist's editor draws where it stands; a file).
;;;
;;; Coordinates are whole pixels. Text is one monospaced face, so that its
;;; width is known without a font: `text-width` (0.6 of its size a
;;; character). A drawing is on a light panel of its own (`svg-doc`), so
;;; that it reads the same on a dark screen and a light one.
;;;
;;; A module file of no state: (define svg (load-module "blueprint/svg.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-literals (load-module "../kit/literals.fx"))
      (import kit-literals literal-written))

"The colours: ink (text, strokes), line (lighter strokes), panel (the
ground), box (a shape's fill), and the tones a mark may have."
(define ink string "#1f2430")
(define line-colour string "#5b6270")
(define panel string "#fbfbf8")
(define box-fill string "#eef1f6")
(define accent string "#2f5fd0")
(define accent-fill string "#dfe8fb")
(define good string "#2e7d32")
(define good-fill string "#dff1e0")
(define warn string "#a15c00")
(define warn-fill string "#fbecd0")
(define dim-fill string "#e4e6ea")

"The size of ordinary text, and of small text."
(define text-size int 13)
(define small-size int 10)

(hide (define n (subr pure (int) string) (lambda (k) (int->string k))))

"`s` with the characters XML reads as markup written as entities."
(define xml-escape (subr spin (string) string)
  (lambda (s)
    (let ((len (string-length s)))
      (loop go spin ((i int 0) (from int 0) (acc string "")) string
        (if (>= i len) (string-append acc (substring s from len))
            (let* ((c (string-ref s i))
                   (r (cond ((char=? c #\<) "&lt;") ((char=? c #\>) "&gt;") ((char=? c #\&) "&amp;")
                            ((char=? c #\") "&quot;") (else ""))))
              (if (string=? r "") (go (+ i 1) from acc)
                  (go (+ i 1) (+ i 1) (string-append acc (substring s from i) r)))))))))

"The width of `s` drawn at size `size`, in pixels, rounded up."
(define text-width (subr pure (string int) int)
  (lambda (s size) (quotient (+ (* (* (string-length s) size) 6) 9) 10)))

"The greatest whole number whose square is at most `k` (0 for k < 1)."
(define isqrt (subr spin (int) int)
  (lambda (k)
    (if (< k 1) 0
        (loop go spin ((x int k)) int
          (let ((y (quotient (+ x (quotient k x)) 2)))
            (if (>= y x) x (go y)))))))

"A rectangle: its corner, size, corner radius, fill and stroke."
(define rect (subr pure (int int int int int string string) string)
  (lambda (x y w h r fill stroke)
    (string-append "<rect x=\"" (n x) "\" y=\"" (n y) "\" width=\"" (n w) "\" height=\"" (n h)
                   "\" rx=\"" (n r) "\" fill=\"" fill "\" stroke=\"" stroke "\"/>")))

"A line between two points, dashed or not."
(define line (subr pure (int int int int string bool) string)
  (lambda (x1 y1 x2 y2 stroke dashed)
    (string-append "<line x1=\"" (n x1) "\" y1=\"" (n y1) "\" x2=\"" (n x2) "\" y2=\"" (n y2)
                   "\" stroke=\"" stroke "\"" (if dashed " stroke-dasharray=\"5 4\"" "") "/>")))

"A path (SVG's `d`), stroked and not filled, dashed or not."
(define path (subr pure (string string bool) string)
  (lambda (d stroke dashed)
    (string-append "<path d=\"" d "\" fill=\"none\" stroke=\"" stroke "\""
                   (if dashed " stroke-dasharray=\"5 4\"" "") "/>")))

"Text `s` at size `size`: its baseline at `y`, and at `x` its start
(`anchor` \"start\"), middle (\"middle\") or end (\"end\")."
(define text (subr spin (int int string int string string) string)
  (lambda (x y anchor size fill s)
    (string-append "<text x=\"" (n x) "\" y=\"" (n y) "\" text-anchor=\"" anchor "\" font-size=\"" (n size)
                   "\" fill=\"" fill "\">" (xml-escape s) "</text>")))

"Text `s` centred on `x`, on a patch of the panel's colour, so that a line
under it does not cross it."
(define label (subr spin (int int int string string) string)
  (lambda (x y size fill s)
    (if (string=? s "") ""
        (let ((w (+ (text-width s size) 6)))
          (string-append (rect (- x (quotient w 2)) (- y size) w (+ size 4) 2 panel "none")
                         (text x y "middle" size fill s))))))

"An arrow's head, its tip at (x, y), pointing the way (dx, dy) goes:
filled, or (`open`) two strokes."
(define arrow-head (subr spin (int int int int string bool) string)
  (lambda (x y dx dy colour open)
    (let* ((len (max 1 (isqrt (+ (* dx dx) (* dy dy)))))
           (ux (quotient (* dx 1000) len)) (uy (quotient (* dy 1000) len))
           (bx (- x (quotient (* ux 10) 1000))) (by (- y (quotient (* uy 10) 1000)))
           (px (quotient (* uy 4) 1000)) (py (quotient (* ux 4) 1000))
           (ax (- bx px)) (ay (+ by py)) (cx (+ bx px)) (cy (- by py)))
      (if open
          (string-append "<path d=\"M" (n ax) " " (n ay) " L" (n x) " " (n y) " L" (n cx) " " (n cy)
                         "\" fill=\"none\" stroke=\"" colour "\"/>")
          (string-append "<path d=\"M" (n ax) " " (n ay) " L" (n x) " " (n y) " L" (n cx) " " (n cy)
                         " Z\" fill=\"" colour "\" stroke=\"" colour "\"/>")))))

"An SVG image `w` by `h` of what `body` draws, on the panel."
(define svg-doc (subr pure (int int string) string)
  (lambda (w h body)
    (string-append "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" (n w) "\" height=\"" (n h)
                   "\" viewBox=\"0 0 " (n w) " " (n h)
                   "\" font-family=\"DejaVu Sans Mono, Menlo, Consolas, monospace\">"
                   (rect 0 0 w h 8 panel "#c9ccd3") body "</svg>")))

"SVG `svg` as its tagged literal, `#Lsvg\"…\"`: what a program prints for
Heist's editor to draw it."
(define svg-literal (subr pure (string) string)
  (lambda (svg) (literal-written "svg" svg)))

"`svg` shown: its literal written to the standard output, on a line."
(define show! (subr (io stdout) (string) unit)
  (lambda (svg) (tagcase (write-out (string-append (svg-literal svg) "\n")) (#:done u #u) (#:failed e #u))))

"`svg` written to file `path`: whether it was."
(define save! (subr (maxeff (io fs-write) (alloc @blueprint) (read @blueprint)) (string string) bool)
  (lambda (path svg)
    (tagcase (write-file path (the (bytevectorof @blueprint) (utf8->bytes (string->utf8 svg))))
      (#:done u #t)
      (#:failed e #f))))
