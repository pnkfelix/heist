;;; trace.fx: blueprint's traces: an algorithm's steps, each the cells it
;;; works on as a row, with the places it points at and the stretches it
;;; has marked. A program makes the rows as it runs, and the trace is them
;;; down the page.
;;;
;;;   (trace-svg "Binary search for 23"
;;;     (list (row "start"   cells (list (pointer "lo" 0) (pointer "hi" 7)))
;;;           (row "23 > 12" cells (list (pointer "lo" 4) (pointer "hi" 7) (shade 0 3 dim)))
;;;           (row "found"   cells (list (pointer "mid" 5) (shade 5 5 good)))))
;;;
;;; is the trace's SVG, a string (svg.fx's `show!` prints it for the editor
;;; to draw; `save!` writes a file). A row's cells are strings (`numbers`
;;; makes them of integers); its marks are `pointer` (a name under a cell)
;;; and `shade` (the cells from one to another, in a tone: `accent`,
;;; `good`, `warn`, `dim`). Cells are numbered from 0, over the first row.
;;;
;;; A module file of no state: (define trace (load-module "blueprint/trace.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define svg (load-module "svg.fx"))
      (import svg ink line-colour accent-fill good-fill warn-fill dim-fill text-size small-size text-width
              rect text arrow-head svg-doc))
(hide (define svg-accent string (with svg accent)))

(define-type mark
  (sumof (#:pointer (productof (#:name string) (#:at int)))
         (#:shade (productof (#:from int) (#:to int) (#:tone int)))))
(define-type marks (listof mark acyclic))
(define-type names (listof string acyclic))
(define-type ints (listof int acyclic))
(define-type state-row (productof (#:caption string) (#:cells names) (#:marks marks)))
(define-type state-rows (listof state-row acyclic))

"The tones a stretch of cells may have."
(define accent int 1)
(define good int 2)
(define warn int 3)
(define dim int 4)

"Name `name` under cell `at`."
(define pointer (subr pure (string int) mark) (lambda (name at) (sum #:pointer (product (#:name name) (#:at at)))))
"The cells from `from` to `to` (both included), in tone `tone`."
(define shade (subr pure (int int int) mark) (lambda (from to tone) (sum #:shade (product (#:from from) (#:to to) (#:tone tone)))))
"A step: its caption, its cells, its marks."
(define row (subr pure (string names marks) state-row)
  (lambda (caption cells marks) (product (#:caption caption) (#:cells cells) (#:marks marks))))
"Integers as cells."
(define numbers (subr spin (ints) names)
  (lambda (l) (loop go spin ((l ints l)) names (if (null? l) nil (cons (int->string (car l)) (go (cdr l)))))))

"The names that point at cell `i`, with commas between."
(hide (define pointing (subr spin (marks int) string)
  (lambda (ms i)
    (loop go spin ((ms marks ms) (acc string "")) string
      (if (null? ms) acc
          (go (cdr ms)
              (tagcase (car ms)
                (#:pointer p (if (= (extract p #:at) i)
                                 (if (string=? acc "") (extract p #:name) (string-append acc "," (extract p #:name)))
                                 acc))
                (#:shade s acc))))))))

"The tone of cell `i`: the last shade over it; 0 if none."
(hide (define tone-at (subr spin (marks int) int)
  (lambda (ms i)
    (loop go spin ((ms marks ms) (t int 0)) int
      (if (null? ms) t
          (go (cdr ms)
              (tagcase (car ms)
                (#:pointer p t)
                (#:shade s (if (and (>= i (extract s #:from)) (<= i (extract s #:to))) (extract s #:tone) t)))))))))

(hide (define has-pointer (subr spin (marks) bool)
  (lambda (ms)
    (loop go spin ((ms marks ms)) bool
      (if (null? ms) #f (tagcase (car ms) (#:pointer p #t) (#:shade s (go (cdr ms)))))))))

(hide (define fill-of (subr pure (int) string)
  (lambda (t) (cond ((= t 1) accent-fill) ((= t 2) good-fill) ((= t 3) warn-fill) ((= t 4) dim-fill) (else "#ffffff")))))

"The trace's SVG: `title` (none if empty), the rows in order."
(define trace-svg (subr spin (string state-rows) string)
  (lambda (title rs)
    (let* ((widest (lambda ((pick (subr spin (state-row) int)))
                     (loop go spin ((rs state-rows rs) (w int 0)) int (if (null? rs) w (go (cdr rs) (max w (pick (car rs))))))))
           (cell-w (max 32 (+ 14 (widest (lambda ((r state-row))
                                           (loop go spin ((c names (extract r #:cells)) (w int 0)) int
                                             (if (null? c) w (go (cdr c) (max w (text-width (car c) text-size))))))))))
           (cell-h 26)
           (caption-w (widest (lambda ((r state-row)) (text-width (extract r #:caption) text-size))))
           (pointer-w (widest (lambda ((r state-row))
                                (loop go spin ((i int 0) (w int 0)) int
                                  (if (>= i (length (extract r #:cells))) w
                                      (go (+ i 1) (max w (text-width (pointing (extract r #:marks) i) small-size))))))))
           (longest (widest (lambda ((r state-row)) (length (extract r #:cells)))))
           (over (max 0 (quotient (- pointer-w cell-w) 2)))
           (x0 (+ 16 (max over (if (= caption-w 0) 0 (+ caption-w 12)))))
           (width (+ (+ x0 (* longest cell-w)) (+ 16 over)))
           (top (if (string=? title "") 14 44))
           (indexes (loop go spin ((i int 0) (acc string "")) string
                      (if (>= i longest) acc
                          (go (+ i 1) (string-append acc (text (+ (+ x0 (* i cell-w)) (quotient cell-w 2)) (+ top 10)
                                                               "middle" small-size line-colour (int->string i)))))))
           (d (loop go spin ((rs state-rows rs) (y int (+ top 16)) (acc string "")) (productof (#:svg string) (#:y int))
                (if (null? rs) (product (#:svg acc) (#:y y))
                    (let* ((r (car rs)) (ms (extract r #:marks))
                           (cells (loop cell spin ((c names (extract r #:cells)) (i int 0) (acc string "")) string
                                    (if (null? c) acc
                                        (let* ((x (+ x0 (* i cell-w))) (mid (+ x (quotient cell-w 2)))
                                               (t (tone-at ms i)) (who (pointing ms i)))
                                          (cell (cdr c) (+ i 1)
                                                (string-append acc
                                                  (rect x y cell-w cell-h 0 (fill-of t) ink)
                                                  (text mid (+ y 18) "middle" text-size (if (= t 4) line-colour ink) (car c))
                                                  (if (string=? who "") ""
                                                      (string-append (arrow-head mid (+ y (+ cell-h 2)) 0 -1 svg-accent #f)
                                                                     (text mid (+ y (+ cell-h 24)) "middle" small-size svg-accent who))))))))))
                      (go (cdr rs) (+ y (+ cell-h (if (has-pointer ms) 40 12)))
                          (string-append acc (text (- x0 12) (+ y 18) "end" text-size ink (extract r #:caption)) cells)))))))
      (svg-doc width (+ (extract d #:y) 6)
               (string-append (if (string=? title "") "" (text 16 28 "start" (+ text-size 1) ink title))
                              indexes (extract d #:svg))))))
