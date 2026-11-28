;;; sequence.fx: blueprint's message sequence charts: who says what to
;;; whom, in order, down the page.
;;;
;;;   (sequence-chart "A key, typed in the page"
;;;     ((page "page") (relay "relay.py") (ed "editor"))
;;;     (message page relay "k 61")
;;;     (message relay ed "D 3 6b203631")
;;;     (note ed "the frame's turn")
;;;     (reply ed page "screen"))
;;;
;;; is the chart's SVG, a string (svg.fx's `show!` prints it for the editor
;;; to draw; `save!` writes a file). The names are variables, each bound to
;;; its participant, so a name mistyped in a step is refused when checked.
;;; The steps are expressions, of type `step`, so a program may compute
;;; them: `(sequence-svg title participants steps)` is the same chart from
;;; lists. A participant is known by its label; one a step names that the
;;; list lacks is added after those listed.
;;;
;;; The steps: `message` (a call: solid, a filled head), `reply` (dashed),
;;; `signal` (one that waits for no answer: an open head), `note` (words
;;; over a participant), `divider` (a line across, with words). A message
;;; from a participant to itself turns back.
;;;
;;; A module file of no state: (define seq (load-module "blueprint/sequence.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define svg (load-module "svg.fx"))
      (import svg ink line-colour box-fill warn warn-fill text-size text-width rect line path text label arrow-head svg-doc))

(define-type step
  (sumof (#:message (productof (#:from string) (#:to string) (#:text string) (#:kind int)))
         (#:note (productof (#:over string) (#:text string)))
         (#:divider string)))
(define-type steps (listof step acyclic))
(define-type names (listof string acyclic))
(hide (define-type ints (listof int acyclic)))
(hide (define-type drawn (productof (#:svg string) (#:y int))))

"A call from `a` to `b`, saying `t`."
(define message (subr pure (string string string) step)
  (lambda (a b t) (sum #:message (product (#:from a) (#:to b) (#:text t) (#:kind 0)))))
"An answer from `a` to `b`."
(define reply (subr pure (string string string) step)
  (lambda (a b t) (sum #:message (product (#:from a) (#:to b) (#:text t) (#:kind 1)))))
"A message from `a` to `b` that waits for no answer."
(define signal (subr pure (string string string) step)
  (lambda (a b t) (sum #:message (product (#:from a) (#:to b) (#:text t) (#:kind 2)))))
"Words `t` over participant `a`."
(define note (subr pure (string string) step)
  (lambda (a t) (sum #:note (product (#:over a) (#:text t)))))
"A line across the chart, with words `t`."
(define divider (subr pure (string) step) (lambda (t) (sum #:divider t)))

(hide (define index-of (subr spin (names string) int)
  (lambda (ns s)
    (loop go spin ((ns names ns) (i int 0)) int
      (cond ((null? ns) -1) ((string=? (car ns) s) i) (else (go (cdr ns) (+ i 1))))))))
(hide (define with-name (subr spin (names string) names)
  (lambda (ns s) (if (>= (index-of ns s) 0) ns (append ns (list s))))))
(hide (define nth (subr spin (ints int) int)
  (lambda (l i) (cond ((null? l) 0) ((= i 0) (car l)) (else (nth (cdr l) (- i 1)))))))

"The participants: those listed, then those only the steps name."
(hide (define all-names (subr spin (names steps) names)
  (lambda (ns ss)
    (loop go spin ((ns names ns) (ss steps ss)) names
      (if (null? ss) ns
          (go (tagcase (car ss)
                (#:message m (with-name (with-name ns (extract m #:from)) (extract m #:to)))
                (#:note k (with-name ns (extract k #:over)))
                (#:divider t ns))
              (cdr ss)))))))

(hide (define box-width (subr pure (string) int) (lambda (s) (+ (text-width s text-size) 20))))

"Gaps `gaps` (between each participant and the next), those from `lo` to
`hi` made wider, evenly, if together they are less than `need`."
(hide (define widen (subr spin (ints int int int) ints)
  (lambda (gaps lo hi need)
    (let* ((have (loop go spin ((i int lo) (total int 0)) int (if (>= i hi) total (go (+ i 1) (+ total (nth gaps i))))))
           (k (- hi lo))
           (more (if (>= have need) 0 (quotient (+ (- need have) (- k 1)) k))))
      (if (= more 0) gaps
          (loop go spin ((g ints gaps) (i int 0)) ints
            (if (null? g) nil
                (cons (if (and (>= i lo) (< i hi)) (+ (car g) more) (car g)) (go (cdr g) (+ i 1))))))))))

"The gaps: room for the boxes, then for each message's words."
(hide (define gaps-of (subr spin (names steps) ints)
  (lambda (ns ss)
    (let ((count (length ns))
          (first (loop go spin ((ns names ns)) ints
                   (if (or (null? ns) (null? (cdr ns))) nil
                       (cons (max 110 (+ (quotient (+ (box-width (car ns)) (box-width (car (cdr ns)))) 2) 20))
                             (go (cdr ns)))))))
      (loop go spin ((g ints first) (ss steps ss)) ints
        (if (null? ss) g
            (go (tagcase (car ss)
                  (#:message m
                    (let ((i (index-of ns (extract m #:from))) (j (index-of ns (extract m #:to)))
                          (w (text-width (extract m #:text) text-size)))
                      (cond ((not (= i j)) (widen g (min i j) (max i j) (+ w 28)))
                            ((< i (- count 1)) (widen g i (+ i 1) (+ w 56)))
                            (else g))))
                  (#:note k g)
                  (#:divider t g))
                (cdr ss))))))))

"The room at each side: half the widest box or note; at the right, also a
message the last participant sends itself."
(hide (define margins (subr spin (names steps) (productof (#:left int) (#:right int)))
  (lambda (ns ss)
    (let* ((last (- (length ns) 1))
           (boxes (loop go spin ((ns names ns) (w int 0)) int (if (null? ns) w (go (cdr ns) (max w (box-width (car ns)))))))
           (notes (loop go spin ((ss steps ss) (w int 0)) int
                    (if (null? ss) w
                        (go (cdr ss) (tagcase (car ss)
                                       (#:message m w)
                                       (#:note k (max w (+ (text-width (extract k #:text) text-size) 16)))
                                       (#:divider t w))))))
           (selves (loop go spin ((ss steps ss) (w int 0)) int
                     (if (null? ss) w
                         (go (cdr ss) (tagcase (car ss)
                                        (#:message m
                                          (if (and (= (index-of ns (extract m #:from)) last) (= (index-of ns (extract m #:to)) last))
                                              (max w (+ (text-width (extract m #:text) text-size) 44))
                                              w))
                                        (#:note k w)
                                        (#:divider t w))))))
           (half (quotient (max boxes notes) 2)))
      (product (#:left (+ 16 half)) (#:right (+ 16 (max half selves))))))))

"The chart's SVG: `title` (none if empty), the participants in order, the
steps in order."
(define sequence-svg (subr spin (string names steps) string)
  (lambda (title listed ss)
    (let* ((ns (all-names listed ss))
           (gaps (gaps-of ns ss))
           (m (margins ns ss))
           (xs (loop go spin ((x int (extract m #:left)) (g ints gaps) (ns names ns)) ints
                 (if (null? ns) nil (cons x (go (+ x (if (null? g) 0 (car g))) (if (null? g) nil (cdr g)) (cdr ns))))))
           (count (length ns))
           (width (+ (if (= count 0) (extract m #:left) (nth xs (- count 1))) (extract m #:right)))
           (top (if (string=? title "") 14 44))
           (at (lambda ((name string)) (nth xs (index-of ns name))))
           (d (loop go spin ((ss steps ss) (y int (+ top 34)) (acc string "")) drawn
                (if (null? ss) (product (#:svg acc) (#:y y))
                    (tagcase (car ss)
                      (#:message m
                        (let* ((x1 (at (extract m #:from))) (x2 (at (extract m #:to)))
                               (kind (extract m #:kind)) (t (extract m #:text)))
                          (if (= x1 x2)
                              (go (cdr ss) (+ y 40)
                                  (string-append acc
                                    (path (string-append "M" (int->string x1) " " (int->string (+ y 10)) " H" (int->string (+ x1 28))
                                                         " V" (int->string (+ y 28)) " H" (int->string (+ x1 2)))
                                          ink (= kind 1))
                                    (arrow-head x1 (+ y 28) -1 0 ink (not (= kind 0)))
                                    (text (+ x1 36) (+ y 23) "start" text-size ink t)))
                              (go (cdr ss) (+ y 34)
                                  (string-append acc
                                    (line x1 (+ y 22) x2 (+ y 22) ink (= kind 1))
                                    (arrow-head x2 (+ y 22) (- x2 x1) 0 ink (not (= kind 0)))
                                    (text (quotient (+ x1 x2) 2) (+ y 15) "middle" text-size ink t))))))
                      (#:note k
                        (let* ((x (at (extract k #:over))) (t (extract k #:text))
                               (w (+ (text-width t text-size) 16)))
                          (go (cdr ss) (+ y 36)
                              (string-append acc (rect (- x (quotient w 2)) (+ y 4) w 24 3 warn-fill warn)
                                             (text x (+ y 21) "middle" text-size ink t)))))
                      (#:divider t
                        (go (cdr ss) (+ y 32)
                            (string-append acc (line 8 (+ y 16) (- width 8) (+ y 16) line-colour #t)
                                           (label (quotient width 2) (+ y 20) text-size line-colour t))))))))
           (end (+ (extract d #:y) 6))
           (heads (loop go spin ((ns names ns) (xs ints xs) (acc string "")) string
                    (if (null? ns) acc
                        (let* ((x (car xs)) (w (box-width (car ns))))
                          (go (cdr ns) (cdr xs)
                              (string-append acc
                                (line x (+ top 28) x end line-colour #t)
                                (rect (- x (quotient w 2)) top w 28 4 box-fill ink)
                                (text x (+ top 19) "middle" text-size ink (car ns)))))))))
      (svg-doc width (+ end 14)
               (string-append (if (string=? title "") "" (text 16 28 "start" (+ text-size 1) ink title))
                              heads (extract d #:svg))))))

"`(sequence-chart title ((name label) ...) step ...)`: the chart's SVG,
each `name` a variable the steps use for the participant labelled
`label`."
(define-syntax sequence-chart
  (syntax-rules
    ((_ title ((x label) ...) step ...)
     (let ((x label) ...) (sequence-svg title (list x ...) (list step ...))))))
