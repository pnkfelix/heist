;;; pure.fx: ring's pure graphs: vertices that are numbers and edges that
;;; are pairs of them, nothing written on either; drawn as dots and lines,
;;; so that the picture's shape is the graph's.
;;;
;;; The graphs are made as Knuth makes them (The Art of Computer
;;; Programming, volume 4A, section 7's introduction): the families
;;; (complete, path, cycle, complete bipartite, cube, Petersen's), and the
;;; algebra that makes graphs of graphs (complement, the sum that puts two
;;; side by side, join, line graph, and the Cartesian, direct, strong and
;;; lexicographic products). A product's vertex (u, v) is numbered
;;; u * (the second's vertices) + v.
;;;
;;; Three layouts. `on-circle`: the vertices in their order round a circle.
;;; `in-grid`: in rows of so many, which is a product's own shape. And
;;; `symmetric`, which looks for the graph's hidden turns: an automorphism
;;; (a renumbering that keeps every edge an edge and every non-edge not)
;;; whose cycles all have one length k, but for at most one vertex it
;;; leaves alone. Such a one can be drawn as a turn of the page by 1/k:
;;; each cycle is a regular k-gon about the centre, the vertex left alone
;;; at the centre. The search is by backtracking, a cycle at a time, each
;;; new image checked against all given so far. Every k from the most
;;; vertices down to 3 is tried, and every power of the turn found (the
;;; same cycles walked in another order: a pentagon, or its star); the
;;; cycles go on circles from the outside in, those with the shortest
;;; edges of their own outermost, each turned (by half steps) to where
;;; the fewest edges cross; the picture kept is the one of fewest
;;; crossings, the larger k if two tie. A graph with no such turn is laid
;;; out by distance (stress.fx).
;;;
;;; Places are tenths of a pixel (a regular polygon's corners are not on
;;; whole pixels), from any origin: `draw` moves them onto the page.
;;;
;;; A module file of no state: (define pure (load-module "ring/pure.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define svg (load-module "../blueprint/svg.fx"))
      (import svg svg-doc text ink line-colour text-size isqrt))
(hide (define solve (load-module "solve.fx"))
      (import solve (type constraint constraints)))
(hide (define stress (load-module "stress.fx"))
      (import stress settle))

(define-type ints (listof int acyclic))
"An edge: two vertices, the lower first."
(define-type link (productof (#:a int) (#:b int)))
(define-type links (listof link acyclic))
"A graph: vertices 0 to n-1, and its edges, each once, in order."
(define-type graph (productof (#:n int) (#:edges links)))
"Where each vertex is, in tenths of a pixel."
(define-type placing (productof (#:x ints) (#:y ints)))
(define-type turned (sumof (#:placed placing) (#:none unit)))

"Whether `i` and `j` are joined in `g`."
(define adjacent? (subr spin (graph int int) bool)
  (lambda (g i j)
    (let ((a (min i j)) (b (max i j)))
      (loop go spin ((es links (extract g #:edges))) bool
        (cond ((null? es) #f)
              ((and (= (extract (car es) #:a) a) (= (extract (car es) #:b) b)) #t)
              (else (go (cdr es))))))))

"The graph on `n` vertices in which i < j are joined where `joined?` says."
(define such (subr spin (int (subr spin (int int) bool)) graph)
  (lambda (n joined?)
    (product (#:n n)
             (#:edges (loop go spin ((i int (- n 2)) (j int (- n 1)) (acc links nil)) links
                        (cond ((< i 0) acc)
                              ((<= j i) (go (- i 1) (- n 1) acc))
                              (else (go i (- j 1) (if (joined? i j) (cons (product (#:a i) (#:b j)) acc) acc)))))))))

(hide (define member? (subr spin (int ints) bool)
  (lambda (k l) (loop go spin ((l ints l)) bool (cond ((null? l) #f) ((= (car l) k) #t) (else (go (cdr l))))))))
(hide (define at (subr spin (ints int) int)
  (lambda (l i) (loop go spin ((l ints l) (i int i)) int (cond ((null? l) 0) ((= i 0) (car l)) (else (go (cdr l) (- i 1))))))))
(hide (define count (subr spin (links) int)
  (lambda (l) (loop go spin ((l links l) (k int 0)) int (if (null? l) k (go (cdr l) (+ k 1)))))))

"How many edges `g` has."
(define size (subr spin (graph) int) (lambda (g) (count (extract g #:edges))))

"The graph on `n` vertices with the edges `pairs` (each two vertices, in
either order; one given twice, or from a vertex to itself, counts once or
not at all)."
(define graph-of (subr spin (int links) graph)
  (lambda (n pairs)
    (let ((given (product (#:n n) (#:edges pairs))))
      (such n (lambda ((i int) (j int))
                (loop go spin ((es links pairs)) bool
                  (cond ((null? es) #f)
                        ((and (= (min (extract (car es) #:a) (extract (car es) #:b)) i)
                              (= (max (extract (car es) #:a) (extract (car es) #:b)) j)) #t)
                        (else (go (cdr es))))))))))

"`g` with the edges `more` as well."
(define with-edges (subr spin (graph links) graph)
  (lambda (g more) (graph-of (extract g #:n) (append (extract g #:edges) more))))

;;; The families.

"K_n: every two joined."
(define complete (subr spin (int) graph) (lambda (n) (such n (lambda ((i int) (j int)) #t))))
"P_n: a path of `n` vertices."
(define path-graph (subr spin (int) graph) (lambda (n) (such n (lambda ((i int) (j int)) (= j (+ i 1))))))
"C_n: a cycle of `n` vertices."
(define cycle (subr spin (int) graph)
  (lambda (n) (such n (lambda ((i int) (j int)) (or (= j (+ i 1)) (and (= i 0) (= j (- n 1))))))))
"The circulant on `n` vertices: two joined where they are one of `steps` apart, round."
(define circulant (subr spin (int ints) graph)
  (lambda (n steps) (such n (lambda ((i int) (j int)) (or (member? (- j i) steps) (member? (- n (- j i)) steps))))))
"K_{m,n}: `m` vertices each joined to each of `n` others."
(define complete-bipartite (subr spin (int int) graph)
  (lambda (m n) (such (+ m n) (lambda ((i int) (j int)) (and (< i m) (>= j m))))))

;;; The algebra.

"The complement: joined where `g` has them not."
(define complement (subr spin (graph) graph)
  (lambda (g) (such (extract g #:n) (lambda ((i int) (j int)) (not (adjacent? g i j))))))

"`g` and `h` side by side (Knuth's sum): `h`'s vertices numbered after `g`'s."
(define beside (subr spin (graph graph) graph)
  (lambda (g h)
    (let ((m (extract g #:n)))
      (such (+ m (extract h #:n))
            (lambda ((i int) (j int))
              (cond ((< j m) (adjacent? g i j)) ((>= i m) (adjacent? h (- i m) (- j m))) (else #f)))))))

"The join: side by side, and each of `g` joined to each of `h`."
(define join (subr spin (graph graph) graph)
  (lambda (g h)
    (let ((m (extract g #:n)))
      (such (+ m (extract h #:n))
            (lambda ((i int) (j int))
              (cond ((< j m) (adjacent? g i j)) ((>= i m) (adjacent? h (- i m) (- j m))) (else #t)))))))

;; A product: (u, v) and (u', v') joined where `rule` says, given whether
;; u = u', u ~ u', v = v', v ~ v'.
(hide (define times (subr spin (graph graph (subr pure (bool bool bool bool) bool)) graph)
  (lambda (g h rule)
    (let ((m (extract h #:n)))
      (such (* (extract g #:n) m)
            (lambda ((i int) (j int))
              (let ((u (quotient i m)) (v (remainder i m)) (w (quotient j m)) (z (remainder j m)))
                (rule (= u w) (adjacent? g u w) (= v z) (adjacent? h v z)))))))))

"The Cartesian product: one coordinate the same, the other joined."
(define cartesian (subr spin (graph graph) graph)
  (lambda (g h) (times g h (lambda ((us bool) (uj bool) (vs bool) (vj bool)) (or (and us vj) (and uj vs))))))
"The direct product: both coordinates joined."
(define direct (subr spin (graph graph) graph)
  (lambda (g h) (times g h (lambda ((us bool) (uj bool) (vs bool) (vj bool)) (and uj vj)))))
"The strong product: the Cartesian's edges and the direct's."
(define strong (subr spin (graph graph) graph)
  (lambda (g h) (times g h (lambda ((us bool) (uj bool) (vs bool) (vj bool)) (or (and us vj) (and uj vs) (and uj vj))))))
"The lexicographic product: the first coordinates joined, or the same and the second joined."
(define lexicographic (subr spin (graph graph) graph)
  (lambda (g h) (times g h (lambda ((us bool) (uj bool) (vs bool) (vj bool)) (or uj (and us vj))))))

"The `d`-cube: the Cartesian product of `d` single edges; its vertices'
numbers differ in one bit where they are joined."
(define cube (subr spin (int) graph)
  (lambda (d) (loop go spin ((d int d) (g graph (complete 1))) graph (if (< d 1) g (go (- d 1) (cartesian g (complete 2)))))))

"The line graph: a vertex for each edge of `g` (in their order), two
joined where the edges share an end."
(define line-graph (subr spin (graph) graph)
  (lambda (g)
    (let* ((es (extract g #:edges))
           (end (lambda ((k int) (second bool))
                  (loop go spin ((l links es) (k int k)) int
                    (cond ((null? l) -1) ((= k 0) (if second (extract (car l) #:b) (extract (car l) #:a))) (else (go (cdr l) (- k 1))))))))
      (such (count es)
            (lambda ((i int) (j int))
              (let ((a (end i #f)) (b (end i #t)) (c (end j #f)) (d (end j #t)))
                (or (= a c) (= a d) (= b c) (= b d))))))))

"The Kneser graph: a vertex for each set of `k` out of `n` things (in the
order of the sets as binary numbers), two joined where the sets share nothing."
(define kneser (subr spin (int int) graph)
  (lambda (n k)
    (let* ((ones (lambda ((m int)) (loop go spin ((m int m) (c int 0)) int (if (= m 0) c (go (quotient m 2) (+ c (remainder m 2)))))))
           (apart (lambda ((a int) (b int))
                    (loop go spin ((a int a) (b int b)) bool
                      (cond ((or (= a 0) (= b 0)) #t)
                            ((and (= (remainder a 2) 1) (= (remainder b 2) 1)) #f)
                            (else (go (quotient a 2) (quotient b 2)))))))
           (top (loop go spin ((i int 0) (p int 1)) int (if (>= i n) p (go (+ i 1) (* p 2)))))
           (sets (loop go spin ((m int (- top 1)) (acc ints nil)) ints
                   (if (< m 0) acc (go (- m 1) (if (= (ones m) k) (cons m acc) acc)))))
           (many (loop go spin ((l ints sets) (c int 0)) int (if (null? l) c (go (cdr l) (+ c 1))))))
      (such many (lambda ((i int) (j int)) (apart (at sets i) (at sets j)))))))

"Petersen's graph: the pairs out of five things, two joined where they share nothing."
(define petersen (subr spin () graph) (lambda () (kneser 5 2)))

;;; Places.

;; `r` along x, and along y, at `h` half steps of `k` round from the top.
(hide (define pi f64 (f64-acos (f64-neg (int->f64 1)))))
(hide (define angle (subr pure (int int) f64)
  (lambda (h k) (f64- (f64/ (f64* pi (int->f64 h)) (int->f64 (max k 1))) (f64/ pi (int->f64 2))))))
(hide (define round-x (subr pure (int int int) int)
  (lambda (r h k) (f64->int (f64-round (f64* (int->f64 r) (f64-cos (angle h k))))))))
(hide (define round-y (subr pure (int int int) int)
  (lambda (r h k) (f64->int (f64-round (f64* (int->f64 r) (f64-sin (angle h k))))))))

(hide (define radius int 1500))

"The vertices in their order round a circle, the first at the top."
(define on-circle (subr spin (graph) placing)
  (lambda (g)
    (let ((n (extract g #:n)))
      (product (#:x (loop go spin ((i int (- n 1)) (acc ints nil)) ints
                      (if (< i 0) acc (go (- i 1) (cons (if (< n 2) 0 (round-x radius (* 2 i) n)) acc)))))
               (#:y (loop go spin ((i int (- n 1)) (acc ints nil)) ints
                      (if (< i 0) acc (go (- i 1) (cons (if (< n 2) 0 (round-y radius (* 2 i) n)) acc)))))))))

"The vertices in their order in rows of `across`: a product's rows are its
first graph's vertices, if `across` is its second's number of them."
(define in-grid (subr spin (graph int) placing)
  (lambda (g across)
    (let ((n (extract g #:n)) (across (max across 1)))
      (product (#:x (loop go spin ((i int (- n 1)) (acc ints nil)) ints
                      (if (< i 0) acc (go (- i 1) (cons (* 700 (remainder i across)) acc)))))
               (#:y (loop go spin ((i int (- n 1)) (acc ints nil)) ints
                      (if (< i 0) acc (go (- i 1) (cons (* 700 (quotient i across)) acc)))))))))

;; What is wrong with a picture of the vertices that `on` marks (1): the
;; pairs of edges that cross, and 1000 for each vertex on (within 7 pixels
;; of) an edge not its own; that a hundred million times, and the edges'
;; lengths together (so that of two pictures as crossed, the tighter is better).
(hide (define crossing int 100000000))
(hide (define cost (subr spin (graph ints ints ints) int)
  (lambda (g xs ys on)
    (letregion r
      (let* ((n (extract g #:n))
             (x (the (arrayof int r) (make-array (max n 1) 0)))
             (y (the (arrayof int r) (make-array (max n 1) 0)))
             (o (the (arrayof int r) (make-array (max n 1) 0)))
             (fill (lambda ((a (arrayof int r)) (l ints))
                     (loop go (maxeff spin (write r)) ((i int 0) (l ints l)) unit
                       (if (or (>= i n) (null? l)) #u (begin (array-set! a i (car l)) (go (+ i 1) (cdr l)))))))
             (turn (lambda ((a int) (b int) (c int))
                     (- (* (- (array-ref x b) (array-ref x a)) (- (array-ref y c) (array-ref y a)))
                        (* (- (array-ref y b) (array-ref y a)) (- (array-ref x c) (array-ref x a))))))
             (sides (lambda ((p int) (q int)) (or (and (< p 0) (> q 0)) (and (> p 0) (< q 0))))))
        (begin
          (fill x xs) (fill y ys) (fill o on)
          (loop each (maxeff spin (read r)) ((es links (extract g #:edges)) (acc int 0)) int
            (if (null? es) acc
                (let ((a (extract (car es) #:a)) (b (extract (car es) #:b)))
                  (if (or (= (array-ref o a) 0) (= (array-ref o b) 0)) (each (cdr es) acc)
                      (let* ((crossed
                              (loop go (maxeff spin (read r)) ((fs links (cdr es)) (k int 0)) int
                                (if (null? fs) k
                                    (let ((c (extract (car fs) #:a)) (d (extract (car fs) #:b)))
                                      (go (cdr fs)
                                          (if (and (= (array-ref o c) 1) (= (array-ref o d) 1)
                                                   (not (= a c)) (not (= a d)) (not (= b c)) (not (= b d))
                                                   (sides (turn c d a) (turn c d b)) (sides (turn a b c) (turn a b d)))
                                              (+ k 1) k))))))
                             (dx (- (array-ref x b) (array-ref x a))) (dy (- (array-ref y b) (array-ref y a)))
                             (len (+ (* dx dx) (* dy dy)))
                             (upon
                              (loop go (maxeff spin (read r)) ((v int 0) (k int 0)) int
                                (if (>= v n) k
                                    (go (+ v 1)
                                        (if (or (= v a) (= v b) (= (array-ref o v) 0)) k
                                            (let ((t (+ (* (- (array-ref x v) (array-ref x a)) dx) (* (- (array-ref y v) (array-ref y a)) dy)))
                                                  (c (turn a b v)))
                                              (if (and (> t 0) (< t len) (< (* c c) (* 4900 len))) (+ k 1000) k))))))))
                        (each (cdr es) (+ acc (+ (* crossing (+ crossed upon)) (isqrt len)))))))))))))))

"How many pairs of `g`'s edges cross as `p` has it, and 1000 more for each
vertex that lies on an edge not its own."
(define crossings (subr spin (graph placing) int)
  (lambda (g p)
    (quotient (cost g (extract p #:x) (extract p #:y)
                    (loop go spin ((i int 0) (acc ints nil)) ints (if (>= i (extract g #:n)) acc (go (+ i 1) (cons 1 acc)))))
              crossing)))

;;; Turns.

;; Each vertex's image under an automorphism of `g` whose cycles are all
;; `k` long, but for at most `alone` vertices left alone, none of them one
;; of `keep`; nil if there is none, or none was found in the steps allowed.
(hide (define renumbering (subr spin (graph int int ints) ints)
  (lambda (g k alone keep)
    (let ((n (extract g #:n)))
      (if (or (< k 2) (> k n)) (the ints nil)
          (letregion r
            (let* ((adj (the (arrayof int r) (make-array (* n n) (+ n 1))))
                   (phi (the (arrayof int r) (make-array n -1)))
                   (used (the (arrayof int r) (make-array n 0)))
                   (deg (the (arrayof int r) (make-array n 0)))
                   (steps (the (arrayof int r) (make-array 1 0)))
                   ;; Whether a's image, just given, agrees with all given before.
                   (agrees (lambda ((a int))
                             (begin
                               (array-set! steps 0 (+ (array-ref steps 0) 1))
                               (loop go (maxeff spin (read r)) ((b int 0)) bool
                                 (cond ((>= b n) #t)
                                       ((< (array-ref phi b) 0) (go (+ b 1)))
                                       ((= (array-ref adj (+ (* a n) b))
                                           (array-ref adj (+ (* (array-ref phi a) n) (array-ref phi b))))
                                        (go (+ b 1)))
                                       (else #f)))))))
              (begin
                (loop go (maxeff spin (read r) (write r)) ((es links (extract g #:edges))) unit
                  (if (null? es) #u
                      (let ((a (extract (car es) #:a)) (b (extract (car es) #:b)))
                        (begin (array-set! adj (+ (* a n) b) 1) (array-set! adj (+ (* b n) a) 1)
                               (array-set! deg a (+ (array-ref deg a) 1)) (array-set! deg b (+ (array-ref deg b) 1))
                               (go (cdr es))))))
                ;; Not joined or not alone: how far apart, the shortest way (n+1: not at all). An
                ;; automorphism keeps that too, which leaves far fewer wrong beginnings.
                (loop go (maxeff spin (write r)) ((i int 0)) unit
                  (if (>= i n) #u (begin (array-set! adj (+ (* i n) i) 0) (go (+ i 1)))))
                (loop by (maxeff spin (read r) (write r)) ((m int 0)) unit
                  (if (>= m n) #u
                      (begin
                        (loop from (maxeff spin (read r) (write r)) ((i int 0)) unit
                          (if (>= i n) #u
                              (begin
                                (loop to (maxeff spin (read r) (write r)) ((j int 0)) unit
                                  (if (>= j n) #u
                                      (let ((via (+ (array-ref adj (+ (* i n) m)) (array-ref adj (+ (* m n) j)))))
                                        (begin (if (< via (array-ref adj (+ (* i n) j))) (array-set! adj (+ (* i n) j) via) #u)
                                               (to (+ j 1))))))
                                (from (+ i 1)))))
                        (by (+ m 1)))))
                ;; `chain` 0: begin the next cycle (or leave a vertex alone, if one `may` be).
                ;; Otherwise: the cycle from `start` has `chain` vertices, the last `cur`.
                (if (loop go (maxeff spin (read r) (write r)) ((chain int 0) (start int 0) (cur int 0) (may int alone)) bool
                      (cond ((> (array-ref steps 0) 500000) #f)
                            ((= chain 0)
                             (let ((v (loop find (maxeff spin (read r)) ((v int 0)) int
                                        (cond ((>= v n) -1) ((< (array-ref phi v) 0) v) (else (find (+ v 1)))))))
                               (cond ((< v 0) #t)
                                     ((go 1 v v may) #t)
                                     ((and (> may 0) (not (member? v keep)))
                                           (begin (array-set! phi v v) (array-set! used v 1)
                                                 (if (and (agrees v) (go 0 0 0 (- may 1))) #t
                                                     (begin (array-set! phi v -1) (array-set! used v 0) #f))))
                                     (else #f))))
                            ((= chain k)
                             (if (= (array-ref used start) 1) #f
                                 (begin (array-set! phi cur start) (array-set! used start 1)
                                        (if (and (agrees cur) (go 0 0 0 may)) #t
                                            (begin (array-set! phi cur -1) (array-set! used start 0) #f)))))
                            (else
                             (loop try (maxeff spin (read r) (write r)) ((w int 0)) bool
                               (cond ((>= w n) #f)
                                     ((or (= (array-ref used w) 1) (= w start) (>= (array-ref phi w) 0)
                                          (not (= (array-ref deg w) (array-ref deg cur))))
                                      (try (+ w 1)))
                                     (else
                                      (begin (array-set! phi cur w) (array-set! used w 1)
                                             (if (and (agrees cur) (go (+ chain 1) start w may)) #t
                                                 (begin (array-set! phi cur -1) (array-set! used w 0) (try (+ w 1)))))))))))
                    (loop out (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                      (if (< i 0) acc (out (- i 1) (cons (array-ref phi i) acc))))
                    (the ints nil))))))))))

;; A turn of `g` by 1/k: at most one vertex left alone.
(hide (define turn (subr spin (graph int) ints)
  (lambda (g k)
    (if (or (< k 2) (> (remainder (extract g #:n) k) 1)) (the ints nil)
        (renumbering g k (remainder (extract g #:n) k) (the ints nil))))))
;; The same, one that moves every one of `ports` if there is one (a vertex
;; left alone is drawn at the centre, where a port cannot be outermost).
(hide (define turn-about (subr spin (graph int ints) ints)
  (lambda (g k ports)
    (if (or (< k 2) (> (remainder (extract g #:n) k) 1)) (the ints nil)
        (let ((phi (if (null? ports) (the ints nil) (renumbering g k (remainder (extract g #:n) k) ports))))
          (if (null? phi) (turn g k) phi))))))

"A mirror of `g`: each vertex's image under an automorphism that is its
own undoing (pairs swapped, the rest left alone), one leaving the fewest
alone; nil if `g` has none (or none was found)."
(define mirror (subr spin (graph) ints)
  (lambda (g)
    (let ((n (extract g #:n)))
      (loop go spin ((alone int (remainder n 2))) ints
        (if (> alone (- n 2)) (the ints nil)
            (let ((s (renumbering g 2 alone (the ints nil))))
              (if (null? s) (go (+ alone 2)) s)))))))

(hide (define gcd (subr spin (int int) int)
  (lambda (a b) (loop go spin ((a int a) (b int b)) int (if (= b 0) a (go b (remainder a b)))))))

(define-type arranged (productof (#:x ints) (#:y ints) (#:cost int)))

;; The picture of a turn `phi` of `g` by 1/k, its cycles walked `s` at a
;; time; a cycle with one of `ports` in it outermost (the vertices by which
;; `g` is joined to something drawn beside it).
(hide (define arrange (subr spin (graph ints int int ints) arranged)
  (lambda (g phi k s ports)
    (letregion r
      (let* ((n (extract g #:n)) (m (quotient n k))
             (p (the (arrayof int r) (make-array n 0)))
             (x (the (arrayof int r) (make-array n 0)))
             (y (the (arrayof int r) (make-array n 0)))
             (on (the (arrayof int r) (make-array n 0)))
             (orb (the (arrayof int r) (make-array n 0)))
             (short (the (arrayof int r) (make-array (max m 1) 0)))
             (done (the (arrayof int r) (make-array (max m 1) 0)))
             (listed (lambda ((a (arrayof int r)))
                       (loop go (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                         (if (< i 0) acc (go (- i 1) (cons (array-ref a i) acc))))))
             ;; Cycle j at ring t, turned `off` half steps.
             (put (lambda ((j int) (t int) (off int))
                    ;; Two triangles: the inner, turned a half step, must be under half the outer's size.
                    (let ((rad (if (and (= k 3) (= m 2))
                                   (if (= t 0) radius (quotient (* radius 2) 5))
                                   (quotient (* radius (- (* 5 m) (* 4 t))) (* 5 m)))))
                      (loop go (maxeff spin (read r) (write r)) ((i int 0)) unit
                        (if (>= i k) #u
                            (let ((v (array-ref orb (+ (* j k) i))))
                              (begin (array-set! x v (round-x rad (+ (* 2 i) off) k))
                                     (array-set! y v (round-y rad (+ (* 2 i) off) k))
                                     (array-set! on v 1)
                                     (go (+ i 1))))))))))
        (begin
          (loop go (maxeff spin (write r)) ((i int 0) (l ints phi)) unit
            (if (or (>= i n) (null? l)) #u (begin (array-set! p i (car l)) (go (+ i 1) (cdr l)))))
          ;; The cycles, and the vertex left alone at the centre.
          (loop go (maxeff spin (read r) (write r)) ((v int 0) (j int 0)) unit
            (cond ((>= v n) #u)
                  ((= (array-ref p v) v) (begin (array-set! on v 1) (go (+ v 1) j)))
                  ((= (array-ref on v) 1) (go (+ v 1) j))
                  (else
                   (begin
                     (loop walk (maxeff spin (read r) (write r)) ((i int 0) (u int v)) unit
                       (if (>= i k) #u
                           (begin (array-set! orb (+ (* j k) i) u) (array-set! on u 1)
                                  (walk (+ i 1)
                                        (loop step (maxeff spin (read r)) ((c int 0) (u int u)) int
                                          (if (>= c s) u (step (+ c 1) (array-ref p u))))))))
                     (go (+ v 1) (+ j 1))))))
          (loop go (maxeff spin (read r) (write r)) ((v int 0)) unit
            (if (>= v n) #u (begin (array-set! on v (if (= (array-ref p v) v) 1 0)) (go (+ v 1)))))
          ;; Each cycle's shortest edge of its own, in steps round it.
          (loop go (maxeff spin (read r) (write r)) ((j int 0)) unit
            (if (>= j m) #u
                (begin
                  (array-set! short j
                    (loop a (maxeff spin (read r)) ((i int 0) (best int (+ k 1))) int
                      (if (>= i k) best
                          (a (+ i 1)
                             (loop b (maxeff spin (read r)) ((h int (+ i 1)) (best int best)) int
                               (if (>= h k) best
                                   (b (+ h 1)
                                      (if (adjacent? g (array-ref orb (+ (* j k) i)) (array-ref orb (+ (* j k) h)))
                                          (min best (min (- h i) (- k (- h i))))
                                          best))))))))
                  (if (loop any (maxeff spin (read r)) ((i int 0)) bool
                        (cond ((>= i k) #f) ((member? (array-ref orb (+ (* j k) i)) ports) #t) (else (any (+ i 1)))))
                      (array-set! short j -1) #u)
                  (go (+ j 1)))))
          ;; From the outside in.
          (loop go (maxeff spin (read r) (write r)) ((t int 0)) unit
            (if (>= t m) #u
                (let ((j (loop pick (maxeff spin (read r)) ((j int 0) (best int -1)) int
                           (cond ((>= j m) best)
                                 ((= (array-ref done j) 1) (pick (+ j 1) best))
                                 ((or (< best 0) (< (array-ref short j) (array-ref short best))) (pick (+ j 1) j))
                                 (else (pick (+ j 1) best)))))
                      (first (if (= (remainder k 4) 0) 1 0)))
                  (begin
                    (array-set! done j 1)
                    (if (= t 0) (put j t first)
                        (put j t
                             (loop try (maxeff spin (read r) (write r)) ((off int 0) (best int 0) (least int -1)) int
                               (if (>= off (* 2 k)) best
                                   (begin
                                     (put j t (remainder (+ off first) (* 2 k)))
                                     (let ((c (cost g (listed x) (listed y) (listed on))))
                                       (if (or (< least 0) (< c least))
                                           (try (+ off 1) (remainder (+ off first) (* 2 k)) c)
                                           (try (+ off 1) best least))))))))
                    (go (+ t 1))))))
          (product (#:x (listed x)) (#:y (listed y)) (#:cost (cost g (listed x) (listed y) (listed on))))))))))

;; The best picture of `g` turned by 1/k; cost -1 if it has no such turn.
(hide (define turned-by (subr spin (graph int ints) arranged)
  (lambda (g k ports)
    (let ((phi (turn-about g k ports)) (none (product (#:x (the ints nil)) (#:y (the ints nil)) (#:cost -1))))
      (if (null? phi) none
          (loop go spin ((s int 1) (best arranged none)) arranged
            (cond ((> (* 2 s) (max k 2)) best)
                  ((not (= (gcd s k) 1)) (go (+ s 1) best))
                  (else (let ((a (arrange g phi k s ports)))
                          (go (+ s 1) (if (or (< (extract best #:cost) 0) (< (extract a #:cost) (extract best #:cost))) a best)))))))))))

"The k for which `g` was found to have a turn by 1/k (an automorphism of
cycles all k long, but for at most one vertex), from the most down to 2."
(define turns (subr spin (graph) ints)
  (lambda (g)
    (loop go spin ((k int 2) (acc ints nil)) ints
      (if (> k (extract g #:n)) acc (go (+ k 1) (if (null? (turn g k)) acc (cons k acc)))))))

"`g` drawn as turned by 1/k, if it has such a turn."
(define turned (subr spin (graph int) turned)
  (lambda (g k)
    (let ((a (turned-by g k (the ints nil))))
      (if (< (extract a #:cost) 0) (sum #:none #u)
          (sum #:placed (product (#:x (extract a #:x)) (#:y (extract a #:y))))))))

"`g` by distance: each edge as near one length as may be (stress.fx), from the circle."
(define spread-out (subr spin (graph) placing)
  (lambda (g)
    (let* ((n (extract g #:n)) (c (on-circle g))
           (tenth (lambda ((l ints) (up bool))
                    (loop go spin ((l ints (reverse l)) (acc ints nil)) ints
                      (if (null? l) acc (go (cdr l) (cons (if up (* (car l) 10) (quotient (car l) 10)) acc))))))
           (s (settle n
                      (loop go spin ((es links (extract g #:edges)) (acc constraints nil)) constraints
                        (if (null? es) acc
                            (go (cdr es) (cons (product (#:a (extract (car es) #:a)) (#:b (extract (car es) #:b)) (#:gap 70)) acc))))
                      (tenth (extract c #:x) #f) (tenth (extract c #:y) #f)
                      (loop go spin ((i int 0) (acc ints nil)) ints (if (>= i n) acc (go (+ i 1) (cons -1 acc))))
                      (the constraints nil) (the constraints nil) 200)))
      (product (#:x (tenth (extract s #:x) #t)) (#:y (tenth (extract s #:y) #t))))))

"`g` drawn as its mirror `s` has it (an automorphism that is its own
undoing): the vertices it leaves alone on an upright line, each pair it
swaps level, as far to each side of the line. Laid out by distance
(stress.fx), begun in rows by how far each vertex is from those left
alone (from the first pair, if none is), and put back onto the mirror
after every ten rounds."
(define mirrored-by (subr spin (graph ints) placing)
  (lambda (g s)
    (let* ((n (extract g #:n))
           (links (loop go spin ((es links (extract g #:edges)) (acc constraints nil)) constraints
                    (if (null? es) acc
                        (go (cdr es) (cons (product (#:a (extract (car es) #:a)) (#:b (extract (car es) #:b)) (#:gap 70)) acc)))))
           (level (loop go spin ((v int (- n 1)) (acc constraints nil)) constraints
                    (if (< v 0) acc
                        (go (- v 1) (if (= (at s v) v) acc (cons (product (#:a v) (#:b (at s v)) (#:gap 0)) acc))))))
           (none (loop go spin ((i int 0) (acc ints nil)) ints (if (>= i n) acc (go (+ i 1) (cons -1 acc)))))
           ;; Onto the mirror: x halved between a vertex and its image's other side, y between the two; times `by`.
           (fold (lambda ((xs ints) (ys ints) (by int))
                   (product (#:x (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                                   (if (< v 0) acc
                                       (go (- v 1) (cons (let ((d (- (at xs v) (at xs (at s v)))))
                                                           (if (< d 0) (- 0 (quotient (* (- 0 d) by) 2)) (quotient (* d by) 2)))
                                                         acc)))))
                            (#:y (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                                   (if (< v 0) acc
                                       (go (- v 1) (cons (quotient (* (+ (at ys v) (at ys (at s v))) by) 2) acc))))))))
           ;; How far each is from the vertices left alone (from 0 and its image, if none is).
           (any (loop go spin ((v int 0)) bool (cond ((>= v n) #f) ((= (at s v) v) #t) (else (go (+ v 1))))))
           (far (loop round spin ((k int 0)
                                  (d ints (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                                            (if (< v 0) acc
                                                (go (- v 1) (cons (if (if any (= (at s v) v) (or (= v 0) (= (at s 0) v))) 0 n) acc))))))
                           ints
                  (if (>= k n) d
                      (round (+ k 1)
                             (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                               (if (< v 0) acc
                                   (go (- v 1)
                                       (cons (loop near spin ((es links (extract g #:edges)) (m int (at d v))) int
                                               (if (null? es) m
                                                   (let ((a (extract (car es) #:a)) (b (extract (car es) #:b)))
                                                     (near (cdr es)
                                                           (cond ((= a v) (min m (+ (at d b) 1)))
                                                                 ((= b v) (min m (+ (at d a) 1)))
                                                                 (else m))))))
                                             acc))))))))
           ;; The beginning: a row for each distance; in it, pairs further out as they come, the lone ones a little apart.
           (xs0 (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                  (if (< v 0) acc
                      (go (- v 1) (cons (cond ((= (at s v) v) 0)
                                              ((< v (at s v)) (- 0 (+ 40 (* 25 v))))
                                              (else (+ 40 (* 25 (at s v)))))
                                        acc)))))
           (ys0 (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                  (if (< v 0) acc (go (- v 1) (cons (+ (* 70 (at far v)) (if (= (at s v) v) (* 9 v) 0)) acc)))))
           (done (loop go spin ((k int 0) (xs ints xs0) (ys ints ys0)) placing
                   (if (>= k 20) (fold xs ys 10)
                       (let* ((t (settle n links xs ys none (the constraints nil) level 10))
                              (f (fold (extract t #:x) (extract t #:y) 1)))
                         (go (+ k 1) (extract f #:x) (extract f #:y)))))))
      done)))

;;; Parts.

;; Each vertex's part: the least vertex it can reach.
(hide (define parts (subr spin (graph) ints)
  (lambda (g)
    (letregion r
      (let* ((n (extract g #:n)) (c (the (arrayof int r) (make-array (max n 1) 0))))
        (begin
          (loop go (maxeff spin (write r)) ((v int 0)) unit (if (>= v n) #u (begin (array-set! c v v) (go (+ v 1)))))
          (loop again (maxeff spin (read r) (write r)) ((k int 0)) unit
            (if (loop go (maxeff spin (read r) (write r)) ((es links (extract g #:edges)) (any bool #f)) bool
                  (if (null? es) any
                      (let* ((a (extract (car es) #:a)) (b (extract (car es) #:b)) (ca (array-ref c a)) (cb (array-ref c b)))
                        (cond ((< ca cb) (begin (array-set! c b ca) (go (cdr es) #t)))
                              ((< cb ca) (begin (array-set! c a cb) (go (cdr es) #t)))
                              (else (go (cdr es) any))))))
                (again (+ k 1)) #u))
          (loop out (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
            (if (< i 0) acc (out (- i 1) (cons (array-ref c i) acc))))))))))

;; The vertices marked `k` in `marks`, in order.
(hide (define marked (subr spin (ints int) ints)
  (lambda (marks k)
    (reverse (loop go spin ((l ints marks) (v int 0) (acc ints nil)) ints
               (if (null? l) acc (go (cdr l) (+ v 1) (if (= (car l) k) (cons v acc) acc))))))))
(hide (define index-of (subr spin (int ints) int)
  (lambda (v l) (loop go spin ((l ints l) (i int 0)) int (cond ((null? l) -1) ((= (car l) v) i) (else (go (cdr l) (+ i 1))))))))
(hide (define how-many (subr spin (ints) int)
  (lambda (l) (loop go spin ((l ints l) (k int 0)) int (if (null? l) k (go (cdr l) (+ k 1)))))))

"The graph `g` has among the vertices `vs`, numbered as they come in `vs`."
(define induced (subr spin (graph ints) graph)
  (lambda (g vs) (such (how-many vs) (lambda ((i int) (j int)) (adjacent? g (at vs i) (at vs j))))))

"A way to cut `g` in two by taking out the fewest edges, no more than
`most`, each piece of three vertices or more: 0 or 1 for each vertex, its
piece; nil if there is none. Of the ways with as few edges, the one whose
smaller piece is largest. By trying every set of that many edges, so the
work grows as the edges to the power `most`; it stops, with what it has,
after 200,000 sets."
(define cut (subr spin (graph int) ints)
  (lambda (g most)
    (letregion r
      (let* ((n (extract g #:n)) (m (size g))
             (ea (the (arrayof int r) (make-array (max m 1) 0)))
             (eb (the (arrayof int r) (make-array (max m 1) 0)))
             (out (the (arrayof int r) (make-array (max m 1) 0)))
             (par (the (arrayof int r) (make-array (max n 1) 0)))
             (best (the (arrayof int r) (make-array (max n 1) 0)))
             (score (the (arrayof int r) (make-array 1 0)))
             (tries (the (arrayof int r) (make-array 1 0)))
             (find (lambda ((v int)) (loop go (maxeff spin (read r)) ((v int v)) int
                                       (if (= (array-ref par v) v) v (go (array-ref par v))))))
             ;; The edges not out: are there two pieces, each of three or more, the smaller larger than any yet?
             (weigh (lambda ((u int))
                      (begin
                        (array-set! tries 0 (+ (array-ref tries 0) 1))
                        (loop go (maxeff spin (write r)) ((v int 0)) unit (if (>= v n) #u (begin (array-set! par v v) (go (+ v 1)))))
                        (loop go (maxeff spin (read r) (write r)) ((i int 0)) unit
                          (if (>= i m) #u
                              (begin
                                (if (= (array-ref out i) 1) #u
                                    (let ((a (find (array-ref ea i))) (b (find (array-ref eb i))))
                                      (if (= a b) #u (array-set! par (max a b) (min a b)))))
                                (go (+ i 1)))))
                        (let* ((mine (loop go (maxeff spin (read r)) ((v int 0) (k int 0)) int
                                       (if (>= v n) k (go (+ v 1) (if (= (find v) 0) (+ k 1) k)))))
                               (other (loop go (maxeff spin (read r)) ((v int 0)) int
                                        (cond ((>= v n) -1) ((= (find v) 0) (go (+ v 1))) (else (find v)))))
                               (theirs (loop go (maxeff spin (read r)) ((v int 0) (k int 0)) int
                                         (if (>= v n) k (go (+ v 1) (if (= (find v) other) (+ k 1) k))))))
                          (if (and (= (+ mine theirs) n) (>= (min mine theirs) 3) (> (min mine theirs) (array-ref score 0)))
                              (begin
                                (array-set! score 0 (min mine theirs))
                                (loop go (maxeff spin (read r) (write r)) ((v int 0)) unit
                                  (if (>= v n) #u (begin (array-set! best v (if (= (find v) 0) 0 1)) (go (+ v 1))))))
                              #u))))))
        (begin
          (loop go (maxeff spin (write r)) ((es links (extract g #:edges)) (i int 0)) unit
            (if (null? es) #u
                (begin (array-set! ea i (extract (car es) #:a)) (array-set! eb i (extract (car es) #:b)) (go (cdr es) (+ i 1)))))
          (if (loop size (maxeff spin (read r) (write r)) ((c int 1)) bool
                (cond ((or (> c most) (> c m) (< n 6)) #f)
                      (else
                       (begin
                         ;; Every `left` of the edges from `i` on, out.
                         (loop pick (maxeff spin (read r) (write r)) ((i int 0) (left int c)) unit
                           (cond ((> (array-ref tries 0) 200000) #u)
                                 ((= left 0) (weigh 0))
                                 (else
                                  (loop each (maxeff spin (read r) (write r)) ((j int i)) unit
                                    (if (> j (- m left)) #u
                                        (begin (array-set! out j 1) (pick (+ j 1) (- left 1)) (array-set! out j 0)
                                               (each (+ j 1))))))))
                         (cond ((> (array-ref score 0) 0) #t)
                               ((> (array-ref tries 0) 200000) #f)
                               (else (size (+ c 1))))))))
              (loop listed (maxeff spin (read r)) ((i int (- n 1)) (acc ints nil)) ints
                (if (< i 0) acc (listed (- i 1) (cons (array-ref best i) acc))))
              (the ints nil)))))))

;; `g`'s places from its two pieces' (`va` and `vb` its vertices in each,
;; `pa` and `pb` where each piece alone has them): side by side, each
;; turned, and the second flipped or not, to where the whole has the
;; fewest crossings, then the least length of edges (so that the edges
;; between them are short). The turns tried: each piece's ends of those
;; edges pointed straight at the other piece, and the twenty-fourths.
(hide (define joined (subr spin (graph ints placing ints placing) placing)
  (lambda (g va pa vb pb)
    (let* ((n (extract g #:n))
           (mean (lambda ((l ints)) (loop go spin ((l ints l) (s int 0) (k int 0)) int
                                      (if (null? l) (if (= k 0) 0 (quotient s k)) (go (cdr l) (+ s (car l)) (+ k 1))))))
           (less (lambda ((l ints) (d int)) (loop go spin ((l ints (reverse l)) (acc ints nil)) ints
                                              (if (null? l) acc (go (cdr l) (cons (- (car l) d) acc))))))
           (reach (lambda ((xs ints) (ys ints))
                    (loop go spin ((xs ints xs) (ys ints ys) (m int 0)) int
                      (if (or (null? xs) (null? ys)) (isqrt m)
                          (go (cdr xs) (cdr ys) (max m (+ (* (car xs) (car xs)) (* (car ys) (car ys)))))))))
           (xa (less (extract pa #:x) (mean (extract pa #:x)))) (ya (less (extract pa #:y) (mean (extract pa #:y))))
           (xb (less (extract pb #:x) (mean (extract pb #:x)))) (yb (less (extract pb #:y) (mean (extract pb #:y))))
           (over (+ (+ (reach xa ya) (reach xb yb)) 700))
           (all (loop go spin ((i int 0) (acc ints nil)) ints (if (>= i n) acc (go (+ i 1) (cons 1 acc)))))
           ;; A piece turned by `ang`, flipped first or not, moved `dx` along: x (`up` not) or y.
           (spun (lambda ((xs ints) (ys ints) (ang f64) (flip bool) (dx int) (up bool))
                   (let ((c (f64-cos ang)) (s (f64-sin ang)))
                     (loop go spin ((xs ints (reverse xs)) (ys ints (reverse ys)) (acc ints nil)) ints
                       (if (or (null? xs) (null? ys)) acc
                           (let ((x (int->f64 (if flip (- 0 (car xs)) (car xs)))) (y (int->f64 (car ys))))
                             (go (cdr xs) (cdr ys)
                                 (cons (if up (f64->int (f64-round (f64+ (f64* x s) (f64* y c))))
                                           (+ dx (f64->int (f64-round (f64- (f64* x c) (f64* y s))))))
                                       acc))))))))
           ;; Which way a piece's ends of the edges between the two lie from its middle, taken
           ;; together (their places added up): the angle of that, the piece flipped or not.
           (ends (lambda ((mine ints) (theirs ints) (xs ints) (ys ints) (flip bool))
                   (loop go spin ((l ints mine) (i int 0) (sx int 0) (sy int 0)) f64
                     (if (null? l) (f64-atan2 (int->f64 sy) (int->f64 (if flip (- 0 sx) sx)))
                         (if (loop any spin ((t ints theirs)) bool
                               (cond ((null? t) #f) ((adjacent? g (car l) (car t)) #t) (else (any (cdr t)))))
                             (go (cdr l) (+ i 1) (+ sx (at xs i)) (+ sy (at ys i)))
                             (go (cdr l) (+ i 1) sx sy))))))
           ;; The turns tried for a piece: 0, that which points its ends straight at the other
           ;; piece (`to`: 0 if that is to the right, pi if to the left); 1 to 24, twenty-fourths.
           (turn-of (lambda ((i int) (facing f64) (to f64))
                      (if (= i 0) (f64- to facing) (f64/ (f64* pi (int->f64 (- i 1))) (int->f64 12)))))
           ;; The whole's list from the pieces'.
           (whole (lambda ((a ints) (b ints))
                    (loop go spin ((v int (- n 1)) (acc ints nil)) ints
                      (if (< v 0) acc
                          (let ((i (index-of v va)))
                            (go (- v 1) (cons (if (>= i 0) (at a i) (at b (index-of v vb))) acc)))))))
           (made (lambda ((i int) (j int) (flip bool))
                   (let ((ta (turn-of i (ends va vb xa ya #f) (int->f64 0)))
                         (tb (turn-of j (ends vb va xb yb flip) pi)))
                     (product (#:x (whole (spun xa ya ta #f 0 #f) (spun xb yb tb flip over #f)))
                              (#:y (whole (spun xa ya ta #f 0 #t) (spun xb yb tb flip over #t)))))))
           ;; The first tried is both pieces pointed straight at each other; another is taken only if better.
           (pick (loop go spin ((k int 0) (best int 0) (least int -1)) int
                   (if (>= k 1250) best
                       (let* ((p (made (quotient k 50) (remainder (quotient k 2) 25) (= (remainder k 2) 1)))
                              (c (cost g (extract p #:x) (extract p #:y) all)))
                         (if (or (< least 0) (< c least)) (go (+ k 1) k c) (go (+ k 1) best least)))))))
      (made (quotient pick 50) (remainder (quotient pick 2) 25) (= (remainder pick 2) 1))))))

;; The best picture of `g` by a turn of a third or less; cost -1 if it has none.
(hide (define best-turn (subr spin (graph ints) arranged)
  (lambda (g ports)
    (loop go spin ((k int (extract g #:n)) (best arranged (product (#:x (the ints nil)) (#:y (the ints nil)) (#:cost -1)))) arranged
      (if (< k 3) best
          (let ((a (turned-by g k ports)))
            (go (- k 1)
                (if (and (>= (extract a #:cost) 0)
                         (or (< (extract best #:cost) 0)
                             (< (quotient (extract a #:cost) crossing) (quotient (extract best #:cost) crossing))))
                    a best))))))))

;; Whether cutting shows something of `g`: it has a turn of a third or
;; less; or it can be cut (`most` edges or fewer) into two pieces of which
;; that is so.
(hide (define* worth (subr spin (graph int) bool)
  (lambda (g most)
    (if (>= (extract (best-turn g (the ints nil)) #:cost) 0) #t
        (let ((side (cut g most)))
          (if (null? side) #f
              (and (worth (induced g (marked side 0)) most) (worth (induced g (marked side 1)) most))))))))

;; Those of `mine` joined to one of `theirs`.
(hide (define ends-of (subr spin (graph ints ints) ints)
  (lambda (g mine theirs)
    (reverse (loop go spin ((l ints mine) (acc ints nil)) ints
               (if (null? l) acc
                   (go (cdr l) (if (loop any spin ((t ints theirs)) bool
                                     (cond ((null? t) #f) ((adjacent? g (car l) (car t)) #t) (else (any (cdr t)))))
                                   (cons (car l) acc) acc))))))))
;; Those of `ports` among `vs`, by their numbers there.
(hide (define local (subr spin (ints ints) ints)
  (lambda (ports vs)
    (loop go spin ((l ints ports) (acc ints nil)) ints
      (if (null? l) acc (go (cdr l) (let ((i (index-of (car l) vs))) (if (>= i 0) (cons i acc) acc))))))))

;; `in-parts`, with the vertices by which `g` is joined to what is drawn beside it.
(hide (define* pieces (subr spin (graph int ints) placing)
  (lambda (g most ports)
    (let* ((n (extract g #:n)) (ps (parts g))
           (several (loop go spin ((l ints ps)) bool (cond ((null? l) #f) ((= (car l) 0) (go (cdr l))) (else #t)))))
      (if several
          ;; Each part alone, left to right, their middles level.
          (loop go spin ((v int 0) (along int 0) (xs ints (loop z spin ((i int 0) (acc ints nil)) ints (if (>= i n) acc (z (+ i 1) (cons 0 acc)))))
                         (ys ints (loop z spin ((i int 0) (acc ints nil)) ints (if (>= i n) acc (z (+ i 1) (cons 0 acc))))))
                placing
            (cond ((>= v n) (product (#:x xs) (#:y ys)))
                  ((not (= (at ps v) v)) (go (+ v 1) along xs ys))
                  (else
                   (let* ((vs (marked ps v)) (p (pieces (induced g vs) most (local ports vs)))
                          (px (extract p #:x)) (py (extract p #:y))
                          (lo (loop m spin ((l ints px) (b int 0) (any bool #f)) int
                                (if (null? l) b (m (cdr l) (if (or (not any) (< (car l) b)) (car l) b) #t))))
                          (hi (loop m spin ((l ints px) (b int 0) (any bool #f)) int
                                (if (null? l) b (m (cdr l) (if (or (not any) (> (car l) b)) (car l) b) #t))))
                          (ylo (loop m spin ((l ints py) (b int 0) (any bool #f)) int
                                 (if (null? l) b (m (cdr l) (if (or (not any) (< (car l) b)) (car l) b) #t))))
                          (yhi (loop m spin ((l ints py) (b int 0) (any bool #f)) int
                                 (if (null? l) b (m (cdr l) (if (or (not any) (> (car l) b)) (car l) b) #t))))
                          (mid (quotient (+ ylo yhi) 2))
                          (put (lambda ((old ints) (new ints) (d int))
                                 (loop w spin ((u int (- n 1)) (acc ints nil)) ints
                                   (if (< u 0) acc
                                       (let ((i (index-of u vs)))
                                         (w (- u 1) (cons (if (>= i 0) (+ (at new i) d) (at old u)) acc))))))))
                     (go (+ v 1) (+ along (+ (- hi lo) 700)) (put xs px (- along lo)) (put ys py (- 0 mid)))))))
          (let ((best (best-turn g ports)))
            (if (>= (extract best #:cost) 0)
                (product (#:x (extract best #:x)) (#:y (extract best #:y)))
                (let* ((side (if (> most 0) (cut g most) (the ints nil)))
                       (side (cond ((null? side) side)
                                   ((and (worth (induced g (marked side 0)) most) (worth (induced g (marked side 1)) most)) side)
                                   (else (the ints nil)))))
                  (if (null? side)
                      (let ((s (mirror g))) (if (null? s) (spread-out g) (mirrored-by g s)))
                      (let ((va (marked side 0)) (vb (marked side 1)))
                        (joined g va (pieces (induced g va) most (local (append (ends-of g va vb) ports) va))
                                vb (pieces (induced g vb) most (local (append (ends-of g vb va) ports) vb)))))))))))))

"`g` drawn to show its symmetries, a part at a time. Parts not joined at
all are drawn each alone, side by side. A part is drawn turned by 1/k for
the k (3 or more) whose picture has the fewest edges crossing, the larger
k of two as good. One with no such turn, if `most` is 1 or more and it
can be cut in two by taking out `most` edges or fewer (`cut`) so that
each piece has a turn (or can itself be so cut), is drawn as its two
pieces, each drawn this way itself, side by side, the ends of the edges
between them outermost in each and pointed at the other. Otherwise as a mirror has it; by distance
if it has none."
(define in-parts (subr spin (graph int) placing)
  (lambda (g most) (pieces g most (the ints nil))))

"`g` drawn to show a symmetry: parts not joined at all each alone; each
turned by 1/k for the k (3 or more) whose picture has the fewest edges
crossing; if it has no such turn, as a mirror has it; by distance if it
has neither. (`in-parts` with nothing cut.)"
(define symmetric (subr spin (graph) placing)
  (lambda (g) (in-parts g 0)))

;;; The picture.

(hide (define tenths (subr pure (int) string)
  (lambda (v) (string-append (int->string (quotient v 10)) "." (int->string (remainder v 10))))))

"`g` drawn with its vertices where `p` has them: dots, and lines between
them; `title` over it, if it is not empty."
(define draw (subr spin (string graph placing) string)
  (lambda (title g p)
    (let* ((xs (extract p #:x)) (ys (extract p #:y))
           (low (lambda ((l ints)) (loop go spin ((l ints l) (m int 0) (any bool #f)) int
                                     (if (null? l) m (go (cdr l) (if (or (not any) (< (car l) m)) (car l) m) #t)))))
           (high (lambda ((l ints)) (loop go spin ((l ints l) (m int 0) (any bool #f)) int
                                      (if (null? l) m (go (cdr l) (if (or (not any) (> (car l) m)) (car l) m) #t)))))
           (top (if (string=? title "") 300 560))
           (dx (- 300 (low xs))) (dy (- top (low ys)))
           (w (max (+ (quotient (+ (- (high xs) (low xs)) 600) 10) 1) (+ (* (string-length title) 8) 40)))
           (h (+ (quotient (+ (- (high ys) (low ys)) (+ top 300)) 10) 1))
           (dx (+ dx (quotient (- (* w 10) (+ (- (high xs) (low xs)) 600)) 2)))
           (px (lambda ((v int)) (tenths (+ (at xs v) dx))))
           (py (lambda ((v int)) (tenths (+ (at ys v) dy)))))
      (svg-doc w h
        (string-append
         (if (string=? title "") "" (text (quotient w 2) 24 "middle" text-size ink title))
         (loop go spin ((es links (extract g #:edges)) (acc string "")) string
           (if (null? es) acc
               (let ((a (extract (car es) #:a)) (b (extract (car es) #:b)))
                 (go (cdr es)
                     (string-append acc "<line x1=\"" (px a) "\" y1=\"" (py a) "\" x2=\"" (px b) "\" y2=\"" (py b)
                                    "\" stroke=\"" line-colour "\" stroke-width=\"1.2\"/>")))))
         (loop go spin ((v int 0) (acc string "")) string
           (if (>= v (extract g #:n)) acc
               (go (+ v 1) (string-append acc "<circle cx=\"" (px v) "\" cy=\"" (py v) "\" r=\"4\" fill=\"" ink "\"/>")))))))))
