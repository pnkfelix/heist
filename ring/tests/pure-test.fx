; pure.fx: the families' and the algebra's edge counts, the turns found,
; and what the symmetric layout makes of them.
(define pure (load-module "../pure.fx"))
(import pure petersen cube cycle complete path-graph complete-bipartite circulant complement beside join
        cartesian direct strong lexicographic line-graph kneser graph-of adjacent? size
        turns turned mirror mirrored-by symmetric in-parts cut induced with-edges on-circle in-grid crossings draw (type graph placing ints links))
(define* same (subr spin (ints ints) bool)
  (lambda (a b)
    (cond ((null? a) (null? b)) ((null? b) #f) ((= (car a) (car b)) (same (cdr a) (cdr b))) (else #f))))
(define c5 graph (cycle 5))
(define p3 graph (path-graph 3))

; The families.
(assert (= (size (complete 6)) 15))
(assert (= (size (path-graph 6)) 5))
(assert (= (size (cycle 6)) 6))
(assert (= (size (complete-bipartite 3 4)) 12))
(assert (= (size (cube 4)) 32))
(assert (= (extract (cube 4) #:n) 16))
(assert (= (size (petersen)) 15))
(assert (= (extract (kneser 6 2) #:n) 15))
(assert (= (size (circulant 8 (list 1 4))) 12))
(assert (adjacent? (cube 3) 5 7))
(assert (not (adjacent? (cube 3) 0 7)))
(assert (= (size (graph-of 4 (list (product (#:a 2) (#:b 1)) (product (#:a 1) (#:b 2)) (product (#:a 3) (#:b 3))))) 1))

; The algebra: n and e for G of (5, 5) and H of (3, 2).
(assert (= (size (complement c5)) 5))
(assert (= (size (beside c5 p3)) 7))
(assert (= (size (join c5 p3)) 22))
(assert (= (size (cartesian c5 p3)) 25))
(assert (= (size (direct c5 p3)) 20))
(assert (= (size (strong c5 p3)) 45))
(assert (= (size (lexicographic c5 p3)) 55))
(assert (= (size (line-graph (complete 4))) 12))
(assert (= (size (line-graph (petersen))) 30))

; Turns.
(assert (same (turns (petersen)) (list 5 3)))
(assert (same (turns (cube 3)) (list 4 2)))
(assert (same (turns (cube 4)) (list 8 4 2)))
(assert (same (turns (complete-bipartite 3 3)) (list 6 3 2)))
(assert (same (turns (cycle 12)) (list 12 6 4 3 2)))
(assert (same (turns (path-graph 6)) (list 2)))
; A torus of 6 by 5: one cycle of all thirty (both ways round at once), found only because distances are kept.
(assert (same (turns (cartesian (cycle 6) c5)) (list 30 15 10 6 5 3 2)))
(assert (same (turns (path-graph 5)) (list 2)))
(assert (same (turns (beside (cycle 3) (path-graph 2))) (list 2)))
; The least graph with no symmetry at all: a path of five, and one more joined to its third and fourth.
(define lone graph (graph-of 6 (list (product (#:a 0) (#:b 1)) (product (#:a 1) (#:b 2)) (product (#:a 2) (#:b 3))
                                     (product (#:a 3) (#:b 4)) (product (#:a 2) (#:b 5)) (product (#:a 3) (#:b 5)))))
(assert (same (turns lone) (the ints nil)))
(assert (= (crossings lone (symmetric lone)) 0))

; The pictures: Petersen's with its five crossings, planar graphs with none.
(assert (= (crossings (petersen) (symmetric (petersen))) 5))
(assert (> (crossings (petersen) (on-circle (petersen))) 5))
(assert (= (crossings (cube 3) (symmetric (cube 3))) 0))
(assert (= (crossings (cartesian c5 (complete 2)) (symmetric (cartesian c5 (complete 2)))) 0))
(assert (= (crossings (line-graph (complete 4)) (symmetric (line-graph (complete 4)))) 0))
(assert (= (crossings (cycle 9) (symmetric (cycle 9))) 0))
(assert (= (crossings (complete 4) (symmetric (complete 4))) 0))
(assert (= (crossings (complete 5) (symmetric (complete 5))) 5))
(assert (= (crossings (path-graph 6) (symmetric (path-graph 6))) 0))
(assert (= (crossings (cartesian p3 p3) (in-grid (cartesian p3 p3) 3)) 0))
(assert (tagcase (turned (petersen) 3) (#:placed p (< (crossings (petersen) p) 1000)) (#:none u #f)))
(assert (tagcase (turned (petersen) 4) (#:placed p #f) (#:none u #t)))
(assert (> (string-length (draw "" (complete 1) (symmetric (complete 1)))) 0))
(assert (> (string-length (draw "none" (graph-of 0 (the links nil)) (symmetric (graph-of 0 (the links nil))))) 0))

; Mirrors. A path's is end for end; the lone graph has none; Petersen's swaps four pairs.
(assert (same (mirror (path-graph 6)) (list 5 4 3 2 1 0)))
(assert (same (mirror (path-graph 5)) (list 4 3 2 1 0)))
(assert (same (mirror lone) (the ints nil)))
(assert (same (mirror (complete 1)) (the ints nil)))
(define* count-alone (subr spin (ints int) int)
  (lambda (s v) (if (null? s) 0 (+ (if (= (car s) v) 1 0) (count-alone (cdr s) (+ v 1))))))
(assert (= (count-alone (mirror (petersen)) 0) 2))
(assert (= (count-alone (mirror (complete-bipartite 1 4)) 0) 1))
; The picture: each vertex and its image level, and as far to each side of the line.
(define* at (subr spin (ints int) int) (lambda (l i) (if (= i 0) (car l) (at (cdr l) (- i 1)))))
(define* on-mirror (subr spin (graph) bool)
  (lambda (g)
    (let* ((s (mirror g)) (p (mirrored-by g s)) (xs (extract p #:x)) (ys (extract p #:y)))
      (letrec ((go (subr spin (int) bool)
                 (lambda (v)
                   (cond ((>= v (extract g #:n)) #t)
                         ((and (= (+ (at xs v) (at xs (at s v))) 0) (= (at ys v) (at ys (at s v)))) (go (+ v 1)))
                         (else #f)))))
        (and (go 0) (= (crossings g p) 0))))))
(assert (on-mirror (path-graph 6)))
(assert (on-mirror (cartesian (path-graph 5) (complete 2))))
(assert (on-mirror (cartesian (path-graph 4) p3)))
(assert (on-mirror (graph-of 8 (list (product (#:a 0) (#:b 1)) (product (#:a 1) (#:b 2)) (product (#:a 2) (#:b 3)) (product (#:a 3) (#:b 4))
                                     (product (#:a 4) (#:b 0)) (product (#:a 0) (#:b 5)) (product (#:a 5) (#:b 6)) (product (#:a 6) (#:b 7))))))

; Parts. Not joined at all: each drawn alone (a triangle and a pentagon: no edge crosses).
(define apart graph (beside (cycle 3) c5))
(assert (= (crossings apart (symmetric apart)) 0))
(assert (= (size (induced apart (list 3 4 5 6 7))) 5))
; Joined by an edge: cut there, into the three and the five.
(define tied graph (with-edges apart (list (product (#:a 0) (#:b 3)))))
(assert (same (cut tied 1) (list 0 0 0 1 1 1 1 1)))
(assert (= (crossings tied (in-parts tied 1)) 0))
(assert (same (extract (in-parts tied 0) #:x) (extract (symmetric tied) #:x)))
; Two cubes joined by two edges: no cut of one edge, one of two, and no crossing.
(define cubes graph (with-edges (beside (cube 3) (cube 3)) (list (product (#:a 0) (#:b 8)) (product (#:a 1) (#:b 9)))))
(assert (same (cut cubes 1) (the ints nil)))
(assert (same (cut cubes 2) (list 0 0 0 0 0 0 0 0 1 1 1 1 1 1 1 1)))
(assert (= (crossings cubes (in-parts cubes 2)) 0))
; Two of Petersen's graph joined by an edge between their first vertices: each drawn with that
; vertex outermost and pointed at the other, so the two are one picture and its reflection:
; vertex i and vertex i+10 are as far each side of one upright line (to a fifth of a pixel).
(define two graph (with-edges (beside (petersen) (petersen)) (list (product (#:a 0) (#:b 10)))))
(define twop placing (in-parts two 1))
(assert (= (crossings two twop) 10))
(define* reflected (subr spin (ints int int) bool)
  (lambda (l i total)
    (cond ((>= i 10) #t)
          ((> (- (+ (at l i) (at l (+ i 10))) total) 2) #f)
          ((< (- (+ (at l i) (at l (+ i 10))) total) -2) #f)
          (else (reflected l (+ i 1) total)))))
(assert (reflected (extract twop #:x) 0 (+ (at (extract twop #:x) 0) (at (extract twop #:x) 10))))
(assert (= (at (extract twop #:y) 0) (at (extract twop #:y) 10)))
; Three K 4 in a chain: each by thirds, about a vertex that joins it to nothing else, so that
; both ends of the middle one's edges to the others are outermost: no edge crosses.
(define chain graph (with-edges (beside (complete 4) (beside (complete 4) (complete 4)))
                                (list (product (#:a 3) (#:b 4)) (product (#:a 7) (#:b 8)))))
(assert (= (crossings chain (in-parts chain 1)) 0))
; No piece smaller than three: a path of five has no cut; one of six is cut in the middle.
(assert (same (cut (path-graph 5) 1) (the ints nil)))
(assert (same (cut (path-graph 6) 1) (list 0 0 0 1 1 1)))
; A ladder can be cut, but its pieces have no turn: it is drawn whole, as its mirror has it.
(define ladder graph (cartesian (path-graph 5) (complete 2)))
(assert (not (null? (cut ladder 2))))
(assert (same (extract (in-parts ladder 2) #:x) (extract (symmetric ladder) #:x)))
(assert (same (extract (in-parts ladder 2) #:y) (extract (symmetric ladder) #:y)))
(tagcase (write-out "pure: ok\n") (#:done u #u) (#:failed e #u))
