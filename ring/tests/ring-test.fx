;;; ring/ring.fx: where a graph's nodes are put, and that its constraints hold there.

(define kit-macros (load-module "../../kit/macros.fx"))
(import-with-syntax kit-macros (only loop))
(define abs (subr pure (int) int) (lambda (k) (if (< k 0) (- 0 k) k)))
(define ring (load-module "../ring.fx"))
(import ring edge arrow link group as-tree by-distance above left-of same-row same-column top bottom leftmost rightmost x>= y>= rightward
        graph-places graph-boxes graph-drawing (type items names placing drawing places-list box boxes-list))

(define* x-of (subr spin (places-list string) int)
  (lambda (ps l) (cond ((null? ps) -1000000) ((string=? (extract (car ps) #:label) l) (extract (car ps) #:x)) (else (x-of (cdr ps) l)))))
(define* y-of (subr spin (places-list string) int)
  (lambda (ps l) (cond ((null? ps) -1000000) ((string=? (extract (car ps) #:label) l) (extract (car ps) #:y)) (else (y-of (cdr ps) l)))))
(define* at (subr spin (items) places-list)
  (lambda (is) (tagcase (graph-places (the names nil) is) (#:places p p) (#:conflict w (the places-list nil)))))
(define* conflict (subr spin (items) string)
  (lambda (is) (tagcase (graph-places (the names nil) is) (#:places p "") (#:conflict w w))))

(define* boxes (subr spin (items) boxes-list)
  (lambda (is) (tagcase (graph-boxes (the names nil) is) (#:boxes b b) (#:conflict w (the boxes-list nil)))))
(define* box-of (subr spin (boxes-list string) box)
  (lambda (bs l)
    (cond ((null? bs) (product (#:label "") (#:x 0) (#:y 0) (#:w 0) (#:h 0)))
          ((string=? (extract (car bs) #:label) l) (car bs))
          (else (box-of (cdr bs) l)))))
"Whether the middle of node `l` is within box `b`."
(define* within (subr spin (places-list box string) bool)
  (lambda (ps b l)
    (and (> (x-of ps l) (extract b #:x)) (< (x-of ps l) (+ (extract b #:x) (extract b #:w)))
         (> (y-of ps l) (extract b #:y)) (< (y-of ps l) (+ (extract b #:y) (extract b #:h))))))
"Whether two boxes have no point in common."
(define* clear (subr pure (box box) bool)
  (lambda (a b)
    (or (<= (+ (extract a #:x) (extract a #:w)) (extract b #:x)) (<= (+ (extract b #:x) (extract b #:w)) (extract a #:x))
        (<= (+ (extract a #:y) (extract a #:h)) (extract b #:y)) (<= (+ (extract b #:y) (extract b #:h)) (extract a #:y)))))
"Whether no two of the nodes `ls` are within 56 across and 32 down of each other (a node is that size at least)."
(define* spread-out (subr spin (places-list names) bool)
  (lambda (ps ls)
    (cond ((null? ls) #t)
          ((loop near spin ((rest names (cdr ls))) bool
             (cond ((null? rest) #f)
                   ((and (< (abs (- (x-of ps (car ls)) (x-of ps (car rest)))) 56) (< (abs (- (y-of ps (car ls)) (y-of ps (car rest)))) 32)) #t)
                   (else (near (cdr rest)))))
           #f)
          (else (spread-out ps (cdr ls))))))

"Groups: each one's nodes in its box and no other node; no two boxes over
each other. `is` has groups g and h (a, b, c in g; d, e in h) and a node z."
(define* check-groups (subr spin (items) unit)
  (lambda (is)
    (let* ((p (at is)) (b (boxes is)) (g (box-of b "g")) (h (box-of b "h")))
      (begin
        (assert (string=? (conflict is) ""))
        (assert (and (within p g "a") (within p g "b") (within p g "c")))
        (assert (and (within p h "d") (within p h "e")))
        (assert (not (or (within p g "d") (within p g "e") (within p g "z"))))
        (assert (not (or (within p h "a") (within p h "b") (within p h "c") (within p h "z"))))
        (assert (clear g h))
        (assert (spread-out p (list "a" "b" "c" "d" "e" "z")))))))

(define* check-more (subr spin () unit)
  (lambda ()
    (let ((grouped (list (arrow "a" "d") (arrow "d" "b") (arrow "b" "e") (arrow "e" "c") (arrow "z" "b") (arrow "a" "z") (arrow "c" "a")
                         (group "g" (list "a" "b" "c")) (group "h" (list "d" "e"))))
          (tree (list as-tree (arrow "r" "a") (arrow "r" "b") (arrow "r" "c") (arrow "a" "a1") (arrow "a" "a2") (arrow "c" "c1")
                      (arrow "c" "c2") (arrow "c" "c3") (arrow "c2" "deep"))))
      (begin
        ;; Groups, in rows down and across, as a tree, and by distance; and with a constraint between the groups' nodes.
        (check-groups grouped)
        (check-groups (cons rightward grouped))
        (check-groups (cons as-tree grouped))
        (check-groups (cons by-distance grouped))
        (check-groups (append grouped (list (left-of "e" "a") (above "z" "d"))))
        (check-groups (cons by-distance (append grouped (list (left-of "e" "a") (above "z" "d")))))
        ;; A node is in one group.
        (assert (string=? (conflict (list (group "g" (list "a" "b")) (group "h" (list "b" "c")))) "(group h ...): b is in a group before it"))
        ;; A tree: a node over the middle of its first and last; one child straight under; leaves of one node level.
        (let ((p (at tree)))
          (begin (assert (<= (abs (- (* 2 (x-of p "r")) (+ (x-of p "a") (x-of p "c")))) 1))     ; a pixel is whole
                 (assert (<= (abs (- (* 2 (x-of p "a")) (+ (x-of p "a1") (x-of p "a2")))) 1))
                 (assert (<= (abs (- (* 2 (x-of p "c")) (+ (x-of p "c1") (x-of p "c3")))) 1))
                 (assert (= (x-of p "c2") (x-of p "deep")))
                 (assert (< (x-of p "a2") (x-of p "b")))
                 (assert (< (x-of p "b") (x-of p "c1")))
                 (assert (= (y-of p "a1") (y-of p "c3")))))
        ;; A tree's constraints hold, the tree giving way.
        (let ((p (at (append tree (list (left-of "c" "a") (x>= "b" "r" 300))))))
          (begin (assert (< (x-of p "c") (x-of p "a")))
                 (assert (>= (- (x-of p "b") (x-of p "r")) 300))))
        ;; By distance: constraints hold, nodes are clear of each other, and a conflict is named.
        (let* ((web (list by-distance (link "a" "b") (link "b" "c") (link "c" "d") (link "d" "a") (link "a" "c") (link "d" "e") (arrow "e" "e")))
               (p (at web))
               (q (at (append web (list (same-row "a" "c") (left-of "c" "a") (above "e" "b") (same-column "b" "d") (y>= "d" "b" 250))))))
          (begin (assert (spread-out p (list "a" "b" "c" "d" "e")))
                 (assert (spread-out q (list "a" "b" "c" "d" "e")))
                 (assert (= (y-of q "a") (y-of q "c")))
                 (assert (< (x-of q "c") (x-of q "a")))
                 (assert (< (y-of q "e") (y-of q "b")))
                 (assert (= (x-of q "b") (x-of q "d")))
                 (assert (>= (- (y-of q "d") (y-of q "b")) 250))))
        (assert (string=? (conflict (list by-distance (link "a" "b") (left-of "a" "b") (left-of "b" "a"))) "(left-of b a)"))
        ;; Two that must be in one column, and are joined, are apart down it.
        (let ((p (at (list by-distance (link "a" "b") (same-column "a" "b")))))
          (begin (assert (= (x-of p "a") (x-of p "b")))
                 (assert (>= (abs (- (y-of p "a") (y-of p "b"))) 32))))))))

(define* check (subr spin () unit)
  (lambda ()
    (let* ((chain (list (arrow "a" "b") (arrow "b" "c") (arrow "a" "d")))
           (p (at chain)))
      (begin
        ;; The arrows alone: each head a row below its tail; a chain straight down; b and d either side of a.
        (assert (< (y-of p "a") (y-of p "b")))
        (assert (< (y-of p "b") (y-of p "c")))
        (assert (= (y-of p "b") (y-of p "d")))
        (assert (= (x-of p "b") (x-of p "c")))
        (assert (= (+ (x-of p "b") (x-of p "d")) (* 2 (x-of p "a"))))
        ;; Across the page: a row is a column.
        (let ((q (at (cons rightward chain))))
          (begin (assert (< (x-of q "a") (x-of q "b")))
                 (assert (= (x-of q "b") (x-of q "d")))
                 (assert (= (y-of q "b") (y-of q "c")))))
        ;; Constraints hold where the arrows alone would not have it so.
        (let ((q (at (append chain (list (left-of "d" "b") (same-row "c" "d") (same-column "a" "c") (x>= "b" "d" 200))))))
          (begin (assert (< (x-of q "d") (x-of q "b")))
                 (assert (= (y-of q "c") (y-of q "d")))
                 (assert (= (x-of q "a") (x-of q "c")))
                 (assert (>= (- (x-of q "b") (x-of q "d")) 200))))
        ;; An arrow gives way to a constraint: c above a, so b -> c still points down, and a -> b too; a is last.
        (let ((q (at (append (list (above "c" "a")) chain))))
          (begin (assert (< (y-of q "c") (y-of q "a")))
                 (assert (< (y-of q "a") (y-of q "b")))))
        ;; The extremes; a distance down the page, which moves the rows apart; a negative gap, an upper bound.
        (let ((q (at (append chain (list (top "d") (bottom "b") (leftmost "c") (rightmost "a") (y>= "b" "a" 300))))))
          (begin (assert (<= (y-of q "d") (y-of q "a")))
                 (assert (>= (y-of q "b") (y-of q "c")))
                 (assert (<= (x-of q "c") (x-of q "d")))
                 (assert (>= (x-of q "a") (x-of q "b")))
                 (assert (>= (- (y-of q "b") (y-of q "a")) 300))))
        (let ((q (at (append chain (list (x>= "d" "b" 0) (x>= "b" "d" -100))))))
          (begin (assert (>= (x-of q "d") (x-of q "b")))
                 (assert (<= (- (x-of q "d") (x-of q "b")) 100))))
        ;; A cycle of arrows is no conflict: the arrow that closes it goes round.
        (assert (string=? (conflict (list (arrow "a" "b") (arrow "b" "a"))) ""))
        ;; Constraints that cannot all hold: the first that could not be added, as it was written.
        (assert (string=? (conflict (list (above "a" "b") (above "b" "c") (above "c" "a"))) "(above c a)"))
        (assert (string=? (conflict (list (left-of "a" "b") (same-column "b" "a"))) "(same-column b a)"))
        (assert (string=? (conflict (list (arrow "a" "b") (same-row "a" "b") (y>= "b" "a" 10))) "(y>= b a 10)"))
        (assert (string=? (conflict (list (top "a") (above "b" "a"))) "(above b a)"))
        ;; Two in one row cannot be in one column: said, with the order found.
        (assert (not (string=? (conflict (list (same-row "a" "b") (same-column "a" "b"))) "")))
        ;; No nodes at all is a drawing.
        (assert (tagcase (graph-drawing "" (the names nil) (the items nil)) (#:svg s #t) (#:conflict w #f)))))))
(check)
(check-more)
(write-out "ring: ok\n")
