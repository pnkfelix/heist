;;; ring.fx: ring, a graph drawn: boxes and the arrows between them, laid
;;; out (in rows, as a tree, or by distance), as an SVG image; with
;;; constraints on where things go, and groups of nodes in boxes.
;;;
;;;   (graph-chart "A request"
;;;     ((rd "read") (ck "check") (rn "run") (no "refuse"))
;;;     (edge rd ck "forms")
;;;     (edge ck rn "typed")
;;;     (dashed-edge ck no "an error")
;;;     (state no)
;;;     (same-row rn no)          ; constraints: where things go
;;;     (left-of rn no))
;;;
;;; is the graph's SVG, a string (blueprint/svg.fx's `show!` prints it for
;;; the editor to draw; `save!` writes a file). The names are variables,
;;; each bound to its node, so a name mistyped is refused when checked. The
;;; items are expressions, of type `item`, so a program may compute them:
;;; `(graph-svg title nodes items)` is the same from lists. A node is known
;;; by its label; one an item names that the list lacks is added.
;;;
;;; The items:
;;;   what there is   `edge` (an arrow, with words), `arrow` (without),
;;;                   `dashed-edge`; `node` (a box, as a node is unless
;;;                   said) and `state` (round ends)
;;;                   `link` (a line with no head); `group` (nodes in a
;;;                   box of their own, named, no other node in it)
;;;   how             `in-rows` (as it is unless said), `as-tree`,
;;;                   `by-distance` (no rows: for a graph with no flow)
;;;   which way       `downward` (as it is unless said), `rightward`
;;;   constraints     `above`, `left-of` (clear of each other, that way);
;;;                   `same-row`, `same-column` (their middles level);
;;;                   `top`, `bottom`, `leftmost`, `rightmost` (no node
;;;                   further that way); `x>=`, `y>=` (the language under
;;;                   them all: `(x>= b a 40)` is x(b) >= x(a) + 40, of
;;;                   the nodes' middles, in pixels, y downwards)
;;;
;;; The constraints must hold, and the layout is the best found among
;;; those where they do; arrows are what it would like, and give way: an
;;; arrow that cannot point with the flow (it closes a cycle with those
;;; before it, or a constraint says otherwise) is drawn going round. If
;;; the constraints cannot all hold, there is no drawing: `graph-drawing`
;;; says which one could not be added to those before it, and `graph-svg`
;;; is a picture that says so. docs/ring.md has the method.
;;;
;;; A module file of no state: (define ring (load-module "ring/ring.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define svg (load-module "../blueprint/svg.fx"))
      (import svg ink line-colour box-fill warn text-size small-size text-width rect line path text label arrow-head svg-doc))
(hide (define solve (load-module "solve.fx"))
      (import solve at-least least greatest near satisfiable? (type constraint constraints solved)))
(hide (define stress (load-module "stress.fx"))
      (import stress settle))

(define-type item
  (sumof (#:node (productof (#:label string) (#:shape int)))
         (#:edge (productof (#:from string) (#:to string) (#:text string) (#:dashed bool) (#:head bool)))
         (#:group (productof (#:label string) (#:members (listof string acyclic))))
         (#:style int)
         (#:differ (productof (#:axis int) (#:a string) (#:b string) (#:gap int) (#:clear bool) (#:say string)))
         (#:same (productof (#:axis int) (#:a string) (#:b string) (#:say string)))
         (#:extreme (productof (#:side int) (#:of string) (#:say string)))
         (#:flow int)))
(define-type items (listof item acyclic))
(define-type names (listof string acyclic))
"A drawing, or the constraint that could not be added to those before it."
(define-type drawing (sumof (#:svg string) (#:conflict string)))

"A node's label, and its middle in the picture."
(define-type place (productof (#:label string) (#:x int) (#:y int)))
(define-type places-list (listof place acyclic))
(define-type placing (sumof (#:places places-list) (#:conflict string)))
"A group's label, and its box in the picture: its corner and size."
(define-type box (productof (#:label string) (#:x int) (#:y int) (#:w int) (#:h int)))
(define-type boxes-list (listof box acyclic))
(define-type boxing (sumof (#:boxes boxes-list) (#:conflict string)))
(hide (define-type laid (sumof (#:ok (productof (#:svg string) (#:boxes boxes-list) (#:places places-list))) (#:conflict string))))

(hide (define-type ints (listof int acyclic)))
(hide (define-type rows (listof ints acyclic)))
(hide (define-type arc (productof (#:u int) (#:v int) (#:text string) (#:dashed bool) (#:head bool))))
;; A group: its label, its nodes' numbers.
(hide (define-type cluster (productof (#:label string) (#:members ints))))
(hide (define-type clusters (listof cluster acyclic)))
(hide (define-type arcs (listof arc acyclic)))
(hide (define-type point (productof (#:x int) (#:y int))))
(hide (define-type keyed (productof (#:key int) (#:v int))))
(hide (define-type keyeds (listof keyed acyclic)))
;; A constraint as asked: coordinate(b) - coordinate(a) >= gap on axis 0 (x) or 1 (y);
;; `clear`: the gap is what keeps the two boxes clear of each other.
(hide (define-type want (productof (#:axis int) (#:a int) (#:b int) (#:gap int) (#:clear bool) (#:say string))))
(hide (define-type wants (listof want acyclic)))
(hide (define-type named (productof (#:c constraint) (#:say string))))
(hide (define-type nameds (listof named acyclic)))
;; An arrow's part between a row (`r`) and the next: `u` above, `v` below; `w`, how much it wants to be straight.
(hide (define-type seg (productof (#:u int) (#:v int) (#:w int) (#:r int))))
(hide (define-type segs (listof seg acyclic)))
(hide (define-type pair (productof (#:a int) (#:b int))))
(hide (define-type pairs (listof pair acyclic)))
(hide (define-type placed (sumof (#:values ints) (#:conflict string))))
(hide (define-type ranked (sumof (#:ok (productof (#:ranks ints) (#:bent ints))) (#:conflict string))))
(hide (define-type inked (productof (#:lines string) (#:words string))))

"An arrow from `a` to `b`, with words `t`."
(define edge (subr pure (string string string) item)
  (lambda (a b t) (sum #:edge (product (#:from a) (#:to b) (#:text t) (#:dashed #f) (#:head #t)))))
"An arrow from `a` to `b`."
(define arrow (subr pure (string string) item)
  (lambda (a b) (sum #:edge (product (#:from a) (#:to b) (#:text "") (#:dashed #f) (#:head #t)))))
"A line between `a` and `b`, with no head: they are joined, neither first."
(define link (subr pure (string string) item)
  (lambda (a b) (sum #:edge (product (#:from a) (#:to b) (#:text "") (#:dashed #f) (#:head #f)))))
"A dashed arrow from `a` to `b`, with words `t`."
(define dashed-edge (subr pure (string string string) item)
  (lambda (a b t) (sum #:edge (product (#:from a) (#:to b) (#:text t) (#:dashed #t) (#:head #t)))))
"Node `a` is a box."
(define node (subr pure (string) item) (lambda (a) (sum #:node (product (#:label a) (#:shape 0)))))
"Node `a` has round ends, as a state does."
(define state (subr pure (string) item) (lambda (a) (sum #:node (product (#:label a) (#:shape 1)))))

"The nodes `members` are a group: drawn in a box of their own, named
`label`, with no other node in it. A node is in one group at most."
(define group (subr pure (string (listof string acyclic)) item)
  (lambda (label members) (sum #:group (product (#:label label) (#:members members)))))

"How the graph is laid out. `in-rows` (as it is unless said): in rows, each
arrow to a row further on. `as-tree`: in rows, each node over the middle
of what its arrows go to, and each part of the tree as near the next as it
may be. `by-distance`: no rows; two nodes as far apart on the page as they
are in the graph, as nearly as may be."
(define in-rows item (sum #:style 0))
(define as-tree item (sum #:style 1))
(define by-distance item (sum #:style 2))

"The flow is down the page: an arrow points to a row below."
(define downward item (sum #:flow 0))
"The flow is across the page: an arrow points to a column further right."
(define rightward item (sum #:flow 1))

(hide (define said (subr pure (string string string) string)
  (lambda (word a b) (string-append "(" word " " a (if (string=? b "") "" " ") b ")"))))

"`a` is above `b`, clear of it."
(define above (subr pure (string string) item)
  (lambda (a b) (sum #:differ (product (#:axis 1) (#:a a) (#:b b) (#:gap 0) (#:clear #t) (#:say (said "above" a b))))))
"`a` is left of `b`, clear of it."
(define left-of (subr pure (string string) item)
  (lambda (a b) (sum #:differ (product (#:axis 0) (#:a a) (#:b b) (#:gap 0) (#:clear #t) (#:say (said "left-of" a b))))))
"`a` and `b` are level: their middles at one height."
(define same-row (subr pure (string string) item)
  (lambda (a b) (sum #:same (product (#:axis 1) (#:a a) (#:b b) (#:say (said "same-row" a b))))))
"`a` and `b` are in line: their middles one above the other."
(define same-column (subr pure (string string) item)
  (lambda (a b) (sum #:same (product (#:axis 0) (#:a a) (#:b b) (#:say (said "same-column" a b))))))
"x(b) >= x(a) + gap, of the nodes' middles, in pixels."
(define x>= (subr pure (string string int) item)
  (lambda (b a gap) (sum #:differ (product (#:axis 0) (#:a a) (#:b b) (#:gap gap) (#:clear #f)
                                           (#:say (said "x>=" b (string-append a " " (int->string gap))))))))
"y(b) >= y(a) + gap, of the nodes' middles, in pixels, y downwards."
(define y>= (subr pure (string string int) item)
  (lambda (b a gap) (sum #:differ (product (#:axis 1) (#:a a) (#:b b) (#:gap gap) (#:clear #f)
                                           (#:say (said "y>=" b (string-append a " " (int->string gap))))))))
"No node's middle is higher than `a`'s."
(define top (subr pure (string) item) (lambda (a) (sum #:extreme (product (#:side 0) (#:of a) (#:say (said "top" a ""))))))
"No node's middle is lower than `a`'s."
(define bottom (subr pure (string) item) (lambda (a) (sum #:extreme (product (#:side 1) (#:of a) (#:say (said "bottom" a ""))))))
"No node's middle is further left than `a`'s."
(define leftmost (subr pure (string) item) (lambda (a) (sum #:extreme (product (#:side 2) (#:of a) (#:say (said "leftmost" a ""))))))
"No node's middle is further right than `a`'s."
(define rightmost (subr pure (string) item) (lambda (a) (sum #:extreme (product (#:side 3) (#:of a) (#:say (said "rightmost" a ""))))))

;; ---- Lists, as arrays: the graphs are small.

(hide (define index-of (subr spin (names string) int)
  (lambda (ns s)
    (loop go spin ((ns names ns) (i int 0)) int
      (cond ((null? ns) -1) ((string=? (car ns) s) i) (else (go (cdr ns) (+ i 1))))))))
(hide (define with-name (subr spin (names string) names)
  (lambda (ns s) (if (>= (index-of ns s) 0) ns (append ns (list s))))))
(hide (define nth (subr spin (ints int) int)
  (lambda (l i) (cond ((null? l) 0) ((= i 0) (car l)) (else (nth (cdr l) (- i 1)))))))
(hide (define set-nth (subr spin (ints int int) ints)
  (lambda (l i v) (cond ((null? l) nil) ((= i 0) (cons v (cdr l))) (else (cons (car l) (set-nth (cdr l) (- i 1) v)))))))
(hide (define zeros (subr spin (int) ints) (lambda (k) (if (<= k 0) nil (cons 0 (zeros (- k 1)))))))
(hide (define abs (subr pure (int) int) (lambda (k) (if (< k 0) (- 0 k) k))))
(hide (define greatest-of (subr spin (ints) int)
  (lambda (l) (loop go spin ((l ints l) (m int 0)) int (if (null? l) m (go (cdr l) (max m (car l))))))))
(hide (define n (subr pure (int) string) (lambda (k) (int->string k))))
(hide (define member? (subr spin (ints int) bool)
  (lambda (l x) (cond ((null? l) #f) ((= (car l) x) #t) (else (member? (cdr l) x))))))
(hide (define fill-of (subr spin (int int) ints) (lambda (k x) (if (<= k 0) nil (cons x (fill-of (- k 1) x))))))

;; ---- What the items say.

"The nodes: those listed, then those only the items name."
(hide (define all-names (subr spin (names items) names)
  (lambda (ns is)
    (loop go spin ((ns names ns) (is items is)) names
      (if (null? is) ns
          (go (tagcase (car is)
                (#:node k (with-name ns (extract k #:label)))
                (#:edge e (with-name (with-name ns (extract e #:from)) (extract e #:to)))
                (#:differ d (with-name (with-name ns (extract d #:a)) (extract d #:b)))
                (#:same d (with-name (with-name ns (extract d #:a)) (extract d #:b)))
                (#:extreme x (with-name ns (extract x #:of)))
                (#:group g (loop each spin ((ms names (extract g #:members)) (ns names ns)) names
                             (if (null? ms) ns (each (cdr ms) (with-name ns (car ms))))))
                (#:style s ns)
                (#:flow f ns))
              (cdr is)))))))

"The items' arrows, by their nodes' numbers."
(hide (define arcs-of (subr spin (names items) arcs)
  (lambda (ns is)
    (loop go spin ((is items is)) arcs
      (if (null? is) nil
          (tagcase (car is)
            (#:edge e (cons (product (#:u (index-of ns (extract e #:from))) (#:v (index-of ns (extract e #:to)))
                                     (#:text (extract e #:text)) (#:dashed (extract e #:dashed)) (#:head (extract e #:head)))
                            (go (cdr is))))
            (#:node k (go (cdr is)))
            (#:differ d (go (cdr is)))
            (#:same d (go (cdr is)))
            (#:extreme x (go (cdr is)))
            (#:group g (go (cdr is)))
            (#:style s (go (cdr is)))
            (#:flow f (go (cdr is)))))))))

"Each node's shape."
(hide (define shapes-of (subr spin (names items) ints)
  (lambda (ns is)
    (loop go spin ((is items is) (acc ints (zeros (length ns)))) ints
      (if (null? is) acc
          (go (cdr is)
              (tagcase (car is)
                (#:node k (set-nth acc (index-of ns (extract k #:label)) (extract k #:shape)))
                (#:edge e acc) (#:differ d acc) (#:same d acc) (#:extreme x acc) (#:group g acc) (#:style s acc) (#:flow f acc))))))))

"Whether the flow is down the page: what the last such item says."
(hide (define down? (subr spin (items) bool)
  (lambda (is)
    (loop go spin ((is items is) (down bool #t)) bool
      (if (null? is) down
          (go (cdr is)
              (tagcase (car is)
                (#:flow f (= f 0))
                (#:node k down) (#:edge e down) (#:differ d down) (#:same d down) (#:extreme x down)
                (#:group g down) (#:style s down))))))))

"How the graph is laid out (0 in rows, 1 as a tree, 2 by distance): what the last such item says."
(hide (define style-of (subr spin (items) int)
  (lambda (is)
    (loop go spin ((is items is) (style int 0)) int
      (if (null? is) style
          (go (cdr is)
              (tagcase (car is)
                (#:style s s)
                (#:node k style) (#:edge e style) (#:differ d style) (#:same d style) (#:extreme x style)
                (#:group g style) (#:flow f style))))))))

"The items' groups, by their nodes' numbers: those with a node in them."
(hide (define groups-of (subr spin (names items) clusters)
  (lambda (ns is)
    (loop go spin ((is items is)) clusters
      (if (null? is) nil
          (tagcase (car is)
            (#:group g
              (let ((ms (loop each spin ((ms names (extract g #:members)) (acc ints nil)) ints
                          (if (null? ms) (reverse acc)
                              (let ((v (index-of ns (car ms))))
                                (each (cdr ms) (if (member? acc v) acc (cons v acc))))))))
                (if (null? ms) (go (cdr is)) (cons (product (#:label (extract g #:label)) (#:members ms)) (go (cdr is))))))
            (#:node k (go (cdr is))) (#:edge e (go (cdr is))) (#:differ d (go (cdr is))) (#:same d (go (cdr is)))
            (#:extreme x (go (cdr is))) (#:style s (go (cdr is))) (#:flow f (go (cdr is)))))))))

"Each node's group, by its number among the groups (-1: none), for `count`
nodes; or, if a node is in two, what to say of it."
(hide (define-type grouping (sumof (#:of ints) (#:conflict string))))
(hide (define grouping-of (subr spin (names clusters) grouping)
  (lambda (ns gs)
    (loop go spin ((gs clusters gs) (g int 0) (of ints (loop fill spin ((k int (length ns))) ints (if (<= k 0) nil (cons -1 (fill (- k 1))))))) grouping
      (if (null? gs) (sum #:of of)
          (let ((clash (loop each spin ((ms ints (extract (car gs) #:members))) int
                         (cond ((null? ms) -1) ((>= (nth of (car ms)) 0) (car ms)) (else (each (cdr ms)))))))
            (if (>= clash 0)
                (sum #:conflict (string-append "(group " (extract (car gs) #:label) " ...): "
                                               (loop name spin ((ns names ns) (i int clash)) string
                                                 (cond ((null? ns) "") ((= i 0) (car ns)) (else (name (cdr ns) (- i 1)))))
                                               " is in a group before it"))
                (go (cdr gs) (+ g 1)
                    (loop each spin ((ms ints (extract (car gs) #:members)) (of ints of)) ints
                      (if (null? ms) of (each (cdr ms) (set-nth of (car ms) g))))))))))))

"The items' constraints, in order, by their nodes' numbers: each a
difference on an axis. A level pair is two; an extreme is one for every
other node."
(hide (define wants-of (subr spin (names items) wants)
  (lambda (ns is)
    (let ((count (length ns))
          (one (lambda ((axis int) (a int) (b int) (gap int) (clear bool) (say string))
                 (product (#:axis axis) (#:a a) (#:b b) (#:gap gap) (#:clear clear) (#:say say)))))
      (loop go spin ((is items is)) wants
        (if (null? is) nil
            (tagcase (car is)
              (#:differ d
                (cons (one (extract d #:axis) (index-of ns (extract d #:a)) (index-of ns (extract d #:b))
                           (extract d #:gap) (extract d #:clear) (extract d #:say))
                      (go (cdr is))))
              (#:same d
                (let ((a (index-of ns (extract d #:a))) (b (index-of ns (extract d #:b))))
                  (cons (one (extract d #:axis) a b 0 #f (extract d #:say))
                        (cons (one (extract d #:axis) b a 0 #f (extract d #:say)) (go (cdr is))))))
              (#:extreme x
                (let* ((side (extract x #:side)) (a (index-of ns (extract x #:of)))
                       (axis (if (< side 2) 1 0)) (first (or (= side 0) (= side 2))))
                  (append (loop each spin ((v int 0)) wants
                            (cond ((>= v count) nil)
                                  ((= v a) (each (+ v 1)))
                                  (else (cons (if first (one axis a v 0 #f (extract x #:say)) (one axis v a 0 #f (extract x #:say)))
                                              (each (+ v 1))))))
                          (go (cdr is)))))
              (#:node k (go (cdr is)))
              (#:edge e (go (cdr is)))
              (#:group g (go (cdr is)))
              (#:style s (go (cdr is)))
              (#:flow f (go (cdr is))))))))))

"What is said of the first of `asked` that cannot hold with `base` and
those before it, over `count` unknowns; \"\" if all can."
(hide (define first-conflict (subr spin (int constraints nameds) string)
  (lambda (count base asked)
    (loop go spin ((cs constraints base) (asked nameds asked)) string
      (if (null? asked) ""
          (let ((more (cons (extract (car asked) #:c) cs)))
            (if (satisfiable? count more) (go more (cdr asked)) (extract (car asked) #:say))))))))

(hide (define values-of (subr pure (solved ints) ints)
  (lambda (s otherwise) (tagcase s (#:values v v) (#:cycle u otherwise)))))

;; ---- Rows: which row each node is in.

"Each node's row, and which arrows are bent (1 or 0, by the arrow's
number): the constraints along the flow first, which must hold; then each
arrow in turn asks that its head be a row after its tail, and is bent if
that cannot hold with the constraints and the arrows before it. A node is
in the first row it may be in."
(hide (define rank (subr spin (int arcs wants int) ranked)
  (lambda (count es ws axis)
    (let* ((asked (loop go spin ((ws wants ws)) nameds
                    (if (null? ws) nil
                        (let ((w (car ws)))
                          ;; A gap below zero says nothing of rows: it is met, or not, when the rows are placed.
                          (if (or (not (= (extract w #:axis) axis)) (and (not (extract w #:clear)) (< (extract w #:gap) 0)))
                              (go (cdr ws))
                              (cons (product (#:c (at-least (extract w #:b) (extract w #:a)
                                                            (if (or (extract w #:clear) (> (extract w #:gap) 0)) 1 0)))
                                             (#:say (extract w #:say)))
                                    (go (cdr ws))))))))
           (bad (first-conflict count (the constraints nil) asked)))
      (if (not (string=? bad "")) (sum #:conflict bad)
          (let ((must (loop go spin ((a nameds asked)) constraints (if (null? a) nil (cons (extract (car a) #:c) (go (cdr a)))))))
            (loop go spin ((rest arcs es) (cs constraints must) (bent ints nil)) ranked
              (if (null? rest)
                  (sum #:ok (product (#:ranks (values-of (least count (zeros count) cs) (zeros count))) (#:bent (reverse bent))))
                  (let* ((e (car rest)) (u (extract e #:u)) (v (extract e #:v)))
                    (if (= u v) (go (cdr rest) cs (cons 0 bent))
                        (let ((more (cons (at-least v u 1) cs)))
                          (if (satisfiable? count more) (go (cdr rest) more (cons 0 bent))
                              (go (cdr rest) cs (cons 1 bent))))))))))))))

"For each arrow, the rows between its ends (none for a bent one, or one
to its own node): it has a place in each, to pass through."
(hide (define between (subr spin (arcs ints ints) ints)
  (lambda (es bent ranks)
    (loop go spin ((es arcs es) (k int 0)) ints
      (if (null? es) nil
          (let* ((e (car es)) (u (extract e #:u)) (v (extract e #:v)))
            (cons (if (or (= u v) (= (nth bent k) 1)) 0 (max 0 (- (- (nth ranks v) (nth ranks u)) 1)))
                  (go (cdr es) (+ k 1)))))))))

;; ---- Order: who is next to whom in a row.

(hide (define before? (subr spin (pairs int int) bool)
  (lambda (ps a b)
    (loop go spin ((ps pairs ps)) bool
      (cond ((null? ps) #f)
            ((and (= (extract (car ps) #:a) a) (= (extract (car ps) #:b) b)) #t)
            (else (go (cdr ps))))))))

"Pairs `ps` (a before b), with every pair that follows from two of them."
(hide (define closure (subr spin (pairs) pairs)
  (lambda (ps)
    (loop again spin ((ps pairs ps)) pairs
      (let ((more (loop outer spin ((xs pairs ps) (acc pairs ps)) pairs
                    (if (null? xs) acc
                        (outer (cdr xs)
                               (loop inner spin ((ys pairs ps) (acc pairs acc)) pairs
                                 (if (null? ys) acc
                                     (let ((a (extract (car xs) #:a)) (b (extract (car xs) #:b))
                                           (c (extract (car ys) #:a)) (d (extract (car ys) #:b)))
                                       (inner (cdr ys)
                                              (if (and (= b c) (not (= a d)) (not (before? acc a d)))
                                                  (cons (product (#:a a) (#:b d)) acc)
                                                  acc))))))))))
        (if (= (length more) (length ps)) ps (again more)))))))

"Row `row` with what must come before another before it, and otherwise
as it was."
(hide (define in-order (subr spin (ints pairs) ints)
  (lambda (row pre)
    (if (null? pre) row
        (loop go spin ((row ints row) (res ints nil)) ints
          (if (null? row) res
              (go (cdr row)
                  (loop put spin ((res ints res)) ints
                    (cond ((null? res) (list (car row)))
                          ((before? pre (car row) (car res)) (cons (car row) res))
                          (else (cons (car res) (put (cdr res)))))))))))))

(hide (define insert-keyed (subr spin (keyed keyeds) keyeds)
  (lambda (x l)
    (cond ((null? l) (list x))
          ((< (extract x #:key) (extract (car l) #:key)) (cons x l))
          (else (cons (car l) (insert-keyed x (cdr l))))))))

"Each node's place in its row, from the rows."
(hide (define places (subr spin (rows int) ints)
  (lambda (rs total)
    (loop go spin ((rs rows rs) (pos ints (zeros total))) ints
      (if (null? rs) pos
          (go (cdr rs)
              (loop each spin ((r ints (car rs)) (i int 0) (pos ints pos)) ints
                (if (null? r) pos (each (cdr r) (+ i 1) (set-nth pos (car r) i))))))))))

"Node `v`'s block: its group (the groups numbered after the nodes), or itself."
(hide (define block (subr spin (ints int int) int)
  (lambda (blk total v) (let ((g (nth blk v))) (if (< g 0) v (+ total g))))))

"Row `row` with each group's nodes together (where the middle of them
was), what must come before another before it (`before`, of blocks; `pre`,
of nodes), and otherwise as it was."
(hide (define tidy (subr spin (ints ints int int pairs pairs) ints)
  (lambda (row blk total groups before pre)
    (if (= groups 0) (in-order row pre)
        (let* ((blocks (loop go spin ((r ints row) (acc ints nil)) ints
                         (if (null? r) (reverse acc)
                             (let ((b (block blk total (car r)))) (go (cdr r) (if (member? acc b) acc (cons b acc)))))))
               (sorted (loop go spin ((bs ints blocks) (acc keyeds nil)) keyeds
                         (if (null? bs) acc
                             (let ((at (loop each spin ((r ints row) (i int 0) (total-i int 0) (k int 0)) int
                                         (cond ((null? r) (if (= k 0) 0 (quotient (* total-i 1000) k)))
                                               ((= (block blk total (car r)) (car bs)) (each (cdr r) (+ i 1) (+ total-i i) (+ k 1)))
                                               (else (each (cdr r) (+ i 1) total-i k))))))
                               (go (cdr bs) (insert-keyed (product (#:key at) (#:v (car bs))) acc))))))
               (ordered (in-order (loop go spin ((l keyeds sorted)) ints (if (null? l) nil (cons (extract (car l) #:v) (go (cdr l))))) before)))
          (loop go spin ((bs ints ordered)) ints
            (if (null? bs) nil
                (append (in-order (loop each spin ((r ints row)) ints
                                    (cond ((null? r) nil)
                                          ((= (block blk total (car r)) (car bs)) (cons (car r) (each (cdr r))))
                                          (else (each (cdr r)))))
                                  pre)
                        (go (cdr bs))))))))))

"What must come before what, of blocks: `lifted` (what the constraints
say), and the groups in one order, which every row keeps (by the middle of
where each group's nodes are in the rows `rs`, as far as `lifted` allows)."
(hide (define block-order (subr spin (rows ints int int pairs) pairs)
  (lambda (rs blk total groups lifted)
    (if (= groups 0) lifted
        (let* ((pos (places rs total))
               (sorted (loop go spin ((g int 0) (acc keyeds nil)) keyeds
                         (if (>= g groups) acc
                             (let ((at (loop each spin ((v int 0) (total-i int 0) (k int 0)) int
                                         (cond ((>= v total) (if (= k 0) 0 (quotient (* total-i 1000) k)))
                                               ((= (nth blk v) g) (each (+ v 1) (+ total-i (nth pos v)) (+ k 1)))
                                               (else (each (+ v 1) total-i k))))))
                               (go (+ g 1) (insert-keyed (product (#:key at) (#:v (+ total g))) acc))))))
               (line (in-order (loop go spin ((l keyeds sorted)) ints (if (null? l) nil (cons (extract (car l) #:v) (go (cdr l))))) lifted)))
          (closure (append (loop outer spin ((l ints line)) pairs
                             (if (null? l) nil
                                 (append (loop inner spin ((m ints (cdr l))) pairs
                                           (if (null? m) nil (cons (product (#:a (car l)) (#:b (car m))) (inner (cdr m)))))
                                         (outer (cdr l)))))
                           lifted)))))))

"How many pairs of arrows' parts cross, with the rows as `rs`."
(hide (define crossings (subr spin (rows segs int) int)
  (lambda (rs ss total)
    (let* ((pos (places rs total))
           (ends (loop go spin ((ss segs ss)) keyeds     ; a part as (its row * 4096 + place above, place below)
                   (if (null? ss) nil
                       (let ((s (car ss)))
                         (cons (product (#:key (+ (* (extract s #:r) 4096) (nth pos (extract s #:u)))) (#:v (nth pos (extract s #:v))))
                               (go (cdr ss))))))))
      (loop outer spin ((xs keyeds ends) (count int 0)) int
        (if (null? xs) count
            (outer (cdr xs)
                   (loop inner spin ((ys keyeds (cdr xs)) (count int count)) int
                     (if (null? ys) count
                         (let ((a (extract (car xs) #:key)) (b (extract (car xs) #:v))
                               (c (extract (car ys) #:key)) (d (extract (car ys) #:v)))
                           (inner (cdr ys)
                                  (if (and (= (quotient a 4096) (quotient c 4096))
                                           (or (and (< a c) (> b d)) (and (> a c) (< b d))))
                                      (+ count 1) count))))))))))))

(hide (define row-at (subr spin (rows int) ints)
  (lambda (rs i) (cond ((null? rs) nil) ((= i 0) (car rs)) (else (row-at (cdr rs) (- i 1)))))))
(hide (define set-row (subr spin (rows int ints) rows)
  (lambda (rs i row) (cond ((null? rs) nil) ((= i 0) (cons row (cdr rs))) (else (cons (car rs) (set-row (cdr rs) (- i 1) row)))))))

"Rows `rs` swept once, down (each row put in the order of the middle of
what each of its nodes joins in the row above) or up (below): a node that
joins nothing there keeps its place; what must come before another does."
(hide (define sweep (subr spin (rows segs int int ints int pairs pairs bool) rows)
  (lambda (rs ss total depth blk groups before pre down)
    (loop go spin ((r int (if down 1 (- depth 1))) (rs rows rs)) rows
      (if (or (< r 0) (> r depth)) rs
          (let* ((pos (places rs total))
                 (keyed (loop each spin ((row ints (row-at rs r)) (i int 0) (acc keyeds nil)) keyeds
                          (if (null? row) acc
                              (let* ((v (car row))
                                     (near (loop near spin ((ss segs ss) (total int 0) (k int 0)) point
                                             (if (null? ss) (product (#:x total) (#:y k))
                                                 (let* ((s (car ss))
                                                        (other (cond ((and down (= (extract s #:v) v) (= (extract s #:r) (- r 1))) (extract s #:u))
                                                                     ((and (not down) (= (extract s #:u) v) (= (extract s #:r) r)) (extract s #:v))
                                                                     (else -1))))
                                                   (if (>= other 0) (near (cdr ss) (+ total (nth pos other)) (+ k 1))
                                                       (near (cdr ss) total k))))))
                                     (key (if (= (extract near #:y) 0) (* i 1000)
                                              (quotient (* (extract near #:x) 1000) (extract near #:y)))))
                                ;; Later ones after equal earlier ones: inserted from the last back.
                                (each (cdr row) (+ i 1) (cons (product (#:key key) (#:v v)) acc))))))
                 (sorted (loop each spin ((l keyeds keyed) (acc keyeds nil)) keyeds
                           (if (null? l) acc (each (cdr l) (insert-keyed (car l) acc)))))
                 (row (tidy (loop each spin ((l keyeds sorted)) ints (if (null? l) nil (cons (extract (car l) #:v) (each (cdr l)))))
                            blk total groups before pre)))
            (go (if down (+ r 1) (- r 1)) (set-row rs r row))))))))

"The rows, each in an order with few crossings: from the nodes' own order,
swept down and up in turn, the one with the fewest crossings kept. Each
group's nodes are together in a row, and the groups in one order in all."
(hide (define order (subr spin (segs ints int ints int pairs pairs) rows)
  (lambda (ss ranks total blk groups lifted pre)
    (let* ((depth (greatest-of ranks))
           (tidied (lambda ((rs rows))
                     (let ((before (block-order rs blk total groups lifted)))
                       (loop go spin ((rs rows rs)) rows
                         (if (null? rs) nil (cons (tidy (car rs) blk total groups before pre) (go (cdr rs))))))))
           (first (tidied (loop go spin ((r int 0)) rows
                            (if (> r depth) nil
                                (cons (loop each spin ((v int 0)) ints
                                        (cond ((>= v total) nil) ((= (nth ranks v) r) (cons v (each (+ v 1)))) (else (each (+ v 1)))))
                                      (go (+ r 1))))))))
      (loop go spin ((i int 0) (rs rows first) (best rows first) (fewest int (crossings first ss total))) rows
        (if (or (>= i 8) (= fewest 0)) best
            (let* ((before (block-order rs blk total groups lifted))
                   ;; A sweep leaves its first row as it was: every row is put by this round's order of groups.
                   (next (loop each spin ((rs rows (sweep rs ss total depth blk groups before pre (= (remainder i 2) 0)))) rows
                           (if (null? rs) nil (cons (tidy (car rs) blk total groups before pre) (each (cdr rs))))))
                   (c (crossings next ss total)))
              (if (< c fewest) (go (+ i 1) next next c) (go (+ i 1) next best fewest)))))))))

;; ---- Places: where along its row each node is, and where each row is.

"The middle of sorted `l`: of an even number, half way between its two
middle ones."
(hide (define median (subr spin (ints) int)
  (lambda (l)
    (let ((k (length l)))
      (if (= (remainder k 2) 1) (nth l (quotient k 2))
          (quotient (+ (nth l (- (quotient k 2) 1)) (nth l (quotient k 2))) 2))))))

(hide (define insert-int (subr spin (int ints) ints)
  (lambda (x l) (cond ((null? l) (list x)) ((<= x (car l)) (cons x l)) (else (cons (car l) (insert-int x (cdr l))))))))

"Where each node would like to be, the others being at `x`: the median of
what it is joined to in the row above (`way` 0), below (1) or either (2),
a part that wants to be straight counted as often as its weight; where it
is, if it is joined to nothing there."
(hide (define wanted-places (subr spin (segs ints int int) ints)
  (lambda (ss x total way)
    (loop go spin ((v int 0) (x-here ints x)) ints
      (if (or (>= v total) (null? x-here)) nil
          (let ((near (loop each spin ((ss segs ss) (acc ints nil)) ints
                        (if (null? ss) acc
                            (let* ((s (car ss))
                                   (other (cond ((and (= (extract s #:v) v) (not (= way 1))) (extract s #:u))
                                                ((and (= (extract s #:u) v) (not (= way 0))) (extract s #:v))
                                                (else -1))))
                              (if (< other 0) (each (cdr ss) acc)
                                  (let ((at (nth x other)))
                                    (each (cdr ss)
                                          (loop more spin ((k int (extract s #:w)) (acc ints acc)) ints
                                            (if (<= k 0) acc (more (- k 1) (insert-int at acc))))))))))))
            (cons (if (null? near) (car x-here) (median near)) (go (+ v 1) (cdr x-here)))))))))

"Each node's middle across the flow: next to its neighbours in its row and
no nearer (a node's `rooms` kept free past it); as the constraints across
the flow (`asked`) say; and, with that, drawn towards where it would like
to be: `tree`, if that is given, and else the middle of what it is joined
to (the middle of four one-sided layouts).

After the nodes, two more for each group: its box's near edge and its far
one. A group's nodes are within them (`pad` past the near edge, 10 before
the far one), the box is `mins` wide at least, and what is next to the
group in a row is clear of them. The nodes from `solid` on are groups'
places in rows they have nothing in: each would be at the middle of its
group's nodes."
(hide (define across (subr spin (rows segs int int int ints ints nameds ints int ints int ints) placed)
  (lambda (rs ss count solid total sizes rooms asked blk groups mins pad tree)
    (let ((bad (first-conflict total (the constraints nil) asked))
          (n2 (+ total (* 2 groups)))
          (near-of (lambda ((g int)) (+ total (* 2 g))))
          (far-of (lambda ((g int)) (+ (+ total (* 2 g)) 1)))
          (half (lambda ((v int)) (quotient (nth sizes v) 2))))
      (if (not (string=? bad "")) (sum #:conflict bad)
          (let* ((real (lambda ((v int)) (< v count)))
                 (apart (loop go spin ((rs rows rs)) constraints
                          (if (null? rs) nil
                              (append (loop each spin ((r ints (car rs))) constraints
                                        (if (or (null? r) (null? (cdr r))) nil
                                            (let ((a (car r)) (b (car (cdr r))))
                                              (cons (at-least b a (+ (+ (quotient (+ (nth sizes a) (nth sizes b)) 2) (nth rooms a))
                                                                     (if (and (real a) (real b)) 30 16)))
                                                    (each (cdr r))))))
                                      (go (cdr rs))))))
                 (fence (if (= groups 0) (the constraints nil)
                            (append
                              (loop go spin ((v int 0)) constraints
                                (if (>= v total) nil
                                    (let ((g (nth blk v)))
                                      (if (< g 0) (go (+ v 1))
                                          (cons (at-least v (near-of g) (+ (half v) pad))
                                                (cons (at-least (far-of g) v (+ (+ (half v) (nth rooms v)) 10))
                                                      (go (+ v 1))))))))
                              (loop go spin ((g int 0) (m ints mins)) constraints
                                (if (null? m) nil (cons (at-least (far-of g) (near-of g) (car m)) (go (+ g 1) (cdr m)))))
                              (loop go spin ((rs rows rs)) constraints
                                (if (null? rs) nil
                                    (append (loop each spin ((r ints (car rs))) constraints
                                              (if (or (null? r) (null? (cdr r))) nil
                                                  (let* ((a (car r)) (b (car (cdr r))) (ga (nth blk a)) (gb (nth blk b)))
                                                    (cond ((= ga gb) (each (cdr r)))
                                                          ((and (>= ga 0) (>= gb 0)) (cons (at-least (near-of gb) (far-of ga) 14) (each (cdr r))))
                                                          ((>= ga 0) (cons (at-least b (far-of ga) (+ (half b) 12)) (each (cdr r))))
                                                          (else (cons (at-least (near-of gb) a (+ (+ (half a) (nth rooms a)) 12)) (each (cdr r))))))))
                                            (go (cdr rs))))))))
                 (all (append (loop go spin ((a nameds asked)) constraints (if (null? a) nil (cons (extract (car a) #:c) (go (cdr a)))))
                              (append apart fence)))
                 ;; What the groups' edges are held to, the nodes wanted at `w`: going up, a near edge
                 ;; no lower than its nodes would have it, the far one wherever that puts it; going
                 ;; down, the other way about.
                 (edges (lambda ((w ints) (up bool))
                          (loop go spin ((g int 0)) ints
                            (if (>= g groups) nil
                                (let ((lo (loop each spin ((v int 0) (m int 1000000)) int
                                            (cond ((>= v total) m)
                                                  ((= (nth blk v) g) (each (+ v 1) (min m (- (- (nth w v) (half v)) pad))))
                                                  (else (each (+ v 1) m)))))
                                      (hi (loop each spin ((v int 0) (m int -1000000)) int
                                            (cond ((>= v total) m)
                                                  ((= (nth blk v) g) (each (+ v 1) (max m (+ (+ (nth w v) (half v)) (+ (nth rooms v) 10)))))
                                                  (else (each (+ v 1) m))))))
                                  (if up (cons lo (cons -1000000 (go (+ g 1)))) (cons 1000000 (cons hi (go (+ g 1)))))))))))
            (tagcase (least n2 (zeros n2) all)
              (#:cycle u (sum #:conflict (if (= groups 0) "the constraints across the flow, with the order found for the rows"
                                             "the constraints across the flow, with the groups and the order found for the rows")))
              (#:values start
                ;; Four layouts, each one-sided: every node at the median of what it joins above (or
                ;; below), unless its neighbours push it right (or left). Each keeps lines straight
                ;; on its side; the middle of the four is a solution too, and leans no way.
                (let* ((rounds (if (null? tree) (+ (length rs) 2) 1))
                       (one (lambda ((up bool) (way int))
                              (loop go spin ((i int 0) (x ints start)) ints
                                (if (>= i rounds) x
                                    (let* ((w (if (null? tree) (wanted-places ss x total way) tree))
                                           (w (if (= total solid) w
                                                  (loop go spin ((v int 0) (rest ints w)) ints
                                                    (cond ((null? rest) nil)
                                                          ((< v solid) (cons (car rest) (go (+ v 1) (cdr rest))))
                                                          (else
                                                           (let ((m (loop each spin ((u int 0) (t int 0) (k int 0)) int
                                                                      (cond ((>= u solid) (if (= k 0) (car rest) (quotient t k)))
                                                                            ((= (nth blk u) (nth blk v)) (each (+ u 1) (+ t (nth w u)) (+ k 1)))
                                                                            (else (each (+ u 1) t k))))))
                                                             (cons m (go (+ v 1) (cdr rest)))))))))
                                           (w (if (= groups 0) w (append w (edges w up)))))
                                      (go (+ i 1) (values-of (if up (least n2 w all) (greatest n2 w all)) x)))))))
                       (a (one #t 0)) (b (one #f 0)) (c (if (null? tree) (one #t 1) a)) (d (if (null? tree) (one #f 1) b)))
                  (sum #:values
                    (loop go spin ((a ints a) (b ints b) (c ints c) (d ints d)) ints
                      (if (or (null? a) (null? b) (null? c) (null? d)) nil
                          (let ((t (+ (+ (car a) (car b)) (+ (car c) (car d)))))
                            ;; Rounded down, below zero too.
                            (cons (if (< t 0) (- 0 (quotient (- 3 t) 4)) (quotient t 4))
                                  (go (cdr a) (cdr b) (cdr c) (cdr d))))))))))))))))

"Each row's middle along the flow: clear of the row before (and `extra`
more, by the row before's number), and as the constraints along the flow
that give a distance say, and `more` (of rows)."
(hide (define along (subr spin (ints ints int wants int ints constraints) placed)
  (lambda (ranks thick depth ws axis extra more)
    (let* ((rows-apart (append more
                         (loop go spin ((r int 0) (t ints thick)) constraints
                           (if (or (>= r depth) (null? t) (null? (cdr t))) nil
                               (cons (at-least (+ r 1) r (+ (+ (quotient (+ (car t) (car (cdr t))) 2) 46) (nth extra r))) (go (+ r 1) (cdr t)))))))
           (asked (loop go spin ((ws wants ws)) nameds
                    (if (null? ws) nil
                        (let* ((w (car ws)) (ra (nth ranks (extract w #:a))) (rb (nth ranks (extract w #:b))))
                          (if (or (not (= (extract w #:axis) axis)) (extract w #:clear) (= ra rb)) (go (cdr ws))
                              (cons (product (#:c (at-least rb ra (extract w #:gap))) (#:say (extract w #:say))) (go (cdr ws))))))))
           (bad (first-conflict (+ depth 1) rows-apart asked)))
      (if (not (string=? bad "")) (sum #:conflict bad)
          (sum #:values (values-of (least (+ depth 1) (zeros (+ depth 1))
                                          (append (loop go spin ((a nameds asked)) constraints
                                                    (if (null? a) nil (cons (extract (car a) #:c) (go (cdr a)))))
                                                  rows-apart))
                                   (zeros (+ depth 1)))))))))

;; ---- A tree: each node over the middle of what is under it.

(hide (define-type points (listof point acyclic)))
;; A part of a tree laid out: its outline (for each row from its top, how far it reaches
;; either side of its top node's middle), and each node's place from its parent's.
(hide (define-type part (productof (#:outline points) (#:rel ints))))
(hide (define-type hung (productof (#:outline points) (#:offs ints) (#:rel ints))))

"Whether `v` is under some node in `kids` (pairs: a node, one under it)."
(hide (define parent-of (subr spin (pairs int) int)
  (lambda (kids v)
    (cond ((null? kids) -1) ((= (extract (car kids) #:b) v) (extract (car kids) #:a)) (else (parent-of (cdr kids) v))))))
(hide (define children (subr spin (pairs int) ints)
  (lambda (kids p)
    (cond ((null? kids) nil)
          ((= (extract (car kids) #:a) p) (cons (extract (car kids) #:b) (children (cdr kids) p)))
          (else (children (cdr kids) p))))))
"`p`'s children, in the order of their places `pos` in their row (as `kids` has them, where those are equal)."
(hide (define children-by (subr spin (pairs ints int) ints)
  (lambda (kids pos p)
    (loop go spin ((cs ints (children kids p)) (acc keyeds nil)) ints
      (if (null? cs) (loop out spin ((l keyeds acc)) ints (if (null? l) nil (cons (extract (car l) #:v) (out (cdr l)))))
          (go (cdr cs) (insert-keyed (product (#:key (nth pos (car cs))) (#:v (car cs))) acc)))))))
"`v`, then all under it: each of its children with what is under that."
(hide (define under (subr spin (pairs ints int) ints)
  (lambda (kids pos v)
    (cons v (loop go spin ((cs ints (children-by kids pos v))) ints
              (if (null? cs) nil (append (under kids pos (car cs)) (go (cdr cs)))))))))

"A tree's rows: each in the order a walk of the trees meets its nodes, so
that no two of the tree's arrows cross; then with the groups together and
the constraints' order, as any rows are; and, where that moved a node,
walked again with each node's children as they then are, so that what is
under a node moved goes with it."
(hide (define tree-rows (subr spin (pairs ints int ints int pairs pairs) rows)
  (lambda (kids ranks total blk groups lifted pre)
    (let ((depth (greatest-of ranks)))
      (loop again spin ((k int 0) (pos ints (zeros total))) rows
        (let* ((walk (loop go spin ((v int 0)) ints
                       (cond ((>= v total) nil)
                             ((>= (parent-of kids v) 0) (go (+ v 1)))
                             (else (append (under kids pos v) (go (+ v 1)))))))
               (raw (loop go spin ((r int 0)) rows
                      (if (> r depth) nil
                          (cons (loop each spin ((w ints walk)) ints
                                  (cond ((null? w) nil) ((= (nth ranks (car w)) r) (cons (car w) (each (cdr w)))) (else (each (cdr w)))))
                                (go (+ r 1))))))
               (before (block-order raw blk total groups lifted))
               (rs (loop go spin ((rs rows raw)) rows
                     (if (null? rs) nil (cons (tidy (car rs) blk total groups before pre) (go (cdr rs)))))))
          (if (> k depth) rs (again (+ k 1) (places rs total)))))))))

(hide (define moved (subr spin (points int) points)
  (lambda (o by)
    (if (null? o) nil
        (cons (product (#:x (+ (extract (car o) #:x) by)) (#:y (+ (extract (car o) #:y) by))) (moved (cdr o) by))))))
"Outline `l` with `r`, moved `off`, beside it."
(hide (define beside (subr spin (points points int) points)
  (lambda (l r off)
    (cond ((null? l) (moved r off))
          ((null? r) l)
          (else (cons (product (#:x (min (extract (car l) #:x) (+ (extract (car r) #:x) off)))
                               (#:y (max (extract (car l) #:y) (+ (extract (car r) #:y) off))))
                      (beside (cdr l) (cdr r) off)))))))
"How far right of outline `l`'s middle `r`'s must be, to be clear of it in every row both have."
(hide (define reach (subr spin (points points) int)
  (lambda (l r)
    (loop go spin ((l points l) (r points r) (m int 0)) int
      (if (or (null? l) (null? r)) m
          (go (cdr l) (cdr r) (max m (- (extract (car l) #:y) (extract (car r) #:x)))))))))

"The tree under `v` laid out: its children (in their row's order) as near
each other as they may be, `v` over the middle of the first and the last."
(hide (define lay (subr spin (pairs ints ints ints int int ints) part)
  (lambda (kids pos sizes rooms count v rel)
    (let* ((cs (children-by kids pos v))
           (m (if (< v count) 15 8))
           ;; Half its size, rounded up: two halves are then no less than the rows' own gap.
           (own (product (#:x (- 0 (+ (quotient (+ (nth sizes v) 1) 2) m))) (#:y (+ (+ (quotient (+ (nth sizes v) 1) 2) (nth rooms v)) m))))
           (below (loop go spin ((cs ints cs) (acc points nil) (offs ints nil) (rel ints rel)) hung
                    (if (null? cs) (product (#:outline acc) (#:offs (reverse offs)) (#:rel rel))
                        (let* ((p (lay kids pos sizes rooms count (car cs) rel))
                               (off (if (null? acc) 0 (reach acc (extract p #:outline)))))
                          (go (cdr cs) (beside acc (extract p #:outline) off) (cons off offs) (extract p #:rel))))))
           (offs (extract below #:offs))
           (mid (if (null? offs) 0 (quotient (+ (car offs) (nth offs (- (length offs) 1))) 2)))
           (rel (loop go spin ((cs ints cs) (o ints offs) (rel ints (extract below #:rel))) ints
                  (if (or (null? cs) (null? o)) rel (go (cdr cs) (cdr o) (set-nth rel (car cs) (- (car o) mid)))))))
      (product (#:outline (cons own (moved (extract below #:outline) (- 0 mid)))) (#:rel rel))))))

(hide (define place-from (subr spin (pairs ints int) int)
  (lambda (kids rel v)
    (let ((p (parent-of kids v))) (+ (nth rel v) (if (< p 0) 0 (place-from kids rel p)))))))

"Where a tree would have each node, across the flow: the trees side by
side, each laid out as `lay` does."
(hide (define tree-places (subr spin (pairs rows ints int int ints ints) ints)
  (lambda (kids rs ranks total count sizes rooms)
    (let* ((pos (places rs total))
           (rel (loop go spin ((v int 0) (acc points nil) (rel ints (zeros total))) ints
                  (cond ((>= v total) rel)
                        ((>= (parent-of kids v) 0) (go (+ v 1) acc rel))
                        (else
                         (let* ((p (lay kids pos sizes rooms count v rel))
                                ;; A tree whose top is not in the first row: nothing of it in the rows before.
                                (outline (loop pad spin ((k int (nth ranks v))) points
                                           (if (<= k 0) (extract p #:outline)
                                               (cons (product (#:x 10000000) (#:y -10000000)) (pad (- k 1))))))
                                (off (if (null? acc) 0 (reach acc outline))))
                           (go (+ v 1) (beside acc outline off) (set-nth (extract p #:rel) v off))))))))
      (loop go spin ((v int 0)) ints
        (if (>= v total) nil (cons (place-from kids rel v) (go (+ v 1)))))))))

;; ---- The drawing.

"Where the line from the middle of a box (its middle, half its width and
height) towards (tx, ty) leaves the box."
(hide (define leave (subr pure (int int int int int int) point)
  (lambda (cx cy hw hh tx ty)
    (let ((dx (- tx cx)) (dy (- ty cy)))
      (cond ((and (= dx 0) (= dy 0)) (product (#:x cx) (#:y cy)))
            ((> (* (abs dx) hh) (* (abs dy) hw))
             (product (#:x (if (> dx 0) (+ cx hw) (- cx hw))) (#:y (+ cy (quotient (* dy hw) (abs dx))))))
            (else
             (product (#:x (+ cx (quotient (* dx hh) (abs dy)))) (#:y (if (> dy 0) (+ cy hh) (- cy hh))))))))))

"An arrow's head, if it has one."
(hide (define tip (subr spin (bool int int int int) string)
  (lambda (head x y dx dy) (if head (arrow-head x y dx dy line-colour #f) ""))))

"The groups' boxes, each with its name at its top."
(hide (define draw-groups (subr spin (boxes-list) string)
  (lambda (bs)
    (loop go spin ((bs boxes-list bs) (acc string "")) string
      (if (null? bs) acc
          (let ((b (car bs)))
            (go (cdr bs)
                (string-append acc
                  (rect (extract b #:x) (extract b #:y) (extract b #:w) (extract b #:h) 6 "#f1f2ed" "#aab0bb")
                  (text (+ (extract b #:x) 8) (+ (extract b #:y) 15) "start" small-size line-colour (extract b #:label))))))))))

(hide (define node-width (subr pure (string) int) (lambda (s) (max 56 (+ (text-width s text-size) 24)))))
(hide (define node-height int 32))

"A picture that says the constraints cannot all hold, and which could not
be added."
(hide (define conflict-svg (subr spin (string string) string)
  (lambda (title what)
    (let ((w (+ 32 (max (text-width what text-size) (max (text-width title (+ text-size 1)) (text-width "cannot hold with the constraints before it:" text-size))))))
      (svg-doc w 92
               (string-append (text 16 28 "start" (+ text-size 1) ink title)
                              (text 16 52 "start" text-size warn "cannot hold with the constraints before it:")
                              (text 16 74 "start" text-size ink what)))))))

"The graph laid out and drawn: `title` (none if empty), the nodes in
order, the items. Its SVG, and each node with its middle's place in the
picture; or, if the constraints cannot all hold, what is said of the first
that could not be added to those before it."
(hide (define lay-rows (subr spin (string names items clusters ints bool) laid)
  (lambda (title ns is gs of tree)
    (let* ((count (length ns))
           (groups (length gs))
           (es (arcs-of ns is))
           (shapes (shapes-of ns is))
           (ws (wants-of ns is))
           (down (down? is))
           (flow-axis (if down 1 0)))
      (tagcase (rank count es ws flow-axis)
        (#:conflict what (sum #:conflict what))
        (#:ok ranked
          (let* ((bent (extract ranked #:bent))
                 (real-ranks (extract ranked #:ranks))
                 ;; An arrow over several rows has a place in each row between: a node of no box,
                 ;; numbered after the nodes, `firsts` saying each arrow's first.
                 (mids (between es bent real-ranks))
                 (firsts (loop go spin ((m ints mids) (at int count)) ints
                           (if (null? m) nil (cons at (go (cdr m) (+ at (car m)))))))
                 (total1 (loop go spin ((m ints mids) (t int count)) int (if (null? m) t (go (cdr m) (+ t (car m))))))
                 (ranks1 (append real-ranks
                                (loop each spin ((es arcs es) (m ints mids)) ints
                                  (if (null? es) nil
                                      (append (loop go spin ((i int 0)) ints
                                                (if (>= i (car m)) nil
                                                    (cons (+ (nth real-ranks (extract (car es) #:u)) (+ i 1)) (go (+ i 1)))))
                                              (each (cdr es) (cdr m)))))))
                 ;; An arrow between two nodes of one group is of the group, in the rows between.
                 (blk1 (append of
                               (loop each spin ((es arcs es) (m ints mids)) ints
                                 (if (null? es) nil
                                     (let ((g (nth of (extract (car es) #:u))))
                                       (append (fill-of (car m) (if (and (>= g 0) (= g (nth of (extract (car es) #:v)))) g -1))
                                               (each (cdr es) (cdr m))))))))
                 ;; Each group's first row and last.
                 (group-first (loop go spin ((g int 0)) ints
                                (if (>= g groups) nil
                                    (cons (loop each spin ((v int 0) (m int 1000000)) int
                                            (cond ((>= v count) m)
                                                  ((= (nth of v) g) (each (+ v 1) (min m (nth real-ranks v))))
                                                  (else (each (+ v 1) m))))
                                          (go (+ g 1))))))
                 (group-last (loop go spin ((g int 0)) ints
                               (if (>= g groups) nil
                                   (cons (loop each spin ((v int 0) (m int 0)) int
                                           (cond ((>= v count) m)
                                                 ((= (nth of v) g) (each (+ v 1) (max m (nth real-ranks v))))
                                                 (else (each (+ v 1) m))))
                                         (go (+ g 1))))))
                 ;; A group with nothing of its own in a row between its first and last has a place
                 ;; there all the same (a node of no size, after the arrows' places), so that what is
                 ;; in that row is to one side of the group or the other.
                 (spines (loop go spin ((g int 0)) pairs
                           (if (>= g groups) nil
                               (append (loop row spin ((r int (nth group-first g))) pairs
                                         (cond ((> r (nth group-last g)) nil)
                                               ((loop any spin ((v int 0)) bool
                                                  (cond ((>= v total1) #f)
                                                        ((and (= (nth blk1 v) g) (= (nth ranks1 v) r)) #t)
                                                        (else (any (+ v 1)))))
                                                (row (+ r 1)))
                                               (else (cons (product (#:a g) (#:b r)) (row (+ r 1))))))
                                       (go (+ g 1))))))
                 (total (+ total1 (length spines)))
                 (ranks (append ranks1 (loop go spin ((s pairs spines)) ints (if (null? s) nil (cons (extract (car s) #:b) (go (cdr s)))))))
                 (blk (append blk1 (loop go spin ((s pairs spines)) ints (if (null? s) nil (cons (extract (car s) #:a) (go (cdr s)))))))
                 (depth (greatest-of ranks))
                 ;; The arrows' parts, each between a row and the next: a bent arrow's too, if its ends are a row apart.
                 (segments (loop each spin ((es arcs es) (k int 0) (m ints mids) (f ints firsts)) segs
                             (if (null? es) nil
                                 (let* ((e (car es)) (u (extract e #:u)) (v (extract e #:v)) (mid (car m)) (first (car f))
                                        (ru (nth ranks u)) (rv (nth ranks v)))
                                   (append
                                     (cond ((= u v) nil)
                                           ((= (nth bent k) 1)
                                            (if (= (- ru rv) 1) (list (product (#:u v) (#:v u) (#:w 1) (#:r rv))) nil))
                                           (else
                                            (loop go spin ((i int 0)) segs
                                              (if (> i mid) nil
                                                  (cons (product (#:u (if (= i 0) u (+ first (- i 1))))
                                                                 (#:v (if (= i mid) v (+ first i)))
                                                                 (#:w (cond ((= mid 0) 1) ((or (= i 0) (= i mid)) 2) (else 4)))
                                                                 (#:r (+ ru i)))
                                                        (go (+ i 1)))))))
                                     (each (cdr es) (+ k 1) (cdr m) (cdr f)))))))
                 (widths (append (loop go spin ((ns names ns)) ints (if (null? ns) nil (cons (node-width (car ns)) (go (cdr ns)))))
                                 (loop go spin ((i int count)) ints (if (>= i total) nil (cons (if (< i total1) 8 0) (go (+ i 1)))))))
                 ;; A place an arrow passes through, across the flow: 8, but its first, where its words are, has room for them.
                 (passing (loop each spin ((es arcs es) (m ints mids)) ints
                            (if (null? es) nil
                                (append (loop go spin ((i int 0)) ints
                                          (if (>= i (car m)) nil
                                              (cons (if (and (= i 0) (not (string=? (extract (car es) #:text) "")))
                                                        (if down (+ (text-width (extract (car es) #:text) small-size) 10) 18)
                                                        8)
                                                    (go (+ i 1)))))
                                        (each (cdr es) (cdr m))))))
                 (passing (append passing (zeros (- total total1))))
                 (heights (loop go spin ((i int 0)) ints (if (>= i total) nil (cons (if (< i count) node-height 0) (go (+ i 1))))))
                 ;; A node's size across the flow, and along it.
                 (sizes (append (loop go spin ((i int 0) (w ints widths)) ints (if (>= i count) nil (cons (if down (car w) node-height) (go (+ i 1) (cdr w))))) passing))
                 (lengths (if down heights (loop go spin ((i int 0) (w ints widths)) ints (if (>= i total) nil (cons (if (< i count) (car w) 0) (go (+ i 1) (cdr w)))))))
                 (cross-asked (loop go spin ((ws wants ws)) nameds
                                (if (null? ws) nil
                                    (let ((w (car ws)))
                                      (if (= (extract w #:axis) flow-axis) (go (cdr ws))
                                          (let ((a (extract w #:a)) (b (extract w #:b)))
                                            (cons (product (#:c (at-least b a (if (extract w #:clear)
                                                                                  (+ (quotient (+ (nth sizes a) (nth sizes b)) 2) 30)
                                                                                  (extract w #:gap))))
                                                           (#:say (extract w #:say)))
                                                  (go (cdr ws)))))))))
                 (pre (closure (loop go spin ((ws wants ws)) pairs
                                 (if (null? ws) nil
                                     (let ((w (car ws)))
                                       ;; Not after: in one row, where two cannot be at one place, that is before.
                                       (if (and (not (= (extract w #:axis) flow-axis)) (or (extract w #:clear) (>= (extract w #:gap) 0)))
                                           (cons (product (#:a (extract w #:a)) (#:b (extract w #:b))) (go (cdr ws)))
                                           (go (cdr ws))))))))
                 (lifted (if (= groups 0) pre
                             (closure (loop go spin ((ps pairs pre)) pairs
                                        (if (null? ps) nil
                                            (let ((a (block blk total (extract (car ps) #:a))) (b (block blk total (extract (car ps) #:b))))
                                              (if (= a b) (go (cdr ps)) (cons (product (#:a a) (#:b b)) (go (cdr ps))))))))))
                 ;; As a tree: each node is under the tail of the first arrow to it (an arrow's places
                 ;; between, each under the one before).
                 (kids (if (not tree) (the pairs nil)
                           (loop each spin ((es arcs es) (k int 0) (m ints mids) (f ints firsts) (acc pairs nil)) pairs
                             (if (null? es) (reverse acc)
                                 (let* ((e (car es)) (u (extract e #:u)) (v (extract e #:v)) (mid (car m)) (first (car f)))
                                   (each (cdr es) (+ k 1) (cdr m) (cdr f)
                                         (if (or (= u v) (= (nth bent k) 1)) acc
                                             (loop go spin ((i int 0) (acc pairs acc)) pairs
                                               (if (> i mid) acc
                                                   (let ((p (if (= i 0) u (+ first (- i 1)))) (c (if (= i mid) v (+ first i))))
                                                     (go (+ i 1) (if (>= (parent-of acc c) 0) acc (cons (product (#:a p) (#:b c)) acc)))))))))))))
                 (rs (if tree (tree-rows kids ranks total blk groups lifted pre)
                         (order segments ranks total blk groups lifted pre)))
                 (loop-words (loop go spin ((es arcs es) (w ints (zeros total))) ints
                               (if (null? es) w
                                   (let ((e (car es)))
                                     (go (cdr es)
                                         (if (= (extract e #:u) (extract e #:v))
                                             (set-nth w (extract e #:u) (max (nth w (extract e #:u)) (+ 1 (text-width (extract e #:text) small-size))))
                                             w))))))
                 ;; The room kept free past a node, across the flow: for an arrow to itself (its loop, and
                 ;; down the page its words beside it).
                 (rooms (loop go spin ((w ints loop-words)) ints
                          (if (null? w) nil (cons (cond ((= (car w) 0) 0) (down (+ 34 (car w))) (else 46)) (go (cdr w))))))
                 (thick (loop go spin ((v int 0) (t ints (zeros (+ depth 1)))) ints
                          (if (>= v total) t (go (+ v 1) (set-nth t (nth ranks v) (max (nth t (nth ranks v)) (nth lengths v)))))))
                 ;; A group's box: past its nodes by 10, and on the side its name is (the top) by 24;
                 ;; as long as its name, that way.
                 (pad-cross (if down 10 24)) (pad-flow (if down 24 10))
                 (name-widths (loop go spin ((gs clusters gs)) ints
                                (if (null? gs) nil (cons (+ (text-width (extract (car gs) #:label) small-size) 16) (go (cdr gs))))))
                 (mins (if down name-widths (zeros groups)))
                 (thick (if down thick
                            (loop go spin ((g int 0) (w ints name-widths) (t ints thick)) ints
                              (if (null? w) t
                                  (go (+ g 1) (cdr w)
                                      (if (= (nth group-first g) (nth group-last g))
                                          (set-nth t (nth group-first g) (max (nth t (nth group-first g)) (- (car w) 20)))
                                          t))))))
                 (more (if down (the constraints nil)
                           (loop go spin ((g int 0) (w ints name-widths)) constraints
                             (if (null? w) nil
                                 (let ((f (nth group-first g)) (l (nth group-last g)))
                                   (if (= f l) (go (+ g 1) (cdr w))
                                       (cons (at-least l f (- (- (car w) 20) (quotient (+ (nth thick f) (nth thick l)) 2)))
                                             (go (+ g 1) (cdr w)))))))))
                 (start-pad (lambda ((r int)) (if (member? group-first r) pad-flow 0)))
                 (end-pad (lambda ((r int)) (if (member? group-last r) 10 0)))
                 (extra (loop go spin ((r int 0)) ints (if (>= r depth) nil (cons (+ (end-pad r) (start-pad (+ r 1))) (go (+ r 1))))))
                 (wanted (if tree (tree-places kids rs ranks total count sizes rooms) (the ints nil))))
            (tagcase (across rs segments count total1 total sizes rooms cross-asked blk groups mins pad-cross wanted)
              (#:conflict what (sum #:conflict what))
              (#:values raw
                (tagcase (along ranks thick depth ws flow-axis extra more)
                  (#:conflict what (sum #:conflict what))
                  (#:values row-at-flow
                    (let* (;; Each group's box, across the flow: round its nodes; if its name is longer, about
                           ;; their middle as far as the edges found for it allow.
                           (fences (loop go spin ((g int 0) (m ints mins)) points
                                     (if (null? m) nil
                                         (let* ((lo (loop each spin ((v int 0) (m int 1000000)) int
                                                      (cond ((>= v total) m)
                                                            ((= (nth blk v) g) (each (+ v 1) (min m (- (- (nth raw v) (quotient (nth sizes v) 2)) pad-cross))))
                                                            (else (each (+ v 1) m)))))
                                                (hi (loop each spin ((v int 0) (m int -1000000)) int
                                                      (cond ((>= v total) m)
                                                            ((= (nth blk v) g)
                                                             (each (+ v 1) (max m (+ (+ (nth raw v) (quotient (nth sizes v) 2)) (+ (nth rooms v) 10)))))
                                                            (else (each (+ v 1) m)))))
                                                (near (nth raw (+ total (* 2 g)))) (far (nth raw (+ (+ total (* 2 g)) 1))) (w (car m)))
                                           (cons (if (>= (- hi lo) w) (product (#:x lo) (#:y hi))
                                                     (let ((l (min lo (max near (min (- (quotient (+ lo hi) 2) (quotient w 2)) (- far w))))))
                                                       (product (#:x l) (#:y (max hi (+ l w))))))
                                                 (go (+ g 1) (cdr m)))))))
                           ;; Across the flow, from 0: the least edge of any box there.
                           (least-edge (loop go spin ((v int 0) (m int 1000000)) int
                                         (if (>= v total) (if (= total 0) 0 m) (go (+ v 1) (min m (- (nth raw v) (quotient (nth sizes v) 2)))))))
                           (least-edge (loop go spin ((f points fences) (m int least-edge)) int
                                         (if (null? f) m (go (cdr f) (min m (extract (car f) #:x))))))
                           (cross (loop go spin ((x ints raw)) ints (if (null? x) nil (cons (- (car x) least-edge) (go (cdr x))))))
                           (far (loop go spin ((v int 0) (m int 0)) int
                                  (if (>= v total) m (go (+ v 1) (max m (+ (+ (nth cross v) (quotient (nth sizes v) 2)) (nth rooms v)))))))
                           (far (loop go spin ((f points fences) (m int far)) int
                                  (if (null? f) m (go (cdr f) (max m (- (extract (car f) #:y) least-edge))))))
                           (words (loop go spin ((es arcs es) (w int 0)) int
                                    (if (null? es) w (go (cdr es) (max w (text-width (extract (car es) #:text) small-size))))))
                           ;; The bent arrows that go round (their ends in different rows), and those to their own node.
                           (turns (loop go spin ((es arcs es) (k int 0) (c int 0)) int
                                    (if (null? es) c
                                        (go (cdr es) (+ k 1)
                                            (if (and (= (nth bent k) 1) (not (= (nth ranks (extract (car es) #:u)) (nth ranks (extract (car es) #:v)))))
                                                (+ c 1) c)))))
                           (bends (loop go spin ((b ints bent) (any bool #f)) bool (if (null? b) any (go (cdr b) (or any (= (car b) 1))))))
                           (selves (loop go spin ((es arcs es) (any bool #f)) bool
                                     (if (null? es) any (go (cdr es) (or any (= (extract (car es) #:u) (extract (car es) #:v)))))))
                           (side (+ 20 (quotient words 2)))
                           (head (if (string=? title "") 16 46))
                           ;; Room past the far edge: the lanes of the arrows that go round, and an arrow to its own node.
                           (past (if (> turns 0) (+ (+ 24 (* 12 turns)) (if down (+ words 8) 14)) 0))
                           (channel (if bends 22 0))
                           (flow-0 (+ (+ (+ (if down head side) channel) (start-pad 0)) (quotient (if (null? thick) 0 (car thick)) 2)))
                           (cross-0 (if down side head))
                           (flow-end (+ (+ flow-0 (nth row-at-flow depth)) (+ (+ (quotient (nth thick depth) 2) channel) (end-pad depth))))
                           (width (if down (+ (+ cross-0 far) (+ past side)) (+ flow-end side)))
                           (height (if down (+ flow-end 16) (+ (+ cross-0 far) (+ past 16))))
                           ;; A place (along the flow, across it) as a point of the picture.
                           (px (lambda ((f int) (c int)) (if down (+ cross-0 c) (+ flow-0 f))))
                           (py (lambda ((f int) (c int)) (if down (+ flow-0 f) (+ cross-0 c))))
                           (at (lambda ((f int) (c int)) (string-append (n (px f c)) " " (n (py f c)))))
                           (flow-of (lambda ((v int)) (nth row-at-flow (nth ranks v))))
                           (x-of (lambda ((v int)) (px (flow-of v) (nth cross v))))
                           (y-of (lambda ((v int)) (py (flow-of v) (nth cross v))))
                           (hh (quotient node-height 2))
                           (group-boxes
                            (loop go spin ((gs clusters gs) (g int 0) (f points fences)) boxes-list
                              (if (or (null? gs) (null? f)) nil
                                  (let* ((r0 (nth group-first g)) (r1 (nth group-last g))
                                         (f0 (- (- (nth row-at-flow r0) (quotient (nth thick r0) 2)) pad-flow))
                                         (f1 (+ (+ (nth row-at-flow r1) (quotient (nth thick r1) 2)) 10))
                                         (c0 (- (extract (car f) #:x) least-edge)) (c1 (- (extract (car f) #:y) least-edge))
                                         (x (px f0 c0)) (y (py f0 c0)))
                                    (cons (product (#:label (extract (car gs) #:label)) (#:x x) (#:y y)
                                                   (#:w (- (px f1 c1) x)) (#:h (- (py f1 c1) y)))
                                          (go (cdr gs) (+ g 1) (cdr f)))))))
                           (boxes (loop go spin ((ns names ns) (v int 0) (acc string "")) string
                                    (if (null? ns) acc
                                        (let ((w (nth widths v)) (x (x-of v)) (y (y-of v)))
                                          (go (cdr ns) (+ v 1)
                                              (string-append acc
                                                (rect (- x (quotient w 2)) (- y hh) w node-height (if (= (nth shapes v) 1) hh 4) box-fill ink)
                                                (text x (+ y 5) "middle" text-size ink (car ns))))))))
                           ;; The way the flow goes, as a step of the picture.
                           (fx (if down 0 1)) (fy (if down 1 0))
                           (arrows
                            (loop go spin ((es arcs es) (k int 0) (turn int 0) (lines string "") (said string "")) inked
                              (if (null? es) (product (#:lines lines) (#:words said))
                                  (let* ((e (car es)) (u (extract e #:u)) (v (extract e #:v)) (t (extract e #:text)) (dashed (extract e #:dashed))
                                         (ux (x-of u)) (uy (y-of u)) (uw (quotient (nth widths u) 2))
                                         (vx (x-of v)) (vy (y-of v)) (vw (quotient (nth widths v) 2))
                                         (fu (flow-of u)) (fv (flow-of v)) (cu (nth cross u)) (cv (nth cross v))
                                         (ru (nth ranks u)) (rv (nth ranks v))
                                         (lu (quotient (nth lengths u) 2)) (lv (quotient (nth lengths v) 2)))
                                    (cond ((= u v)
                                           ;; To itself: a loop past its far side.
                                           (if down
                                               (let ((x (+ ux uw)))
                                                 (go (cdr es) (+ k 1) turn
                                                     (string-append lines
                                                       (path (string-append "M" (n x) " " (n (- uy 7)) " C" (n (+ x 34)) " " (n (- uy 22)) " "
                                                                            (n (+ x 34)) " " (n (+ uy 22)) " " (n x) " " (n (+ uy 7)))
                                                             line-colour dashed)
                                                       (tip (extract e #:head) x (+ uy 7) -10 -5))
                                                     (string-append said (text (+ x 30) (+ uy 4) "start" small-size ink t))))
                                               (let ((y (+ uy hh)))
                                                 (go (cdr es) (+ k 1) turn
                                                     (string-append lines
                                                       (path (string-append "M" (n (- ux 7)) " " (n y) " C" (n (- ux 22)) " " (n (+ y 30)) " "
                                                                            (n (+ ux 22)) " " (n (+ y 30)) " " (n (+ ux 7)) " " (n y))
                                                             line-colour dashed)
                                                       (tip (extract e #:head) (+ ux 7) y -5 -10))
                                                     (string-append said (text ux (+ y 36) "middle" small-size ink t))))))
                                          ((and (= (nth bent k) 1) (= ru rv))
                                           ;; Bent, in one row: over the row's near side, to the head's near side.
                                           (let* ((over (- (- fu (quotient (nth thick ru) 2)) 10)))
                                             (go (cdr es) (+ k 1) turn
                                                 (string-append lines
                                                   (path (string-append "M" (at (- fu lu) cu) " L" (at over cu) " L" (at over cv) " L" (at (- fv lv) cv))
                                                         line-colour dashed)
                                                   (tip (extract e #:head) (px (- fv lv) cv) (py (- fv lv) cv) fx fy))
                                                 (string-append said (label (px over (quotient (+ cu cv) 2)) (+ (py over (quotient (+ cu cv) 2)) 4) small-size ink t)))))
                                          ((= (nth bent k) 1)
                                           ;; Bent, back up the flow: out of its tail's far end, along a lane past
                                           ;; every row, and in at its head's near end.
                                           (let* ((out (+ (+ fu (quotient (nth thick ru) 2)) 12))
                                                  (in (- (- fv (quotient (nth thick rv) 2)) 12))
                                                  (lane (+ (+ far 24) (* 12 turn))))
                                             (go (cdr es) (+ k 1) (+ turn 1)
                                                 (string-append lines
                                                   (path (string-append "M" (at (+ fu lu) cu) " L" (at out cu) " L" (at out lane) " L" (at in lane)
                                                                        " L" (at in cv) " L" (at (- fv lv) cv))
                                                         line-colour dashed)
                                                   (tip (extract e #:head) (px (- fv lv) cv) (py (- fv lv) cv) fx fy))
                                                 (string-append said
                                                   (if down (text (+ (px 0 lane) 6) (+ (py (quotient (+ out in) 2) lane) 4) "start" small-size ink t)
                                                       (text (px (quotient (+ out in) 2) lane) (+ (py 0 lane) 12) "middle" small-size ink t))))))
                                          (else
                                           ;; With the flow: through its place in each row between.
                                           (let* ((m (nth mids k)) (first (nth firsts k))
                                                  (nx (if (= m 0) vx (x-of first))) (ny (if (= m 0) vy (y-of first)))
                                                  (qx (if (= m 0) ux (x-of (+ first (- m 1))))) (qy (if (= m 0) uy (y-of (+ first (- m 1)))))
                                                  (a (leave ux uy uw hh nx ny)) (b (leave vx vy vw hh qx qy))
                                                  (ax (extract a #:x)) (ay (extract a #:y)) (bx (extract b #:x)) (by (extract b #:y))
                                                  (through (loop mid spin ((i int 0)) string
                                                             (if (>= i m) ""
                                                                 (string-append " L" (n (x-of (+ first i))) " " (n (y-of (+ first i)))
                                                                                (mid (+ i 1))))))
                                                  (fromx (if (= m 0) ax qx)) (fromy (if (= m 0) ay qy)))
                                             (go (cdr es) (+ k 1) turn
                                                 (string-append lines
                                                   (path (string-append "M" (n ax) " " (n ay) through " L" (n bx) " " (n by)) line-colour dashed)
                                                   (tip (extract e #:head) bx by (- bx fromx) (- by fromy)))
                                                 (string-append said
                                                   (if (= m 0) (label (quotient (+ ax bx) 2) (+ (quotient (+ ay by) 2) 4) small-size ink t)
                                                       (label nx (+ ny 4) small-size ink t))))))))))))
                      (sum #:ok (product
                                  (#:svg (svg-doc width height
                                                  (string-append (if (string=? title "") "" (text 16 28 "start" (+ text-size 1) ink title))
                                                                 (draw-groups group-boxes) (extract arrows #:lines) (extract arrows #:words) boxes)))
                                  (#:boxes group-boxes)
                                  (#:places (loop go spin ((ns names ns) (v int 0)) places-list
                                              (if (null? ns) nil
                                                  (cons (product (#:label (car ns)) (#:x (x-of v)) (#:y (y-of v))) (go (cdr ns) (+ v 1))))))))))))))))))))

;; ---- By distance: no rows.

;; A thing kept clear of others, on one axis: a node, or a group's box. Where it is on this
;; axis (a0 to a1) and on the other (b0 to b1); the unknowns its low side and its high side
;; hang from, and how far from each its edge is; what it is in (a group's number; -1, the picture).
(hide (define-type thing (productof (#:in int) (#:a0 int) (#:a1 int) (#:b0 int) (#:b1 int)
                                    (#:lo int) (#:hi int) (#:before int) (#:after int))))
(hide (define-type things (listof thing acyclic)))

"Constraints that keep `ts` apart on this axis, `gap` between two, each
pair in the order it is in. `all`: every pair of things in one thing that,
on the other axis, are within `gap` of each other. Not `all`: of those,
only the pairs too near on this axis as well, for which apart on this axis
is the lesser move."
(hide (define apart-on (subr spin (things int bool) constraints)
  (lambda (ts gap all)
    (loop outer spin ((xs things ts)) constraints
      (if (null? xs) nil
          (append
            (loop inner spin ((ys things (cdr xs))) constraints
              (if (null? ys) nil
                  (let* ((p (car xs)) (q (car ys))
                         (p-first (<= (+ (extract p #:a0) (extract p #:a1)) (+ (extract q #:a0) (extract q #:a1))))
                         (f (if p-first p q)) (s (if p-first q p))
                         (need-a (- (+ (extract f #:a1) gap) (extract s #:a0)))
                         (need-b (if (<= (+ (extract p #:b0) (extract p #:b1)) (+ (extract q #:b0) (extract q #:b1)))
                                     (- (+ (extract p #:b1) gap) (extract q #:b0))
                                     (- (+ (extract q #:b1) gap) (extract p #:b0)))))
                    (if (and (= (extract p #:in) (extract q #:in)) (> need-b 0)
                             (or all (and (> need-a 0) (<= need-a need-b))))
                        (cons (at-least (extract s #:lo) (extract f #:hi) (+ (+ (extract f #:after) (extract s #:before)) gap))
                              (inner (cdr ys)))
                        (inner (cdr ys))))))
            (outer (cdr xs))))))))

"`cs` with `more`, over `count` unknowns; if they cannot all hold, with
those of `more` that can be added, each in turn."
(hide (define with-each (subr spin (int constraints constraints) constraints)
  (lambda (count cs more)
    (if (satisfiable? count (append more cs)) (append more cs)
        (loop go spin ((cs constraints cs) (more constraints more)) constraints
          (if (null? more) cs
              (let ((next (cons (car more) cs)))
                (go (if (satisfiable? count next) next cs) (cdr more)))))))))

"A box from `lo` to `hi` made `w` wide at least: about its middle, as far
as `near` and `far` (which are `w` apart at least, and hold it) allow."
(hide (define fit-box (subr pure (int int int int int) point)
  (lambda (lo hi near far w)
    (if (>= (- hi lo) w) (product (#:x lo) (#:y hi))
        (let ((l (min lo (max near (min (- (quotient (+ lo hi) 2) (quotient w 2)) (- far w))))))
          (product (#:x l) (#:y (max hi (+ l w)))))))))

"The nodes `v` can be reached from along arrows, either way, before
`seen` (the last reached first)."
(hide (define reached (subr spin (arcs int ints) ints)
  (lambda (es v seen)
    (if (member? seen v) seen
        (loop go spin ((rest arcs es) (seen ints (cons v seen))) ints
          (if (null? rest) seen
              (let ((u (extract (car rest) #:u)) (w (extract (car rest) #:v)))
                (go (cdr rest) (cond ((= u v) (reached es w seen)) ((= w v) (reached es u seen)) (else seen))))))))))

"The graph laid out by distance and drawn. `settle` moves the nodes to
their distances, within the constraints, from two beginnings (where rows
would put them, by the arrows alone; and round a square, in the order a
walk along the arrows meets them), and the one with less stress is kept;
then nodes, and groups' boxes, are moved clear of each
other: first along x those for which that is the lesser move, then along y
all that are still over one another."
(hide (define lay-apart (subr spin (string names items clusters ints) laid)
  (lambda (title ns is gs of)
    (let* ((count (length ns))
           (groups (length gs))
           (es (arcs-of ns is))
           (shapes (shapes-of ns is))
           (ws (wants-of ns is))
           (widths (loop go spin ((ns names ns)) ints (if (null? ns) nil (cons (node-width (car ns)) (go (cdr ns))))))
           (hh (quotient node-height 2))
           ;; Half a node's size each way, rounded up; to its right, room too for an arrow to itself.
           (half-x (loop go spin ((w ints widths)) ints (if (null? w) nil (cons (quotient (+ (car w) 1) 2) (go (cdr w))))))
           (half-y (fill-of count hh))
           (after-x (loop go spin ((es arcs es) (a ints half-x)) ints
                      (if (null? es) a
                          (let* ((e (car es)) (u (extract e #:u)))
                            (go (cdr es)
                                (if (= u (extract e #:v))
                                    (set-nth a u (max (nth a u) (+ (+ (nth half-x u) 35) (text-width (extract e #:text) small-size))))
                                    a))))))
           (asked (lambda ((axis int))
                    (loop go spin ((ws wants ws)) nameds
                      (if (null? ws) nil
                          (let* ((w (car ws)) (a (extract w #:a)) (b (extract w #:b)))
                            (if (not (= (extract w #:axis) axis)) (go (cdr ws))
                                (cons (product (#:c (at-least b a (cond ((not (extract w #:clear)) (extract w #:gap))
                                                                        ((= axis 0) (+ (+ (nth after-x a) (nth half-x b)) 30))
                                                                        (else (+ node-height 30)))))
                                               (#:say (extract w #:say)))
                                      (go (cdr ws)))))))))
           (plain (lambda ((a nameds)) (loop go spin ((a nameds a)) constraints (if (null? a) nil (cons (extract (car a) #:c) (go (cdr a)))))))
           (x-asked (asked 0)) (y-asked (asked 1))
           (bad-x (first-conflict count (the constraints nil) x-asked))
           (bad-y (first-conflict count (the constraints nil) y-asked)))
      (cond
        ((not (string=? bad-x "")) (sum #:conflict bad-x))
        ((not (string=? bad-y "")) (sum #:conflict bad-y))
        (else
         (tagcase (lay-rows "" ns
                            (loop go spin ((is items is)) items
                              (if (null? is) nil
                                  (tagcase (car is)
                                    (#:edge e (cons (car is) (go (cdr is))))
                                    (#:node k (go (cdr is))) (#:differ d (go (cdr is))) (#:same d (go (cdr is)))
                                    (#:extreme x (go (cdr is))) (#:group g (go (cdr is))) (#:style s (go (cdr is)))
                                    (#:flow f (go (cdr is))))))
                            (the clusters nil) (fill-of count -1) #f)
           (#:conflict what (sum #:conflict what))
           (#:ok begun
             (let* ((xcs (plain x-asked)) (ycs (plain y-asked))
                    (links (loop go spin ((es arcs es)) constraints
                             (if (null? es) nil
                                 (let* ((e (car es)) (u (extract e #:u)) (v (extract e #:v)) (t (extract e #:text)))
                                   (if (= u v) (go (cdr es))
                                       (cons (at-least v u (max 96 (+ (+ (nth half-x u) (nth half-x v))
                                                                      (+ 40 (if (string=? t "") 0 (+ (text-width t small-size) 12))))))
                                             (go (cdr es))))))))
                    (from-rows (settle count links
                                       (loop go spin ((p places-list (extract begun #:places))) ints (if (null? p) nil (cons (extract (car p) #:x) (go (cdr p)))))
                                       (loop go spin ((p places-list (extract begun #:places))) ints (if (null? p) nil (cons (extract (car p) #:y) (go (cdr p)))))
                                       of xcs ycs 200))
                    ;; Round a square of side `side`: the k-th met is k/count of the way round.
                    (met (reverse (loop go spin ((v int 0) (seen ints nil)) ints (if (>= v count) seen (go (+ v 1) (reached es v seen))))))
                    (side (* 30 (max count 1)))
                    (round-square (lambda ((x bool))
                                    (loop go spin ((v int 0)) ints
                                      (if (>= v count) nil
                                          (let* ((k (loop at spin ((m ints met) (i int 0)) int
                                                      (cond ((null? m) 0) ((= (car m) v) i) (else (at (cdr m) (+ i 1))))))
                                                 (t (quotient (* (* 4 side) k) (max count 1)))
                                                 (edge (quotient t side)) (along (- t (* edge side))))
                                            (cons (cond ((= edge 0) (if x along 0))
                                                        ((= edge 1) (if x side along))
                                                        ((= edge 2) (if x (- side along) side))
                                                        (else (if x 0 (- side along))))
                                                  (go (+ v 1))))))))
                    (from-square (settle count links (round-square #t) (round-square #f) of xcs ycs 200))
                    (settled (if (< (extract from-square #:stress) (extract from-rows #:stress)) from-square from-rows))
                    (n2 (+ count (* 2 groups)))
                    (lo-of (lambda ((g int)) (+ count (* 2 g))))
                    (hi-of (lambda ((g int)) (+ (+ count (* 2 g)) 1)))
                    (name-widths (loop go spin ((gs clusters gs)) ints
                                   (if (null? gs) nil (cons (+ (text-width (extract (car gs) #:label) small-size) 16) (go (cdr gs))))))
                    ;; On an axis: a group's nodes within its box (`pad` past its low edge, 10 before its high one), the box so wide at least.
                    (inside (lambda ((halves ints) (afters ints) (pad int) (mins ints))
                              (append
                                (loop go spin ((v int 0)) constraints
                                  (if (>= v count) nil
                                      (let ((g (nth of v)))
                                        (if (< g 0) (go (+ v 1))
                                            (cons (at-least v (lo-of g) (+ (nth halves v) pad))
                                                  (cons (at-least (hi-of g) v (+ (nth afters v) 10)) (go (+ v 1))))))))
                                (loop go spin ((g int 0) (m ints mins)) constraints
                                  (if (null? m) nil (cons (at-least (hi-of g) (lo-of g) (car m)) (go (+ g 1) (cdr m))))))))
                    ;; The groups' boxes round their nodes at `c`.
                    (round-them (lambda ((c ints) (halves ints) (afters ints) (pad int))
                                  (loop go spin ((g int 0)) points
                                    (if (>= g groups) nil
                                        (cons (product
                                                (#:x (loop each spin ((v int 0) (m int 1000000)) int
                                                       (cond ((>= v count) m)
                                                             ((= (nth of v) g) (each (+ v 1) (min m (- (- (nth c v) (nth halves v)) pad))))
                                                             (else (each (+ v 1) m)))))
                                                (#:y (loop each spin ((v int 0) (m int -1000000)) int
                                                       (cond ((>= v count) m)
                                                             ((= (nth of v) g) (each (+ v 1) (max m (+ (+ (nth c v) (nth afters v)) 10))))
                                                             (else (each (+ v 1) m))))))
                                              (go (+ g 1)))))))
                    (widened (lambda ((bs points) (solved ints))
                               (loop go spin ((g int 0) (bs points bs) (m ints name-widths)) points
                                 (if (or (null? bs) (null? m)) nil
                                     (cons (if (null? solved)
                                               (fit-box (extract (car bs) #:x) (extract (car bs) #:y) -1000000 1000000 (car m))
                                               (fit-box (extract (car bs) #:x) (extract (car bs) #:y) (nth solved (lo-of g)) (nth solved (hi-of g)) (car m)))
                                           (go (+ g 1) (cdr bs) (cdr m)))))))
                    (edges-of (lambda ((bs points))
                                (loop go spin ((bs points bs)) ints
                                  (if (null? bs) nil (cons (extract (car bs) #:x) (cons (extract (car bs) #:y) (go (cdr bs))))))))
                    ;; The nodes and the groups' boxes, as things on an axis.
                    (things-of (lambda ((ca ints) (ha ints) (aa ints) (ba points) (cb ints) (hb ints) (ab ints) (bb points))
                                 (append
                                   (loop go spin ((v int 0)) things
                                     (if (>= v count) nil
                                         (cons (product (#:in (nth of v))
                                                        (#:a0 (- (nth ca v) (nth ha v))) (#:a1 (+ (nth ca v) (nth aa v)))
                                                        (#:b0 (- (nth cb v) (nth hb v))) (#:b1 (+ (nth cb v) (nth ab v)))
                                                        (#:lo v) (#:hi v) (#:before (nth ha v)) (#:after (nth aa v)))
                                               (go (+ v 1)))))
                                   (loop go spin ((g int 0) (ba points ba) (bb points bb)) things
                                     (if (or (null? ba) (null? bb)) nil
                                         (cons (product (#:in -1)
                                                        (#:a0 (extract (car ba) #:x)) (#:a1 (extract (car ba) #:y))
                                                        (#:b0 (extract (car bb) #:x)) (#:b1 (extract (car bb) #:y))
                                                        (#:lo (lo-of g)) (#:hi (hi-of g)) (#:before 0) (#:after 0))
                                               (go (+ g 1) (cdr ba) (cdr bb))))))))
                    (firsts (lambda ((l ints)) (loop go spin ((l ints l) (k int count)) ints (if (or (<= k 0) (null? l)) nil (cons (car l) (go (cdr l) (- k 1)))))))
                    (x0 (extract settled #:x)) (y0 (extract settled #:y))
                    (bx0 (widened (round-them x0 half-x after-x 10) (the ints nil)))
                    (by0 (round-them y0 half-y half-y 24))
                    ;; Along x.
                    (wanted-x (append x0 (edges-of bx0)))
                    (solved-x (values-of (near n2 wanted-x
                                               (with-each n2 (append xcs (inside half-x after-x 10 name-widths))
                                                          (apart-on (things-of x0 half-x after-x bx0 y0 half-y half-y by0) 20 #f)))
                                         wanted-x))
                    (x1 (firsts solved-x))
                    (bx1 (widened (round-them x1 half-x after-x 10) solved-x))
                    ;; Along y.
                    (wanted-y (append y0 (edges-of by0)))
                    (solved-y (values-of (near n2 wanted-y
                                               (with-each n2 (append ycs (inside half-y half-y 24 (zeros groups)))
                                                          (apart-on (things-of y0 half-y half-y by0 x1 half-x after-x bx1) 20 #t)))
                                         wanted-y))
                    (y1 (firsts solved-y))
                    (by1 (round-them y1 half-y half-y 24))
                    ;; The picture: everything from a margin.
                    (head (if (string=? title "") 16 46))
                    (least-of (lambda ((c ints) (h ints) (bs points))
                                (loop go spin ((bs points bs)
                                               (m int (loop each spin ((v int 0) (m int 1000000)) int
                                                        (if (>= v count) (if (= count 0) 0 m) (each (+ v 1) (min m (- (nth c v) (nth h v))))))))
                                           int
                                  (if (null? bs) m (go (cdr bs) (min m (extract (car bs) #:x)))))))
                    (most-of (lambda ((c ints) (a ints) (bs points))
                               (loop go spin ((bs points bs)
                                              (m int (loop each spin ((v int 0) (m int -1000000)) int
                                                       (if (>= v count) (if (= count 0) 0 m) (each (+ v 1) (max m (+ (nth c v) (nth a v))))))))
                                          int
                                 (if (null? bs) m (go (cdr bs) (max m (extract (car bs) #:y)))))))
                    (dx (- 20 (least-of x1 half-x bx1))) (dy (- head (least-of y1 half-y by1)))
                    (width (max (+ (+ (most-of x1 after-x bx1) dx) 20) (+ 32 (text-width title (+ text-size 1)))))
                    (height (+ (+ (most-of y1 half-y by1) dy) 16))
                    (x-of (lambda ((v int)) (+ (nth x1 v) dx)))
                    (y-of (lambda ((v int)) (+ (nth y1 v) dy)))
                    (group-boxes (loop go spin ((gs clusters gs) (bx points bx1) (by points by1)) boxes-list
                                   (if (or (null? gs) (null? bx) (null? by)) nil
                                       (cons (product (#:label (extract (car gs) #:label))
                                                      (#:x (+ (extract (car bx) #:x) dx)) (#:y (+ (extract (car by) #:x) dy))
                                                      (#:w (- (extract (car bx) #:y) (extract (car bx) #:x)))
                                                      (#:h (- (extract (car by) #:y) (extract (car by) #:x))))
                                             (go (cdr gs) (cdr bx) (cdr by))))))
                    (boxes (loop go spin ((ns names ns) (v int 0) (acc string "")) string
                             (if (null? ns) acc
                                 (let ((w (nth widths v)) (x (x-of v)) (y (y-of v)))
                                   (go (cdr ns) (+ v 1)
                                       (string-append acc
                                         (rect (- x (quotient w 2)) (- y hh) w node-height (if (= (nth shapes v) 1) hh 4) box-fill ink)
                                         (text x (+ y 5) "middle" text-size ink (car ns))))))))
                    (arrows
                     (loop go spin ((es arcs es) (lines string "") (said string "")) inked
                       (if (null? es) (product (#:lines lines) (#:words said))
                           (let* ((e (car es)) (u (extract e #:u)) (v (extract e #:v)) (t (extract e #:text)) (dashed (extract e #:dashed))
                                  (ux (x-of u)) (uy (y-of u)) (uw (quotient (nth widths u) 2))
                                  (vx (x-of v)) (vy (y-of v)) (vw (quotient (nth widths v) 2)))
                             (if (= u v)
                                 (let ((x (+ ux uw)))
                                   (go (cdr es)
                                       (string-append lines
                                         (path (string-append "M" (n x) " " (n (- uy 7)) " C" (n (+ x 34)) " " (n (- uy 22)) " "
                                                              (n (+ x 34)) " " (n (+ uy 22)) " " (n x) " " (n (+ uy 7)))
                                               line-colour dashed)
                                         (tip (extract e #:head) x (+ uy 7) -10 -5))
                                       (string-append said (text (+ x 30) (+ uy 4) "start" small-size ink t))))
                                 (let* ((a (leave ux uy uw hh vx vy)) (b (leave vx vy vw hh ux uy))
                                        (ax (extract a #:x)) (ay (extract a #:y)) (bx (extract b #:x)) (by (extract b #:y)))
                                   (go (cdr es)
                                       (string-append lines
                                         (path (string-append "M" (n ax) " " (n ay) " L" (n bx) " " (n by)) line-colour dashed)
                                         (tip (extract e #:head) bx by (- bx ax) (- by ay)))
                                       (string-append said (label (quotient (+ ax bx) 2) (+ (quotient (+ ay by) 2) 4) small-size ink t))))))))))
               (sum #:ok (product
                           (#:svg (svg-doc width height
                                           (string-append (if (string=? title "") "" (text 16 28 "start" (+ text-size 1) ink title))
                                                          (draw-groups group-boxes) (extract arrows #:lines) (extract arrows #:words) boxes)))
                           (#:boxes group-boxes)
                           (#:places (loop go spin ((ns names ns) (v int 0)) places-list
                                       (if (null? ns) nil
                                           (cons (product (#:label (car ns)) (#:x (x-of v)) (#:y (y-of v))) (go (cdr ns) (+ v 1)))))))))))))))))

(hide (define lay-out (subr spin (string names items) laid)
  (lambda (title listed is)
    (let* ((ns (all-names listed is))
           (gs (groups-of ns is))
           (style (style-of is)))
      (tagcase (grouping-of ns gs)
        (#:conflict what (sum #:conflict what))
        (#:of of (if (= style 2) (lay-apart title ns is gs of) (lay-rows title ns is gs of (= style 1)))))))))

"The graph drawn: its SVG; or, if the constraints cannot all hold, what is
said of the first that could not be added to those before it."
(define graph-drawing (subr spin (string names items) drawing)
  (lambda (title listed is)
    (tagcase (lay-out title listed is)
      (#:ok d (sum #:svg (extract d #:svg)))
      (#:conflict what (sum #:conflict what)))))

"Where the graph's nodes are in its drawing: each node's label with its
middle, in pixels; or the conflict, as `graph-drawing` says it. For a
program that draws over the graph, and for tests."
(define graph-places (subr spin (names items) placing)
  (lambda (listed is)
    (tagcase (lay-out "" listed is)
      (#:ok d (sum #:places (extract d #:places)))
      (#:conflict what (sum #:conflict what)))))

"Where the graph's groups are in its drawing: each group's label with its
box; or the conflict."
(define graph-boxes (subr spin (names items) boxing)
  (lambda (listed is)
    (tagcase (lay-out "" listed is)
      (#:ok d (sum #:boxes (extract d #:boxes)))
      (#:conflict what (sum #:conflict what)))))

"The graph's SVG; if its constraints cannot all hold, a picture that says
which could not be added to those before it."
(define graph-svg (subr spin (string names items) string)
  (lambda (title listed is)
    (tagcase (graph-drawing title listed is)
      (#:svg s s)
      (#:conflict what (conflict-svg title what)))))

"`(graph-chart title ((name label) ...) item ...)`: the graph's SVG, each
`name` a variable the items use for the node labelled `label`."
(define-syntax graph-chart
  (syntax-rules
    ((_ title ((x label) ...) item ...)
     (let ((x label) ...) (graph-svg title (list x ...) (list item ...))))))
