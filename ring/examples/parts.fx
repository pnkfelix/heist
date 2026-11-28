; Pure graphs drawn a part at a time. Parts not joined at all: a triangle
; and a pentagon, each with its own turn. Then graphs cut in two where few
; edges join them (`in-parts g most`): the triangle and pentagon joined by
; an edge; two of Petersen's graph joined by an edge; three K 4 in a chain
; (cut, and cut again); two 3-cubes joined by two edges. A ladder, a tree
; and a grid can be cut too, but their pieces have no turn to show, so
; they are left whole (and drawn by their mirrors).
;   fixpt run ring/examples/parts.fx     prints the graphs' literals
(define svg (load-module "../../blueprint/svg.fx"))
(define pure (load-module "../pure.fx"))
(import pure petersen cube cycle complete path-graph beside cartesian graph-of with-edges
        symmetric in-parts draw (type graph placing link links))
(define e (subr pure (int int) link) (lambda (a b) (product (#:a a) (#:b b))))
(define a graph (beside (cycle 3) (cycle 5)))
((with svg show!) (draw "A triangle and a pentagon, apart" a (symmetric a)))
(define b graph (with-edges a (list (e 0 3))))
((with svg show!) (draw "Joined by an edge, whole" b (symmetric b)))
((with svg show!) (draw "Joined by an edge, cut" b (in-parts b 1)))
(define c graph (with-edges (beside (petersen) (petersen)) (list (e 0 10))))
((with svg show!) (draw "Two of Petersen's graph, cut" c (in-parts c 1)))
(define d graph (with-edges (beside (complete 4) (beside (complete 4) (complete 4))) (list (e 3 4) (e 7 8))))
((with svg show!) (draw "Three K 4 in a chain, cut" d (in-parts d 1)))
(define f graph (with-edges (beside (cube 3) (cube 3)) (list (e 0 8) (e 1 9))))
((with svg show!) (draw "Two 3-cubes joined by two edges, cut" f (in-parts f 2)))
(define l graph (cartesian (path-graph 5) (complete 2)))
((with svg show!) (draw "A ladder, not cut" l (in-parts l 2)))
(define t graph (graph-of 11 (list (e 0 1) (e 0 2) (e 1 3) (e 1 4) (e 2 5) (e 2 6) (e 3 7) (e 3 8) (e 6 9) (e 6 10))))
((with svg show!) (draw "A tree, not cut" t (in-parts t 1)))
(define g graph (cartesian (path-graph 4) (path-graph 3)))
((with svg show!) (draw "A 4 by 3 grid, not cut" g (in-parts g 3)))
