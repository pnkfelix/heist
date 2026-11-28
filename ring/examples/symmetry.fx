; Pure graphs: dots and lines, nothing written on them, each drawn to show
; a symmetry it has. Petersen's graph, made as the pairs out of five things
; (which says nothing of pentagons); the same turned by a third; the
; 3-cube and the 4-cube, made as products of single edges; a prism (a
; pentagon times an edge); K_{3,3}; the complement of a 7-cycle; the line
; graph of K_4 (the octahedron); a 3 by 3 grid of paths, as a grid and as
; turned; and a path, which has no turn and is laid out by distance.
;   fixpt run ring/examples/symmetry.fx     prints the graphs' literals
(define svg (load-module "../../blueprint/svg.fx"))
(define pure (load-module "../pure.fx"))
(import pure petersen cube cycle complete path-graph complete-bipartite complement line-graph cartesian
        symmetric turned in-grid draw graph-of (type graph placing link))

(define g1 graph (petersen))
((with svg show!) (draw "Petersen's graph" g1 (symmetric g1)))
(tagcase (turned (petersen) 3)
  (#:placed p ((with svg show!) (draw "Petersen's graph, by thirds" (petersen) p)))
  (#:none u #u))
(define g2 graph (cube 3))
((with svg show!) (draw "The 3-cube" g2 (symmetric g2)))
(define g3 graph (cube 4))
((with svg show!) (draw "The 4-cube" g3 (symmetric g3)))
(tagcase (turned g3 8)
  (#:placed p ((with svg show!) (draw "The 4-cube, by eighths" g3 p)))
  (#:none u #u))
(define g4 graph (cartesian (cycle 5) (complete 2)))
((with svg show!) (draw "A prism" g4 (symmetric g4)))
(define g5 graph (complete-bipartite 3 3))
((with svg show!) (draw "K 3,3" g5 (symmetric g5)))
(define g6 graph (complement (cycle 7)))
((with svg show!) (draw "A 7-cycle's complement" g6 (symmetric g6)))
(define g7 graph (line-graph (complete 4)))
((with svg show!) (draw "The line graph of K 4" g7 (symmetric g7)))
(define grid graph (cartesian (path-graph 3) (path-graph 3)))
((with svg show!) (draw "A grid, as a product" grid (in-grid grid 3)))
(define g8 graph grid)
((with svg show!) (draw "A grid, turned" g8 (symmetric g8)))
(define g9 graph (path-graph 6))
((with svg show!) (draw "A path" g9 (symmetric g9)))

; Mirrors, for graphs with no turn by a third or less: a ladder; a tree
; (a root, two children, each with two of its own, one of those with one
; more on each side); a 5-cycle with a tail; the 4 by 3 grid; and the
; least graph with no symmetry at all, which is laid out by distance.
(define e (subr pure (int int) link) (lambda (a b) (product (#:a a) (#:b b))))
(define m1 graph (cartesian (path-graph 5) (complete 2)))
((with svg show!) (draw "A ladder" m1 (symmetric m1)))
(define m2 graph (graph-of 11 (list (e 0 1) (e 0 2) (e 1 3) (e 1 4) (e 2 5) (e 2 6) (e 3 7) (e 3 8) (e 6 9) (e 6 10))))
((with svg show!) (draw "A tree" m2 (symmetric m2)))
(define m3 graph (graph-of 8 (list (e 0 1) (e 1 2) (e 2 3) (e 3 4) (e 4 0) (e 0 5) (e 5 6) (e 6 7))))
((with svg show!) (draw "A 5-cycle with a tail" m3 (symmetric m3)))
(define m4 graph (cartesian (path-graph 4) (path-graph 3)))
((with svg show!) (draw "A 4 by 3 grid" m4 (symmetric m4)))
(define m5 graph (graph-of 6 (list (e 0 1) (e 1 2) (e 2 3) (e 3 4) (e 2 5) (e 3 5))))
((with svg show!) (draw "No symmetry" m5 (symmetric m5)))
