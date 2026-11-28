; A graph with no symmetry: the 48 states of the USA that touch one another,
; two joined where they share a border (105 borders; the four that meet
; at one corner are not joined across it). The states are numbered in the
; order of their two-letter names (AL 0, AR 1, AZ 2, ... WY 47). It has no
; turn and no mirror, so it is laid out by distance; and though it can be
; cut by three edges (New York and New England from the rest), the pieces
; have no turn to show, so it is left whole.
;   fixpt run ring/examples/states.fx     prints the graph's literal
(define svg (load-module "../../blueprint/svg.fx"))
(define pure (load-module "../pure.fx"))
(import pure graph-of in-parts draw (type graph placing link))
(define e (subr pure (int int) link) (lambda (a b) (product (#:a a) (#:b b))))
(define usa graph
  (graph-of 48
    (list
        (e 0 7) (e 0 8) (e 0 22) (e 0 39) (e 2 3) (e 2 29) (e 2 30) (e 2 41) (e 1 15) (e 1 21) (e 1 22) (e 1
        33) (e 1 39) (e 1 40) (e 3 30) (e 3 34) (e 4 13) (e 4 26) (e 4 29) (e 4 33) (e 4 41) (e 4 47) (e 5
        16) (e 5 31) (e 5 36) (e 6 17) (e 6 28) (e 6 35) (e 7 8) (e 8 24) (e 8 37) (e 8 39) (e 10 23) (e 10
        30) (e 10 34) (e 10 41) (e 10 44) (e 10 47) (e 11 12) (e 11 9) (e 11 14) (e 11 21) (e 11 45) (e 12
        14) (e 12 19) (e 12 32) (e 9 20) (e 9 21) (e 9 26) (e 9 38) (e 9 45) (e 13 21) (e 13 26) (e 13 33)
        (e 14 21) (e 14 32) (e 14 39) (e 14 42) (e 14 46) (e 15 22) (e 15 40) (e 18 27) (e 17 35) (e 17 42)
        (e 17 46) (e 16 27) (e 16 31) (e 16 36) (e 16 43) (e 19 32) (e 19 45) (e 20 25) (e 20 38) (e 20 45)
        (e 22 39) (e 21 26) (e 21 33) (e 21 39) (e 23 25) (e 23 38) (e 23 47) (e 26 38) (e 26 47) (e 30 34)
        (e 30 41) (e 27 43) (e 28 31) (e 28 35) (e 29 33) (e 29 40) (e 31 35) (e 31 43) (e 24 37) (e 24 39)
        (e 24 42) (e 25 38) (e 32 35) (e 32 46) (e 33 40) (e 34 44) (e 35 46) (e 38 47) (e 39 42) (e 41 47)
        (e 42 46))))
((with svg show!) (draw "The 48 states" usa (in-parts usa 3)))
