; The same graph four ways: as the arrows alone would have it; with
; constraints (the refusal level with the value, and at the right; the
; two ends in line); across the page; and with constraints that cannot
; all hold, which is said, not drawn.
;   fixpt run ring/examples/constrained.fx     prints four literals
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import-with-syntax ring)
(define show (with svg show!))

(show (graph-chart "As the arrows have it"
        ((rd "read") (ck "check") (rn "run") (no "refuse") (ok "value"))
        (edge rd ck "forms") (edge ck rn "typed") (dashed-edge ck no "an error") (edge rn ok "") (state no) (state ok)))

(show (graph-chart "With constraints"
        ((rd "read") (ck "check") (rn "run") (no "refuse") (ok "value"))
        (edge rd ck "forms") (edge ck rn "typed") (dashed-edge ck no "an error") (edge rn ok "") (state no) (state ok)
        (same-row no ok)            ; both ends at one height
        (left-of ok no)
        (same-column rd ok)         ; the way through, straight down
        (x>= no ck 120)))           ; the refusal well to the right

(show (graph-chart "Across the page"
        ((rd "read") (ck "check") (rn "run") (no "refuse") (ok "value"))
        rightward
        (edge rd ck "forms") (edge ck rn "typed") (dashed-edge ck no "an error") (edge rn ok "") (state no) (state ok)
        (above rn no)
        (same-column no ok)))

(show (graph-chart "Cannot hold"
        ((rd "read") (ck "check") (rn "run"))
        (edge rd ck "") (edge ck rn "")
        (above ck rn)
        (same-row rd rn)
        (above rn ck)))
