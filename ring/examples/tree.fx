; A tree: the parse of 1 * 2 + 3, each node over the middle of what is
; under it; then across the page, with a group, and an arrow that is not
; of the tree and goes round.
;   fixpt run ring/examples/tree.fx     prints the two graphs' literals
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import ring arrow edge group as-tree rightward graph-svg (type items))

(define parse items
  (list as-tree
        (arrow "expr" "term") (arrow "expr" "+") (arrow "expr" "expr'")
        (arrow "term" "factor") (arrow "term" "*") (arrow "term" "term'")
        (arrow "factor" "1") (arrow "term'" "factor'") (arrow "factor'" "2")
        (arrow "expr'" "term''") (arrow "term''" "factor''") (arrow "factor''" "3")))

((with svg show!) (graph-svg "1 * 2 + 3" (the (listof string acyclic) nil) parse))
((with svg show!)
 (graph-svg "1 * 2 + 3, across" (the (listof string acyclic) nil)
            (append parse (list rightward (edge "3" "expr" "the end")
                                (group "the product" (list "term" "factor" "*" "term'" "1" "factor'" "2"))))))
