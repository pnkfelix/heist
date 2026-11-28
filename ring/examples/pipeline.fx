; What Fixpt does with a file, as a graph: a cycle (the REPL reads again),
; an arrow over two rows, a node with an arrow to itself.
;   fixpt run ring/examples/pipeline.fx     prints the graph's literal
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import-with-syntax ring)
((with svg show!)
 (graph-chart "A form, from text to its value"
   ((rd "read") (ex "expand") (ck "check") (co "compile") (rn "run") (no "refuse") (ok "value"))
   (edge rd ex "forms")
   (edge ex ex "a macro's use")
   (edge ex ck "core forms")
   (edge ck co "typed")
   (dashed-edge ck no "an error")
   (dashed-edge rd no "unbalanced")
   (edge co rn "code")
   (edge rn ok "")
   (edge ok rd "the REPL: again")
   (state no)
   (state ok)))
