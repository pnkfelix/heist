; A bigger graph, from lists: what loads what among some of Heist's
; files, across the page, with the libraries in one column.
;   fixpt run ring/examples/modules.fx     prints the graph's literal
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import ring edge arrow same-column rightward graph-svg (type items))

(define loads items
  (list rightward
        (arrow "editor/main" "editor/frame") (arrow "editor/main" "editor/terminal") (arrow "editor/main" "editor/web")
        (arrow "editor/frame" "editor/view") (arrow "editor/frame" "editor/buffer") (arrow "editor/view" "editor/buffer")
        (arrow "editor/view" "editor/screen") (arrow "editor/terminal" "editor/screen") (arrow "editor/web" "editor/screen")
        (arrow "editor/web" "front/server") (arrow "front/server" "front/http") (arrow "front/server" "front/wire")
        (arrow "front/http" "front/wire") (arrow "editor/buffer" "kit/literals") (arrow "editor/view" "kit/images")
        (arrow "kit/images" "kit/literals") (arrow "front/wire" "kit/strings") (arrow "kit/images" "kit/strings")
        (arrow "bin/heist-web" "front/console") (arrow "front/console" "front/server")
        (same-column "kit/literals" "kit/strings")))

((with svg show!) (graph-svg "What loads what" (the (listof string acyclic) nil) loads))
