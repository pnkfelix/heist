; Groups: what loads what among some of Heist's files, each directory's
; files in a box of their own; down the page, then across it.
;   fixpt run ring/examples/groups.fx     prints the two graphs' literals
(define svg (load-module "../../blueprint/svg.fx"))
(define ring (load-module "../ring.fx"))
(import ring arrow group rightward graph-svg (type items))

(define loads items
  (list (arrow "editor/main" "editor/frame") (arrow "editor/main" "editor/terminal") (arrow "editor/main" "editor/web")
        (arrow "editor/frame" "editor/view") (arrow "editor/frame" "editor/buffer") (arrow "editor/view" "editor/buffer")
        (arrow "editor/view" "editor/screen") (arrow "editor/terminal" "editor/screen") (arrow "editor/web" "editor/screen")
        (arrow "editor/web" "front/server") (arrow "front/server" "front/http") (arrow "front/server" "front/wire")
        (arrow "front/http" "front/wire") (arrow "editor/buffer" "kit/literals") (arrow "editor/view" "kit/images")
        (arrow "kit/images" "kit/literals") (arrow "front/wire" "kit/strings") (arrow "kit/images" "kit/strings")
        (arrow "bin/heist-web" "front/console") (arrow "front/console" "front/server")
        (group "editor" (list "editor/main" "editor/frame" "editor/terminal" "editor/web" "editor/view" "editor/buffer" "editor/screen"))
        (group "front" (list "front/server" "front/http" "front/wire" "front/console"))
        (group "kit" (list "kit/literals" "kit/images" "kit/strings"))))

((with svg show!) (graph-svg "What loads what" (the (listof string acyclic) nil) loads))
((with svg show!) (graph-svg "What loads what, across" (the (listof string acyclic) nil) (cons rightward loads)))
