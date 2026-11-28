; A graph in space, as a page to turn: the dodecahedron's graph (twenty
; vertices: a ring of ten, each joined to one of an inner ten, those joined
; two apart), put in space by distance alone, which makes the solid of it.
;   fixpt run ring/examples/solid.fx > dodecahedron.html
; and open that file in a browser: drag to turn it, the wheel for nearer or
; further, click a dot to turn about it. (What it prints is the page.)
(define pure (load-module "../pure.fx"))
(define space (load-module "../space.fx"))
(import pure such (type graph))
(import space spread3 space-page)
(define g graph
  (such 20 (lambda ((i int) (j int))
             (or (and (< j 10) (or (= j (+ i 1)) (and (= i 0) (= j 9))))
                 (and (>= i 10) (or (= j (+ i 2)) (= (+ j 2) (+ i 10))))
                 (and (< i 10) (= j (+ i 10)))))))
(tagcase (write-out (space-page "The dodecahedron" g (spread3 g))) (#:done u #u) (#:failed e #u))
