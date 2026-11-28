; The diagrams from lists, without the macros, and at their edges: no
; title; a participant only a step names; a message the last participant
; sends itself; a row without marks; text that XML would read as markup.
(define svg (load-module "../svg.fx"))
(define seq (load-module "../sequence.fx"))
(define trace (load-module "../trace.fx"))
(define show (with svg show!))

(show ((with seq sequence-svg) "" (list "a" "b")
       (list ((with seq message) "a" "b" "x < y & z")
             ((with seq note) "c" "added: only a step names it")
             ((with seq signal) "c" "c" "to itself, at the right edge")
             ((with seq reply) "c" "a" "over two"))))

(show ((with trace trace-svg) ""
       (list ((with trace row) "" (list "a" "<b>" "c") (the (select trace marks) nil))
             ((with trace row) "" (list "a" "c") (list ((with trace pointer) "a long name" 1))))))
