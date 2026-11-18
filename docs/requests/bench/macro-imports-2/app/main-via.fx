;; In a module file, `via` (a `syntax-rules` template using `pw`):
;; => on 7d5ab26d: the checkers disagree: the Rust checker takes
;;    `%shared:uses-via.fx`'s definition, and the one written in FX-26
;;    refuses it: a use of `%syntax:../kit/r.fx:pw` that no clause of it matches
(define u (load-module "uses-via.fx"))
u::a
