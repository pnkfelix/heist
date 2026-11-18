;; In a module file, `via-er` (an ER expansion renaming `pw`):
;; => on 7d5ab26d: in `uses-via-er.fx`, 2:11: `(with #%fx name)` names one
;;    standard binding
(define u (load-module "uses-via-er.fx"))
u::a
