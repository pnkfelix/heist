;; At a program's top level too, `via-er` (an ER expansion renaming `pw`):
;; => on 7d5ab26d: top-er.fx:6:1: `(with #%fx name)` names one standard binding
;;      in the expansion of `via-er` at top-er.fx:6:1
(define k (load-module "../kit/r.fx"))
(import-with-syntax k (only via-er))
(via-er 7)
