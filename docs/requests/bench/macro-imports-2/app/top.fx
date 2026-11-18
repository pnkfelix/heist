;; At a program's top level, `via` (a `syntax-rules` template using `pw`)
;; works: => 7
(define k (load-module "../kit/r.fx"))
(import-with-syntax k (only via))
(via 7)
