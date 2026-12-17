;; A module file given core.fx as a parameter: `ef` is taken in a `subr`, and here written out
;; where a type's parameter is an effect.
(module-parameters ((m (load-moduleof "core.fx") #:unqualified)))
(hide (define k (load-module "holder.fx")) (import k (type holder)))
(define* fine (subr ef (int) int) (lambda (x) (inc x)))
(define h (the (holder (maxeff spin (read @globals))) (product (#:f inc))))
