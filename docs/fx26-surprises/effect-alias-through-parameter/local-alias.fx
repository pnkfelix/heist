;; The same with the effect named in this file: accepted. So it is an effect named in a
;; module given as a parameter, given to another file's type.
(define-effect ef (maxeff spin (read @globals)))
(define* inc (subr ef (int) int) (lambda (x) (+ x 1)))
(hide (define k (load-module "holder.fx")) (import k (type holder)))
(define h (the (holder ef) (product (#:f inc))))
