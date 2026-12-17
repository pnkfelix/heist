(module-parameters ((m-a (load-moduleof "a.fx") #:unqualified)))
(define thing-n (subr pure (thing) int) (lambda (t) (extract t #:n)))
