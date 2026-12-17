(module-parameters ((base (load-moduleof "base.fx") #:qualified) (high (load-moduleof "high.fx" base) #:qualified)))
(hide (define h high::all) (include base::all) (include h))
(define four (subr (maxeff (read @a) (write @a)) () int) (lambda () (begin (twice) (thing-n (make-thing)))))
