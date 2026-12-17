(module-parameters ((base (load-moduleof "base.fx") #:qualified) (high (load-moduleof "high.fx" base) #:qualified)))
(hide (include high::all))
(define four (subr (maxeff (read @a) (write @a)) () int) (lambda () (begin (twice) (thing-n (make-thing)))))
