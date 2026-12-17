(module-parameters ((base (load-moduleof "base.fx") #:qualified) (m-c (load-moduleof "c.fx" base) #:unqualified)))
(hide (include base::all))
(define thrice (subr (maxeff (read @a) (write @a)) () int) (lambda () (begin (twice) (thing-n (make-thing)))))
