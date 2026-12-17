(module-parameters ((high (load-moduleof "high.fx") #:qualified)))
(hide (include high::all))
(define four (subr (maxeff (read @a) (write @a)) () int) (lambda () (begin (twice) (thing-n (make-thing)))))
