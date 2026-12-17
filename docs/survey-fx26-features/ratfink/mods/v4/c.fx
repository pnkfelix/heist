(module-parameters ((base (load-moduleof "base.fx") #:qualified)))
(hide (include base::all))
(define twice (subr (maxeff (read @a) (write @a)) () int)
  (lambda () (begin (make-thing) (thing-n (make-thing)))))
