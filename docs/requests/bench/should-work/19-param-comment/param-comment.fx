(module-parameters ((m-base (load-moduleof "base.fx"))
                    "A note on the next parameter."
                    (m-again (load-moduleof "base.fx"))))
(define two (subr pure (names) string) (lambda (ns) (first-name ns)))
