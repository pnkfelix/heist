(module-parameters ((m-base (load-moduleof "base.fx"))
                    (m-cli (moduleof (val pick (subr pure (names) string))))))
(define go (subr pure (names) string) (lambda (ns) (pick ns)))
