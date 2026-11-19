(module-parameters ())
(define-type names (listof string acyclic))
(define-effect st (maxeff (read @globals)))
(define first-name (subr pure (names) string) (lambda (ns) (if (pair? ns) (car ns) "")))
