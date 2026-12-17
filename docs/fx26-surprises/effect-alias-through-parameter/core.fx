;; A module file that names an effect.
(define-effect ef (maxeff spin (read @globals)))
(define* inc (subr ef (int) int) (lambda (x) (+ x 1)))
