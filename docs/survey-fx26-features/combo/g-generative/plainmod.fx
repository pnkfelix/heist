(define* lit-neg (subr pure (int) int) (lambda (l) (bitwise-xor l 1)))
