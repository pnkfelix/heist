;;; the same module file, the three procedures as macros of the file
(define-syntax lit-var (macro (_ l @ expr) expr) (syntax-rules ((_ l) (arithmetic-shift l -1))))
(define-syntax lit-neg (macro (_ l @ expr) expr) (syntax-rules ((_ l) (bitwise-xor l 1))))
(define-syntax lit-negative? (macro (_ l @ expr) expr) (syntax-rules ((_ l) (= 1 (bitwise-and l 1)))))
(define* run-inside (subr (maxeff spin (read @globals)) (int int int) int)
  (lambda (i l acc) (if (= i 100000000) acc (run-inside (+ i 1) (lit-neg (+ l 2)) (+ acc (if (lit-negative? l) (lit-var l) 1))))))
