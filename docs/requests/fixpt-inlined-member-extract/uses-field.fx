;; A program importing the member and calling it: `main` gets no register code.
(define m (load-module "field.fx"))
(import m cnt (type box))
(define c (the box (product (#:count 5))))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (- (cnt c) 5)))
