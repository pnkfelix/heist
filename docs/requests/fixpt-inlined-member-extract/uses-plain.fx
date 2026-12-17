;; A program importing the member and calling it: as it should be: no message.
(define m (load-module "plain.fx"))
(import m cnt (type box))
(define c (the box (product (#:count 5))))
(define main (subr (maxeff spin (read @globals)) () int) (lambda () (- (cnt c) 5)))
