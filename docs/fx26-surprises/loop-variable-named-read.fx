;; A loop variable named `read` (also: `with`, `sum`, `stage`): the message is of the macro's use.
(define kit-macros (load-module "../../kit/macros.fx"))
(import-with-syntax kit-macros (only loop))
(define count (subr spin ((listof int acyclic)) int)
  (lambda (read) (loop go spin ((l (listof int acyclic) read) (n int 0)) int (if (null? l) n (go (cdr l) (+ n 1))))))
