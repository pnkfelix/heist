;; At a program's top level, an instance of lib.fx (a file with a module
;; parameter), made as Heist makes them, and its macros imported:
;; => on 7d5ab26d: main-top.fx:7:1: `import-with-syntax` takes a name defined
;;    as `(load-module "path")`, and `lib` is not one
(define base (load-module "base.fx"))
(define lib ((load-module "lib.fx") base))
(import-with-syntax lib (only make-thing))
(extract (make-thing (product (n 7))) n)
