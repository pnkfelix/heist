;; A module file making lib.fx's instance itself (user-own.fx):
;; => on 7d5ab26d: in `user-own.fx`, 4:1: `import-with-syntax` takes a name
;;    defined as `(load-module "path")`, and `m-lib` is not one
(define base (load-module "base.fx"))
(define user ((load-module "user-own.fx") base))
(extract user::one n)
