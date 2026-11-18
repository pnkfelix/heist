;; A module file given lib.fx's instance as a parameter, importing its macros
;; (user-param.fx), as the editor's files would `frame.fx`'s:
;; => on 7d5ab26d: in `user-param.fx`, 3:1: `import-with-syntax` takes a name
;;    defined as `(load-module "path")`, and `m-lib` is not one
(define base (load-module "base.fx"))
(define lib ((load-module "lib.fx") base))
(define user ((load-module "user-param.fx") base lib))
(extract user::one n)
