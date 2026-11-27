;;; lower.fx: a bundle, the modules every file takes -- base, buffer,
;;; keymap, docs -- each made once. A file over it takes it as one
;;; parameter, `(m-lower (load-moduleof "lower.fx"))`, and imports the
;;; members it uses, `(hide (import m-lower m-base m-buffer))`.
(module-parameters ())
(define m-base ((load-module "base.fx")))
(define m-buffer ((load-module "buffer.fx") m-base))
(define m-keymap ((load-module "keymap.fx") m-base))
(define m-docs ((load-module "docs.fx")))
