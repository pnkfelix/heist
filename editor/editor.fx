;;; editor.fx: the editor, made in layers (lower.fx, mid.fx, upper.fx), each made once
;;; from those before it, then main.
(define m-lower ((load-module "lower.fx")))
(define m-mid ((load-module "mid.fx") m-lower))
(define m-upper ((load-module "upper.fx") m-lower m-mid))
(define m-main ((load-module "main.fx") m-lower m-mid m-upper))
(define main m-main::main)
