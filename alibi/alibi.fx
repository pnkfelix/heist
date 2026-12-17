;;; alibi.fx: alibi, the program: answer set programming in FX-26
;;; (docs/alibi.md). `bin/alibi` runs it; main.fx says its options.
(define m-sym ((load-module "symbol.fx")))
(define m-read ((load-module "read.fx")))
(define m-ground ((load-module "ground.fx") m-sym m-read))
(define m-solve ((load-module "solve.fx") m-sym m-read m-ground))
(define m-control ((load-module "control.fx") m-sym m-read m-ground m-solve))
(define m-main ((load-module "main.fx") m-sym m-read m-ground m-solve m-control))
(define main m-main::main)
