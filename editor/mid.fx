;;; mid.fx: a bundle, the frame and what it is made of -- resolve,
;;; syntax, sexp, index, view, frame -- each made once, over lower.fx. A
;;; file over it takes `(m-mid (load-moduleof "mid.fx" m-lower))` and imports
;;; the members it uses, `(hide (import m-mid m-frame))`; their macros by
;;; path, `(import-with-syntax m-mid::m-frame …)`.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)))
(define m-resolve ((load-module "resolve.fx") m-lower))
(define m-syntax ((load-module "syntax.fx") m-lower m-resolve))
(define m-sexp ((load-module "sexp.fx") m-lower))
(define m-index ((load-module "index.fx") m-lower))
(define m-view ((load-module "view.fx") m-lower))
(define m-frame ((load-module "frame.fx") m-lower))
