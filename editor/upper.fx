;;; upper.fx: a bundle, the commands and analyses over the frame -- xref,
;;; paredit, calls, process, files, help, eldoc, scheme, cfa, eval, terminal, web, claude --
;;; each made once, over lower.fx and mid.fx; main.fx takes it.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)))
(define m-xref ((load-module "xref.fx") m-lower m-mid))
(define m-paredit ((load-module "paredit.fx") m-lower m-mid))
(define m-calls ((load-module "calls.fx") m-lower m-mid))
(define m-process ((load-module "process.fx") m-lower m-mid))
(define m-files ((load-module "files.fx") m-lower m-mid m-process))
(define m-help ((load-module "help.fx") m-lower m-mid m-process))
(define m-eldoc ((load-module "eldoc.fx") m-lower m-mid))
(define m-scheme ((load-module "scheme.fx") m-lower m-mid m-process m-eldoc))
(define m-cfa ((load-module "cfa.fx") m-lower m-mid m-calls m-process m-eldoc m-scheme))
(define m-eval ((load-module "eval.fx") m-lower m-mid))
(define m-terminal ((load-module "terminal.fx") m-lower m-mid))
(define m-web ((load-module "web.fx") m-lower m-mid))
(define m-claude ((load-module "claude.fx") m-lower m-mid m-process m-help m-eval))
