(define m-ab ((load-module "ab.fx")))
(define m-c ((load-module "c-define-alias.fx") m-ab))
(define main (subr (maxeff (io stdout) (read (globals m-c))) () int)
  (lambda () (begin (write-out (int->string (m-c::x41))) (write-out "\n") 0)))
