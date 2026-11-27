(define env ((load-module "lower.fx")))
(define m-c ((load-module "c-unqualified-env-select.fx") env))
(define main (subr (maxeff (io stdout) (read (globals m-c))) () int)
  (lambda () (begin (write-out (int->string (m-c::x41))) (write-out "\n") 0)))
