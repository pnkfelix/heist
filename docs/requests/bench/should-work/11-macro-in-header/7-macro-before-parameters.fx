;; A file's parameters written by a macro of the file: refused?
(define-syntax params (syntax-rules ((_ m f) (module-parameters ((m (load-moduleof f)))))))
(params m-a "a.fx")
(define x int 1)
