;;; docs.fx: what each command does, in a line or two, by its name: each
;;; file says its own commands' (`define-doc!`), help.fx shows them (C-h a,
;;; C-h b, `doc-of`).
(module-parameters ())

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))

(define-type command-doc (productof (#:name string) (#:doc string)))

"What each command does, in a line or two, by its name: what help.fx
shows (C-h a, C-h b), each file saying its own commands' (`define-doc!`)."
(hide (define command-docs (ref (listof command-doc acyclic) @ed) (new nil)))

(define* define-doc! (subr (maxeff (read @ed) (write @ed)) (string string) unit)
  (lambda (name doc) (set command-docs (cons (product (#:name name) (#:doc doc)) (get command-docs)))))

"What command `name` does, or \"\"."
(define* doc-of (subr (maxeff (read @ed) spin) (string) string)
  (lambda (name)
    (loop go spin ((ds (listof command-doc acyclic) (get command-docs))) string
      (cond ((null? ds) "")
            ((string=? (extract (car ds) #:name) name) (extract (car ds) #:doc))
            (else (go (cdr ds)))))))

