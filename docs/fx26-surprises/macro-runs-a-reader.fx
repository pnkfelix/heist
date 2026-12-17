;; A procedural macro that checks an alibi program's text when the host is compiled: `(alibi-text "...")`
;; is the text, refused at expansion if alibi's reader refuses it. The reader is loaded at phase 1.
(begin-for-syntax
  (define m-read ((load-module "../../alibi/read.fx"))))
(define-syntax alibi-text
  (er-macro-transformer
    (lambda (form rename compare)
      (let ((text (car (cdr form))))
        (if (string? text)
            (letrec ((bad (subr (maxeff spin (read @globals) (select m-read read-eff)) ((select m-read nodes)) string)
                       (lambda (l) (cond ((null? l) "")
                                         ((string=? (extract (car l) #:k) "error") (extract (car l) #:s))
                                         (else (bad (cdr l)))))))
              (let ((why (bad (m-read::read-program text))))
                (if (string=? why "") text (error (string-append "alibi-text: " why)))))
            (error "alibi-text: a text is wanted"))))))
(define good string (alibi-text "(p 1) (:- (q x) (p x))"))
(define main (subr (maxeff (io stdout) (read @globals) spin) () int)
  (lambda () (begin (tagcase (write-out (string-append good "\n")) (#:done u #u) (#:failed e #u)) 0)))
