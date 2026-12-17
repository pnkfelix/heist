;; A model's fault as an abort to a prompt around each command, carrying the form and why,
;; in place of `(error (string-append "casing: " ...))`, which ends the program and loses what was found.
(define-type refusal (productof (#:why string) (#:form datum)))
(define-type answer (sumof (#:said string) (#:refused refusal)))
(define-effect ef (maxeff spin (read @globals) (goto @c) (comefrom @c) (read @c)))
(define faulty (the (prompt-tag answer refusal ef @c) (make-continuation-prompt-tag)))
(define refuse (subr ef (datum string) void)
  (lambda (d why) (abort-current-continuation faulty (product (#:why why) (#:form d)))))
;; a stand-in for `form`: deep in a translation, a fault
(define translate (subr ef (datum int) int)
  (lambda (d depth)
    (cond ((datum-int? d) d)
          ((pair? d) (if (and (pair? (cdr d)) (null? (cdr (cdr d)))) (+ 1 (translate (car (cdr d)) (+ depth 1)))
                         (refuse d "one operand is expected")))
          (else (refuse d "not a formula")))))
(define run-command (subr ef (datum) answer)
  (lambda (d) (prompt faulty (sum #:said (int->string (translate d 0))) (lambda ((r refusal)) (sum #:refused r)))))
(define run-all (subr ef ((listof datum acyclic)) (listof string acyclic))
  (lambda (l) (if (null? l) nil
                  (cons (tagcase (run-command (car l))
                          (#:said s (string-append "found " s))
                          (#:refused r (string-append "refused: " (extract r #:why) (if (pair? (extract r #:form)) ", in a list" ", in an atom"))))
                        (run-all (cdr l))))))
(run-all (list '(not (not 3)) '(not (not)) '(not x) '(not 7)))
