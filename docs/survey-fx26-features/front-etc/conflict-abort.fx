;; A layout's conflict as an abort to a prompt of the layout's own: steps deep inside say (conflict! tag "…") and return
;; plain values; the entry point alone has the sum. Is the whole still spin, with nothing of the control in its type?
(define-type laid (sumof (#:ok int) (#:conflict string)))
(define* step (poly ((r region)) (subr (maxeff spin (goto r) (read @globals)) ((prompt-tag laid string (maxeff spin (goto r) (read @globals)) r) int) int))
  (plambda ((r region))
    (lambda (tag k) (if (> k 3) (abort-current-continuation tag (string-append "(left-of a b): cannot hold, at " (int->string k))) (* k 2)))))
(define* lay-out (subr (maxeff spin (read @globals)) (int) laid)
  (lambda (k)
    (letregion r
      (let ((tag (the (prompt-tag laid string (maxeff spin (goto r) (read @globals)) r) (make-continuation-prompt-tag))))
        (prompt tag
          (sum #:ok (+ (step tag k) (step tag (+ k 1))))
          (lambda ((what string)) (sum #:conflict what)))))))
(define* say (subr (maxeff spin (io stdout) (read @globals)) (int) unit)
  (lambda (k) (begin (write-out (string-append (tagcase (lay-out k) (#:ok v (int->string v)) (#:conflict w w)) "\n")) #u)))
(say 1) (say 3)
;; and such a layout is still a par's branch, and an attempt-within's body
(define* two (subr (maxeff spin nondet (read @globals)) () int)
  (lambda () (par ((a (lay-out 1)) (b (lay-out 3))) (attempt-within 50 (tagcase a (#:ok v v) (#:conflict w -1)) (lambda ((m string)) -3) (lambda () -2)))))
(write-out (string-append (int->string (two)) "\n"))
