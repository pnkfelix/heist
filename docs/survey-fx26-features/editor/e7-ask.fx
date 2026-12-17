;; A command that asks the user twice, written straight down; `ask` captures the rest of the command
;; (a composable continuation) and leaves the turn with it; a later turn, when RET is typed, resumes it.
;; In place of the minibuffer's `then` callbacks nested one in another.
(define-effect turn-eff (maxeff spin nondet (read @globals) (read @ed) (alloc @ed)))
(define-type frame (productof (#:echo string) (#:count int)))
;; What a command's turn comes to: done with a new frame, or a question and what to do with the answer.
(define-effect ask-eff (maxeff turn-eff (goto @ask) (comefrom @ask)))
(define-type asked (productof (#:frame frame) (#:text string)))
(define-type step (dletrec ((s (sumof (#:done frame) (#:ask (productof (#:prompt string) (#:then (subr ask-eff (asked) s))))))) s))
(define-type leaving (productof (#:prompt string) (#:then (subr ask-eff (asked) step))))
(define tag (the (prompt-tag step leaving turn-eff @ask) (make-continuation-prompt-tag)))
;; Within a command: the question put, and the answer (with the frame as it is then).
(define ask (subr (maxeff turn-eff (goto @ask) (comefrom @ask)) (string) asked)
  (lambda (q)
    (call-with-composable-continuation
      (lambda ((k (composable asked step turn-eff @ask)))
        (abort-current-continuation tag
          (product (#:prompt q)
                   (#:then (lambda ((a asked)) (prompt tag (k a) (lambda ((l leaving)) (the step (sum #:ask l)))))))))
      tag)))
;; A command, of a frame, run to its first question or its end.
(define-type command (subr (maxeff turn-eff (goto @ask) (comefrom @ask)) (frame) frame))
(define run (subr ask-eff (command frame) step)
  (lambda (c f) (prompt tag (the step (sum #:done (c f))) (lambda ((l leaving)) (the step (sum #:ask l))))))
;; query-replace, straight down:
(define query-replace command
  (lambda (f)
    (let* ((a (ask "Query replace: "))
           (b (ask (string-append "Query replace " (extract a #:text) " with: ")))
           (f (extract b #:frame)))
      (product (#:echo (string-append "Replaced " (extract a #:text) " with " (extract b #:text)))
               (#:count (+ (extract f #:count) 1))))))
(define show (subr pure (step) string)
  (lambda (s) (tagcase s (#:done f (string-append "done: " (extract f #:echo) " (" (int->string (extract f #:count)) ")"))
                         (#:ask l (string-append "asks: " (extract l #:prompt))))))
(define answer (subr ask-eff (step frame string) step)
  (lambda (s f text) (tagcase s (#:ask l ((extract l #:then) (product (#:frame f) (#:text text)))) (#:done g s))))
(define main (subr (maxeff ask-eff (io stdout)) () int)
  (lambda ()
    (let* ((f0 (product (#:echo "") (#:count 0)))
           (lost (lambda ((why string)) (the step (sum #:done (product (#:echo why) (#:count -1))))))
           (s1 (attempt (run query-replace f0) lost))                       ; a turn
           (s2 (attempt (answer s1 (product (#:echo "") (#:count 41)) "foo") lost))  ; a later turn; the frame has changed
           (s3 (attempt (answer s2 (product (#:echo "") (#:count 41)) "bar") lost))
           (s2b (attempt (answer s1 f0 "again") lost)))                     ; the first question answered a second time
      (begin (write-out (show s1)) (write-out "\n") (write-out (show s2)) (write-out "\n")
             (write-out (show s3)) (write-out "\n") (write-out (show s2b)) (write-out "\n") 0))))
