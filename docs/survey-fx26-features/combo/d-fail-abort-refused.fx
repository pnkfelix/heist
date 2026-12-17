;; smtlib.fx's errors, as an abort to the command's prompt in place of a flag in the session tested after each
;; step. The parser writes a store at a named region (as combo's term store), which `attempt` would refuse.
(define-effect st-eff (maxeff spin (read @globals) (read @cb) (write @cb) (alloc @cb)))
(define count (ref int @cb) (new 0))
(define make-term (subr st-eff (int) int) (lambda (x) (begin (set count (+ (get count) 1)) (+ x (get count)))))
;; A command's failure: its prompt gives a term (an int), an abort carries the message.
(define failed (the (prompt-tag (sumof (#:term int) (#:error string)) string st-eff @cb) (make-continuation-prompt-tag)))
(define-effect parse-eff (maxeff st-eff (goto @cb)))
"The command fails. Its type is `void`, below every type: no 0 to return, and no test after."
(define fail! (subr parse-eff (string) void) (lambda (m) (abort-current-continuation failed m)))
(define-type ints (listof int acyclic))
(define parse-term (subr parse-eff (ints) int)
  (lambda (xs)
    (cond ((null? xs) (make-term 0))
          ((< (car xs) 0) (fail! "unknown constant"))
          (else (+ (make-term (car xs)) (parse-term (cdr xs)))))))
(define run-command (subr st-eff (ints) (sumof (#:term int) (#:error string)))
  (lambda (xs) (prompt failed (sum #:term (parse-term xs)) (lambda ((m string)) (sum #:error m)))))
(run-command (list 1 2 3))
(run-command (list 1 -2 3))
(get count)
