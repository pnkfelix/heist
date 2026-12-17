;; Two macros for the two commonest loops over a list in alibi: do something for each place in it; and
;; make a list of something of each place. (`l` is the list from the place on: `(car l)` is the element.)
(define-syntax do-each
  (macro (_ desc (l @ bvar desc expr) body @ expr ...) expr
    (bind l in body) ...)
  (syntax-rules
    ((_ eff (l t init) body ...)
     (letrec ((go (subr eff (t) unit) (lambda (l) (if (null? l) #u (begin body ... (go (cdr l))))))) (go init)))))
(define-syntax map-each
  (macro (_ desc (l @ bvar desc expr) desc body @ expr) expr
    (bind l in body))
  (syntax-rules
    ((_ eff (l t init) r body)
     (letrec ((go (subr eff (t) r) (lambda (l) (if (null? l) nil (cons body (go (cdr l))))))) (go init)))))
(define-type ints (listof int acyclic))
(define total (ref int @g) (new 0))
(define main (subr (maxeff spin (io stdout) (read @globals) (read @g) (write @g)) () int)
  (lambda ()
    (let ((go 100))   ; a variable of the caller's named as the macro's own loop is: must not be captured
      (begin
        (do-each (maxeff spin (read @globals) (read @g) (write @g)) (l ints (list 1 2 3)) (set total (+ (get total) (car l))) (set total (+ (get total) go)))
        (let ((doubled (map-each spin (l ints (list 1 2 3)) ints (* 2 (car l)))))
          (begin
            (tagcase (write-out (string-append (int->string (get total)) " " (int->string (car (cdr doubled))) "\n")) (#:done u #u) (#:failed x #u))
            0))))))
