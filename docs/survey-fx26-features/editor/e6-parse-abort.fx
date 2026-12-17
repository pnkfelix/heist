;; A recursive reader whose errors leave by an abort to a prompt, in a region of its own (letregion),
;; so that the reader's type is still `spin` and it can run in a turn (an `attempt`'s body).
;; A toy: nested lists of digits, "[1,[2,3]]"; the sum of the digits.
(define-type bad (productof (#:at int) (#:why string)))
(define-type result (sumof (#:ok int) (#:bad string)))
(define parse (subr spin (string) result)
  (lambda (s)
    (letregion r
      (let ((tag (the (prompt-tag result bad spin r) (make-continuation-prompt-tag)))
            (n (string-length s)))
        (prompt tag
          (letrec ((fail (subr (goto r) (int string) void)
                     (lambda (i why) (abort-current-continuation tag (product (#:at i) (#:why why)))))
                   ;; the value at i: its sum and where it ends
                   (value (subr (maxeff spin (goto r)) (int) (productof (#:v int) (#:end int)))
                     (lambda (i)
                       (cond ((>= i n) (fail i "a value is missing"))
                             ((char-numeric? (string-ref s i)) (product (#:v (- (char->integer (string-ref s i)) 48)) (#:end (+ i 1))))
                             ((char=? (string-ref s i) #\[) (items (+ i 1) 0))
                             (else (fail i "a value is expected")))))
                   (items (subr (maxeff spin (goto r)) (int int) (productof (#:v int) (#:end int)))
                     (lambda (i acc)
                       (let* ((x (value i)) (k (extract x #:end)) (acc (+ acc (extract x #:v))))
                         (cond ((>= k n) (fail k "the list does not end"))
                               ((char=? (string-ref s k) #\,) (items (+ k 1) acc))
                               ((char=? (string-ref s k) #\]) (product (#:v acc) (#:end (+ k 1))))
                               (else (fail k "a , or ] is expected")))))))
            (the result (sum #:ok (extract (value 0) #:v))))
          (lambda ((b bad)) (the result (sum #:bad (string-append (extract b #:why) " at " (int->string (extract b #:at)))))))))))
(define show (subr pure (result) string)
  (lambda (r) (tagcase r (#:ok v (int->string v)) (#:bad w w))))
(define main (subr (maxeff spin nondet (read @globals) (io stdout)) () int)
  (lambda () (begin
    (write-out (show (parse "[1,[2,3],[4,[5]]]"))) (write-out "\n")
    (write-out (show (parse "[1,[2;3]]"))) (write-out "\n")
    (write-out (show (parse "[1,[2,3]"))) (write-out "\n")
    ;; in a turn:
    (write-out (show (attempt (parse "[9,[9,x]]") (lambda ((why string)) (the result (sum #:bad why)))))) (write-out "\n") 0)))
