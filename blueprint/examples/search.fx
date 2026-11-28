; A binary search, drawn as it runs: each step a row of the trace.
;   fixpt run blueprint/examples/search.fx     prints the trace's literal
(define svg (load-module "../svg.fx"))
(define trace (load-module "../trace.fx"))
(import trace row pointer shade numbers trace-svg good dim (type ints state-rows))

(define* nth (subr spin (ints int) int)
  (lambda (l i) (if (= i 0) (car l) (nth (cdr l) (- i 1)))))

"The steps of a search for `want` in sorted `l`, as a trace's rows."
(define* search (subr spin (ints int) state-rows)
  (lambda (l want)
    (let ((cells (numbers l)))
      (letrec ((go (subr spin (int int) state-rows)
                 (lambda (lo hi)
                   (let ((out (list (shade 0 (- lo 1) dim) (shade (+ hi 1) (- (length l) 1) dim))))
                     (if (> lo hi) (list (row "not there" cells out))
                         (let* ((mid (quotient (+ lo hi) 2)) (x (nth l mid))
                                (here (append (list (pointer "lo" lo) (pointer "mid" mid) (pointer "hi" hi)) out)))
                           (cond ((= x want) (list (row "found" cells (append here (list (shade mid mid good))))))
                                 ((< x want) (cons (row (string-append (int->string x) " < " (int->string want)) cells here)
                                                   (go (+ mid 1) hi)))
                                 (else (cons (row (string-append (int->string x) " > " (int->string want)) cells here)
                                             (go lo (- mid 1)))))))))))
        (go 0 (- (length l) 1))))))

((with svg show!) (trace-svg "Binary search for 23" (search (list 2 5 8 12 16 23 38 56 72 91) 23)))
