;;; The same through one blobref to the suffix as a flat array, indexed: `blobref-index`, not `blobref-at`.
(define-type blob (bloblet (fields) @b))
(define-type i32s (blobref blob (arrayof i32 finite)))
(define bytes int BYTES)
(define len int (quotient BYTES 4))
(define b blob (make-bloblet bytes))
(define base i32s (blobref-at b 0))
(define* go (subr (maxeff spin (read @b) (write @b)) (int int int) int)
  (lambda (i n acc)
    (if (= n 0) acc
        (begin (blobref-set! (blobref-index base i) (int->i32 (bitwise-and n 1023)))
               (go (if (>= (+ i 2) len) 0 (+ i 1)) (- n 1) (+ acc (i32->int (blobref-get (blobref-index base i)))))))))
(define* main (subr (maxeff spin (read @b) (write @b) (io stdout)) () unit)
  (lambda () (tagcase (write-out (string-append (int->string (go 0 50000000 0)) "\n")) (#:done u #u) (#:failed e #u))))
