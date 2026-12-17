;;; 50,000,000 reads and writes of 32-bit ints in a bloblet's suffix of BYTES bytes.
(define-type blob (bloblet (fields) @b))
(define-type i32ref (blobref blob i32))
(define bytes int BYTES)
(define b blob (make-bloblet bytes))
(define* go (subr (maxeff spin (read @b) (write @b)) (int int int) int)
  (lambda (i n acc)
    (if (= n 0) acc
        (let ((r (the i32ref (blobref-at b i))))
          (begin (blobref-set! r (int->i32 (bitwise-and n 1023)))
                 (go (if (>= (+ i 8) bytes) 0 (+ i 4)) (- n 1) (+ acc (i32->int (blobref-get r)))))))))
(define* main (subr (maxeff spin (read @b) (write @b) (io stdout)) () unit)
  (lambda () (tagcase (write-out (string-append (int->string (go 0 50000000 0)) "\n")) (#:done u #u) (#:failed e #u))))
