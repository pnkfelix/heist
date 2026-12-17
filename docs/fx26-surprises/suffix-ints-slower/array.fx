;;; The same over an array of ints of BYTES / 4 elements.
(define len int (quotient BYTES 4))
(define a (arrayof int @b) (the (arrayof int @b) (make-array len 0)))
(define* go (subr (maxeff spin (read @b) (write @b)) (int int int) int)
  (lambda (i n acc)
    (if (= n 0) acc
        (begin (array-set! a i (bitwise-and n 1023))
               (go (if (>= (+ i 2) len) 0 (+ i 1)) (- n 1) (+ acc (array-ref a i)))))))
(define* main (subr (maxeff spin (read @b) (write @b) (io stdout)) () unit)
  (lambda () (tagcase (write-out (string-append (int->string (go 0 50000000 0)) "\n")) (#:done u #u) (#:failed e #u))))
