;;; The same over a flat array of i32s, BYTES / 4 of them (Fixpt c25e269b: `make-flatarray` of
;;; `(i32-flat)`, raw words the collector does not read, read and written in line).
(define bytes int BYTES)
(define count int (quotient bytes 4))
(define a (flatarrayof i32 @b) (make-flatarray (i32-flat) count (int->i32 0)))
(define* go (subr (maxeff spin (read @b) (write @b)) (int int int) int)
  (lambda (i n acc)
    (if (= n 0) acc
        (begin (flatarray-set! a i (int->i32 (bitwise-and n 1023)))
               (go (if (>= (+ i 2) count) 0 (+ i 1)) (- n 1)
                   (+ acc (i32->int (flatarray-ref a i))))))))
(define* main (subr (maxeff spin (read @b) (write @b) (io stdout)) () unit)
  (lambda () (tagcase (write-out (string-append (int->string (go 0 50000000 0)) "\n")) (#:done u #u) (#:failed e #u))))
