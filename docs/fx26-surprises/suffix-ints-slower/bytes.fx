;;; The same over a bytevector of BYTES bytes: an int is four bytes, read and written one at a time
;;; (a bytevector has `bytevector-u8-ref` and `-set!` alone).
(define bytes int BYTES)
(define a (bytevectorof @b) (make-bytevector bytes (int->u8 0)))
(define* go (subr (maxeff spin (read @b) (write @b)) (int int int) int)
  (lambda (i n acc)
    (if (= n 0) acc
        (let ((x (bitwise-and n 1023)))
          (begin (bytevector-u8-set! a i (int->u8 (bitwise-and x 255)))
                 (bytevector-u8-set! a (+ i 1) (int->u8 (bitwise-and (arithmetic-shift x -8) 255)))
                 (bytevector-u8-set! a (+ i 2) (int->u8 0))
                 (bytevector-u8-set! a (+ i 3) (int->u8 0))
                 (go (if (>= (+ i 8) bytes) 0 (+ i 4)) (- n 1)
                     (+ acc (+ (u8->int (bytevector-u8-ref a i))
                               (+ (* 256 (u8->int (bytevector-u8-ref a (+ i 1))))
                                  (+ (* 65536 (u8->int (bytevector-u8-ref a (+ i 2))))
                                     (* 16777216 (u8->int (bytevector-u8-ref a (+ i 3))))))))))))))
(define* main (subr (maxeff spin (read @b) (write @b) (io stdout)) () unit)
  (lambda () (tagcase (write-out (string-append (int->string (go 0 50000000 0)) "\n")) (#:done u #u) (#:failed e #u))))
