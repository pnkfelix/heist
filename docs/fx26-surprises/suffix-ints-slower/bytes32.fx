;;; The same over a bytevector of BYTES bytes, an int read and written 32 bits at a time
;;; (Fixpt c25e269b: `bytevector-s32-ref` and `-set!`, the endianness a quoted symbol).
(define bytes int BYTES)
(define a (bytevectorof @b) (make-bytevector bytes (int->u8 0)))
(define* go (subr (maxeff spin (read @b) (write @b)) (int int int) int)
  (lambda (i n acc)
    (if (= n 0) acc
        (begin (bytevector-s32-set! a i (bitwise-and n 1023) 'little)
               (go (if (>= (+ i 8) bytes) 0 (+ i 4)) (- n 1)
                   (+ acc (bytevector-s32-ref a i 'little)))))))
(define* main (subr (maxeff spin (read @b) (write @b) (io stdout)) () unit)
  (lambda () (tagcase (write-out (string-append (int->string (go 0 50000000 0)) "\n")) (#:done u #u) (#:failed e #u))))
