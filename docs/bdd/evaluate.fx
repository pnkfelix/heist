;;; A finished diagram evaluated many times: walked, and as code made by `stage`.
(define bdd-lib (load-module "../../kit/bdd.fx"))
(import bdd-lib make-bdds-of bdd-true bdd-false bdd-var bdd-not bdd-and bdd-or bdd-ite bdd-count bdd-size bdd-eval bdd-top bdd-low bdd-high bdds-count
        (type bdds) (type bdd))
(define-effect ef (maxeff spin stage (read @globals) (read @t) (write @t) (alloc @t) (read @in) (write @in) (alloc @in) (io stdout)))
(define m (the (bdds @t) (make-bdds-of 1024)))
(define nv int 24)
(define modulus int 7)
(define* say (subr (io stdout) (string) unit) (lambda (s) (tagcase (write-out s) (#:done u #u) (#:failed e #u))))

;; the sum of the true variables' weights (i + 1 for variable i) is 3 modulo 7
(define* build (subr ef () bdd)
  (lambda ()
    (let ((memo (the (arrayof int @t) (make-array (* (+ nv 1) modulus) -1))))
      (letrec ((at (subr ef (int int) bdd)
                 (lambda (i r)
                   (if (= i nv) (if (= r 3) bdd-true bdd-false)
                       (let ((k (+ (* i modulus) r)))
                         (if (>= (array-ref memo k) 0) (array-ref memo k)
                             (let ((x (bdd-ite m (bdd-var m i) (at (+ i 1) (modulo (+ r (+ i 1)) modulus)) (at (+ i 1) r))))
                               (begin (array-set! memo k x) x))))))))
        (at 0 0)))))

;; The code of `f`: a procedure of the variables' values. Each node is a local procedure, or two (as it is, and
;; negated), so that every call is a tail call.
(define-type datums (listof datum acyclic))
(define* node-name (subr pure (bdd) datum)
  (lambda (e) (string->symbol (string-append (if (= (bitwise-and e 1) 1) "n" "p") (int->string (arithmetic-shift e -1))))))
(define* edge-code (subr pure (bdd) datum)
  (lambda (e) (cond ((= e 0) (the datum #t)) ((= e 1) (the datum #f)) (else (the datum (list (node-name e)))))))
(define* bdd-code (subr ef (bdd) datum)
  (lambda (f)
    (let ((seen (the (arrayof bool @t) (make-array (* 2 (bdds-count m)) #f))))
      (letrec ((go (subr ef (bdd datums) datums)
                 (lambda (e acc)
                   (if (or (< e 2) (array-ref seen e)) acc
                       (begin (array-set! seen e #t)
                              (go (bdd-high m e)
                                  (go (bdd-low m e)
                                      (cons (the datum `(,(node-name e) (subr (maxeff spin (read @in)) () bool)
                                                         (lambda () (if (array-ref a ,(bdd-top m e)) ,(edge-code (bdd-high m e)) ,(edge-code (bdd-low m e))))))
                                            acc))))))))
        (the datum `(lambda ((a (arrayof bool @in))) (letrec ,(go f nil) ,(edge-code f))))))))

(define env (module (define unused int 0)))
(define input (the (arrayof bool @in) (make-array nv #f)))
(define* fill! (subr ef (int int) unit)     ; the bits of x
  (lambda (x i) (if (>= i nv) #u (begin (array-set! input i (= (bitwise-and x 1) 1)) (fill! (arithmetic-shift x -1) (+ i 1))))))
(define* walked (subr ef (bdd int int int) int)
  (lambda (f x n acc)
    (if (= n 0) acc
        (begin (fill! x 0)
               (walked f (bitwise-and (+ (* x 1103515245) 12345) 16777215) (- n 1)
                       (if (bdd-eval m f (lambda ((v int)) (array-ref input v))) (+ acc 1) acc))))))
(define* compiled (subr ef ((subr (maxeff spin (read @in)) ((arrayof bool @in)) bool) int int int) int)
  (lambda (g x n acc)
    (if (= n 0) acc
        (begin (fill! x 0)
               (compiled g (bitwise-and (+ (* x 1103515245) 12345) 16777215) (- n 1) (if (g input) (+ acc 1) acc))))))
(define* neither (subr ef (int int int) int)
  (lambda (x n acc)
    (if (= n 0) acc
        (begin (fill! x 0) (neither (bitwise-and (+ (* x 1103515245) 12345) 16777215) (- n 1) (if (array-ref input 3) (+ acc 1) acc))))))
(define which string "WHICH")
(define* main (subr ef () unit)
  (lambda ()
    (let ((f (build)) (n 5000000))
      (begin
        (say (int->string (bdd-size m f))) (say " nodes; ")
        (cond ((string=? which "walk") (say (int->string (walked f 1 n 0))))
              ((string=? which "none") (say (int->string (neither 1 n 0))))
              (else
               (stage env (maxeff spin (read @in)) (subr (maxeff spin (read @in)) ((arrayof bool @in)) bool) (bdd-code f)
                 (p (let ((g (p))) (if (string=? which "stage-only") (say "staged") (say (int->string (compiled g 1 n 0))))))
                 (why (say (string-append "refused: " (extract why #:message)))))))
        (say "\n")))))
