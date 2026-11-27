;;; Staged code that makes a module with types, hidden helpers and a macro of its own.
(define-type pt (productof (x int) (y int)))
(define-type api-type (moduleof (desc pt (productof (#:x int) (#:y int))) (val scale int)))
(define api api-type (module (define-type pt (productof (x int) (y int))) (define scale int 10)))
(define-type behaviour (subr (maxeff spin (read @ed)) (pt) string))
(define shown (ref behaviour @ed) (new (lambda ((p pt)) "old")))

(define* try! (subr (maxeff stage spin (read @ed) (write @ed) (read @globals) (io stdout)) (string datum) unit)
  (lambda (what code)
    (stage api (maxeff spin (read @ed)) behaviour code
      (p (begin (set shown (p)) (write-out (string-append what ": " ((get shown) (product (x 3) (y 4))) "\n")) #u))
      (why (begin (write-out (string-append what " refused: " (extract why message) "\n")) #u)))))

(try! "module"
  '(let ((m (module
              (define-type pair2 (productof (a int) (b int)))
              (hide (define* twice (subr pure (int) int) (lambda (n) (* 2 n))))
              (define* show (subr (maxeff spin (read @ed)) (pt) string)
                (lambda (p) (string-append "module " (int->string (twice (* scale (extract p x))))))))))
     m::show))
(try! "macro"
  '(let ((m (module
              (define-syntax loop
                (macro (_ go @ bvar desc cs @ ((x @ bvar desc expr) ...) desc body @ expr) expr
                  (bind go in cs) (bind (x ...) in body) (bind go in body))
                (syntax-rules
                  ((_ go eff ((x t i) ...) r body) (letrec ((go (subr eff (t ...) r) (lambda (x ...) body))) (go i ...)))))
              (define* show (subr (maxeff spin (read @ed)) (pt) string)
                (lambda (p) (string-append "macro " (int->string (loop go spin ((i int (extract p x)) (acc int 0)) int
                                                                     (if (<= i 0) acc (go (- i 1) (+ acc i)))))))))))
     m::show))
(try! "macro outside a module"
  '(letrec-syntax ((twice (syntax-rules () ((_ e) (* 2 e)))))
     (lambda ((p pt)) (string-append "letrec-syntax " (int->string (twice (extract p x)))))))
