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
;; An expression macro, no contract.
(try! "plain macro"
  '(let ((m (module
              (define-syntax twice (syntax-rules ((_ e) (* 2 e))))
              (define* show (subr (maxeff spin (read @ed)) (pt) string)
                (lambda (p) (string-append "plain " (int->string (twice (extract p x)))))))))
     m::show))
;; A macro putting its argument in an effect's place, no contract.
(try! "effect macro"
  '(let ((m (module
              (define-syntax fn (syntax-rules ((_ eff body) (lambda () body))))
              (define-syntax typed (syntax-rules ((_ eff t v) (the (subr eff () t) (lambda () v)))))
              (define* show (subr (maxeff spin (read @ed)) (pt) string)
                (lambda (p) (string-append "effect " (int->string ((typed spin int (extract p x))))))))))
     m::show))
