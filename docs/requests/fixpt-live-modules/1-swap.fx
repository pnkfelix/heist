;;; A behaviour behind a typed ref, replaced by staged code checked against an API.
(define-type pt (productof (x int) (y int)))
(define-type api-type
  (moduleof (desc pt (productof (#:x int) (#:y int)))
            (val scale int)))
(define api api-type (module (define-type pt (productof (x int) (y int))) (define scale int 10)))

(define-type behaviour (subr (maxeff spin (read @ed)) (pt) string))
(define shown (ref behaviour @ed)
  (new (lambda ((p pt)) (string-append "old " (int->string (extract p x))))))

(define* try-swap! (subr (maxeff stage spin (read @ed) (write @ed) (read @globals) (io stdout)) (datum) unit)
  (lambda (code)
    (stage api (maxeff spin (read @ed)) behaviour code
      (p (begin (set shown (p)) (write-out "swapped\n") #u))
      (why (begin (write-out (string-append "refused: " (extract why message) "\n")) #u)))))

(define p0 pt (product (x 3) (y 4)))
(write-out (string-append ((get shown) p0) "\n"))
(try-swap! '(lambda ((p pt)) (string-append "new " (int->string (* scale (+ (extract p x) (extract p y)))))))
(write-out (string-append ((get shown) p0) "\n"))
;; More effect than a behaviour may have: refused.
(try-swap! '(lambda ((p pt)) (begin (write-out "io!") "x")))
;; The wrong type: refused.
(try-swap! '(lambda ((p pt)) (extract p x)))
(write-out (string-append ((get shown) p0) "\n"))
