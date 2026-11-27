;;; A behaviour reloaded from a module file, by staged code that loads it.
(define-type pt (productof (x int) (y int)))
(define preloaded (load-module "shower.fx"))
(define-type api-type
  (moduleof (desc pt (productof (#:x int) (#:y int)))
            (val scale int)))
(define api api-type (module (define-type pt (productof (x int) (y int))) (define scale int 10)))
(define-type behaviour (subr (maxeff spin (read @ed)) (pt) string))
(define shown (ref behaviour @ed) (new (lambda ((p pt)) "old")))

(define* reload! (subr (maxeff stage spin (read @ed) (write @ed) (read @globals) (io stdout) (io fs-read)) () unit)
  (lambda ()
    (stage api (maxeff spin (read @ed) (io fs-read)) behaviour
      '(let* ((s scale) (m ((load-module "shower.fx") (module (define-type pt (productof (x int) (y int))) (define scale int s)))))
         m::show)
      (p (begin (set shown (p)) (write-out "reloaded\n") #u))
      (why (begin (write-out (string-append "refused: " (extract why message) "\n")) #u)))))

(define p0 pt (product (x 3) (y 4)))
(reload!)
(write-out (string-append ((get shown) p0) "\n"))
