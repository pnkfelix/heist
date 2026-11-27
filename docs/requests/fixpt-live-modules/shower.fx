;;; A module file: the behaviour, version 1.
(module-parameters ((m-api (moduleof (desc pt (productof (#:x int) (#:y int))) (val scale int)))))
(define* show (subr (maxeff spin (read @ed)) ((select m-api pt)) string)
  (lambda (p) (string-append "file v1 " (int->string (* 10 (extract p x))))))
