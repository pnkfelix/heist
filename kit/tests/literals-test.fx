;;; kit/literals.fx: tagged literals found in a text, read and written.

(define literals (load-module "../literals.fx"))
(import literals string-close literal-at find-literal literals-in literal-unescape literal-written (type literal-span))

(define is (subr pure ((listof literal-span acyclic) int int string int int) bool)
  (lambda (l s e tag ts te)
    (and (pair? l) (= (extract (car l) #:start) s) (= (extract (car l) #:end) e) (string=? (extract (car l) #:tag) tag)
         (= (extract (car l) #:text-start) ts) (= (extract (car l) #:text-end) te))))

(define* check (subr spin () unit)
  (lambda ()
    (begin
      (assert (is (literal-at "#Limg\"abc\"" 0) 0 10 "img" 6 9))
      (assert (is (literal-at "x #Lsvg\"<a b=\\\"c\\\"/>\" y" 2) 2 21 "svg" 8 20))
      (assert (is (literal-at "#lcolor\"red\"" 0) 0 12 "color" 8 11))
      (assert (is (literal-at "#La-b2\"\"" 0) 0 8 "a-b2" 7 7))
      ;; Not one: no tag, no quote after the tag, not closed, no marker; and what `#` and a letter mean already.
      (assert (null? (literal-at "#L\"abc\"" 0)))
      (assert (null? (literal-at "#Limg abc" 0)))
      (assert (null? (literal-at "#Limg\"abc" 0)))
      (assert (null? (literal-at "#img\"abc\"" 0)))
      (assert (null? (literal-at "#f\"x\"" 0)))
      (assert (null? (literal-at "#Limg\"abc\"" 1)))
      (assert (is (find-literal "(a #f\"x\" #Lt\"1\" #Lu\"2\")" 0) 9 15 "t" 13 14))
      (assert (is (find-literal "(a #f\"x\" #Lt\"1\" #Lu\"2\")" 10) 16 22 "u" 20 21))
      (assert (null? (find-literal "nothing # here #L" 0)))
      (assert (= (length (literals-in "#La\"1\" #Lb\"#Lc\\\"2\\\"\" #Ld\"3\"")) 3))
      (assert (= (string-close "ab\\\"c\" d" 0) 5))
      (assert (= (string-close "no end \\\"" 0) -1))
      (assert (string=? (literal-written "svg" "<svg a=\"b\">\n\t<x/>\\</svg>") "#Lsvg\"<svg a=\\\"b\\\">\\n\\t<x/>\\\\</svg>\""))
      (assert (string=? (literal-unescape "<svg a=\\\"b\\\">\\n\\t<x/>\\\\</svg>") "<svg a=\"b\">\n\t<x/>\\</svg>"))
      (assert (string=? (literal-unescape "a\\x41;b\\x3bb;") (list->string (list #\a #\A #\b (integer->char 955)))))
      (assert (string=? (literal-written "t" "") "#Lt\"\"")))))

(check)
(write-out "literals: ok\n")
