;;; Tagged literals, #Ltag"text": the one rule images' literals are cases
;;; of. A tag s7st does not know reads as a literal, a datum of its tag
;;; and text, written back as it was.

(define c #Lcolor"#1f3a7a")
(write (list (literal? c) (literal-tag c) (literal-text c) (literal? "x") (literal? #Limg""))) (newline)
(write c) (newline)
(write '(a #Ldate"2026-11-27" #Lre"a\"b\\c\n" b)) (newline)
(define (written x) (let ((o (open-output-string))) (write x o) (get-output-string o)))
(write (equal? (read (open-input-string (written c))) c)) (newline)
(write (list (equal? c #Lcolor"#1f3a7a") (equal? c #Lcolor"red") (equal? c #Lcolour"#1f3a7a") (eq? c c))) (newline)
(write (list (make-literal 'tex "\\frac{a}{b}") (equal? (make-literal 'color "#1f3a7a") c))) (newline)
;; The marker in either case; the tag in lower case.
(write (list #lcolor"x" #LCOLOR"x" (literal-tag #LA-b2"") (string-length (literal-text #Lt"")))) (newline)
;; What `#` and a letter already mean is as it was: false and a string.
(write (list #f"x" #t"y")) (newline)
;; What is no literal.
(define (reading text) (guard (e (#t (error-object-message e))) (read (open-input-string text))))
(write (map reading '("#L\"x\"" "#Ltag x" "#L" "#Limg\"not base64!\"" "#Lsvg\"hello\""))) (newline)
(write (guard (e (#t (error-object-message e))) (literal-tag 5))) (newline)
