;;; SVG image literals: #Lsvg"…" is an image whose text is the SVG, written
;;; as a string is. Read, written, compared, quoted, asked its size, and
;;; made from text a program builds.

(define s #Lsvg"<svg xmlns='http://www.w3.org/2000/svg' width='120' height='60'><rect width='120' height='60' fill='navy'/><circle cx='60' cy='30' r='20' fill=\"gold\"/></svg>")
(write (list (image? s) (image-width s) (image-height s))) (newline)
(write s) (newline)
(define (written x) (let ((o (open-output-string))) (write x o) (get-output-string o)))
(write (equal? (read (open-input-string (written s))) s)) (newline)
(write (string-length (image->svg s))) (newline)
(define made (svg->image (string-append "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 " (number->string 40) " 20'>\n  <rect width='40' height='20'/>\n</svg>")))
(write made) (newline)
(write (list (image-width made) (image-height made) (image->svg (bytevector->image (bytevector 137 80 78 71))))) (newline)
(write '(1 #Lsvg"<svg width='1' height='1'/>" 2)) (newline)
(write (guard (e (#t (error-object-message e))) (read (open-input-string "#Lsvg\"hello\"")))) (newline)
(write (guard (e (#t (error-object-message e))) (svg->image "nope"))) (newline)
