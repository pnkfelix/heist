;;; Image literals: #Limg"…" is an image, the base64 of its file. Read,
;;; written, compared, and asked its size. The one here is 4 by 2 pixels.

(define tiny #Limg"iVBORw0KGgoAAAANSUhEUgAAAAQAAAACCAIAAADwyuo0AAAAEElEQVR4nGP4z8AARwzIHABvqgf5gNwAKAAAAABJRU5ErkJggg==")
(write (list (image? tiny) (image? "x") (image? 'tiny) (image-width tiny) (image-height tiny))) (newline)

;; Written as it is read; equal when the same bytes.
(write tiny) (newline)
(define (written x) (let ((o (open-output-string))) (write x o) (get-output-string o)))
(write (equal? (read (open-input-string (written tiny))) tiny)) (newline)
(write (list (equal? tiny tiny) (eq? tiny tiny) (equal? tiny #Limg"") (equal? tiny 5))) (newline)

;; A datum: in quoted data it is the image, not a form.
(define l '(a #Limg"iVBORw0KGgoAAAANSUhEUgAAAAQAAAACCAIAAADwyuo0AAAAEElEQVR4nGP4z8AARwzIHABvqgf5gNwAKAAAAABJRU5ErkJggg==" (b)))
(write (list (image? (cadr l)) (equal? (cadr l) tiny) (length l))) (newline)
(write (map image? (list tiny (vector tiny) (car (list tiny))))) (newline)

;; From a file (written here from the image's bytes), and to and from its bytes.
(let ((o (open-binary-output-file "/tmp/s7st-test-tiny.png")))
  (write-bytevector (image->bytevector tiny) o)
  (close-port o))
(define from-file (read-image "/tmp/s7st-test-tiny.png"))
(delete-file "/tmp/s7st-test-tiny.png")
(write (list (equal? from-file tiny) (bytevector-length (image->bytevector tiny))
             (equal? (bytevector->image (image->bytevector tiny)) tiny)
             (bytevector-u8-ref (image->bytevector tiny) 1)))
(newline)

;; What is no image's file has no size; and what is no image is refused.
(write (list (image-width #Limg"") (image-width #Limg"aGVsbG8=") (image? #Limg""))) (newline)
(write (guard (e (#t (error-object-message e))) (image-width 5))) (newline)
(write (guard (e ((file-error? e) 'no-file)) (read-image "/tmp/s7st-test-missing.png"))) (newline)
(write (guard (e (#t (error-object-message e))) (read (open-input-string "#Limg\"not base64!\"")))) (newline)
