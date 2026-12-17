;; vault's world with: ids of two kinds kept apart, "no alias" as #f, an updater, and a page's message as a sum.
(define kit-macros (load-module "/home/pnkfelix/Dev/LangPlay/heist/kit/macros.fx"))
(import-with-syntax kit-macros (only loop))
(define kit-records (load-module "/tmp/claude-1000/-home-pnkfelix-Dev-LangPlay-heist/46ab960c-d90d-49c1-a62f-76e247c8f855/scratchpad/survey/front-etc/records-kw.fx"))
(import-with-syntax kit-records (only define-updater))
(define kit-numbers (load-module "/home/pnkfelix/Dev/LangPlay/heist/kit/numbers.fx"))
(import kit-numbers string->integer)

(define ids (module (define-generative box-id int #:seal seal-box #:unseal unseal-box)
                    (define-generative conn-id int #:seal seal-conn #:unseal unseal-conn)
                    (define as-box (subr pure (int) box-id) (lambda (k) (seal-box k)))
                    (define box-number (subr pure (box-id) int) (lambda (b) (unseal-box b)))
                    (define as-conn (subr pure (int) conn-id) (lambda (k) (seal-conn k)))
                    (define conn-number (subr pure (conn-id) int) (lambda (b) (unseal-conn b)))))
(import ids as-box box-number as-conn conn-number (type box-id conn-id))

(define-type box
  (productof (#:id box-id) (#:parent int) (#:x int) (#:y int) (#:z int) (#:w int) (#:h int) (#:d int) (#:open bool)
             (#:title string) (#:text string) (#:to (oneof false int)) (#:rx int) (#:ry int) (#:rz int)))
(define-updater box-but (#:id #:parent #:x #:y #:z #:w #:h #:d #:open #:title #:text #:to #:rx #:ry #:rz))
(define-type boxes (listof box acyclic))
(define b0 box (product (#:id (as-box 0)) (#:parent -1) (#:x 0) (#:y 0) (#:z 0) (#:w 1600) (#:h 1000) (#:d 1000) (#:open #t) (#:title "world") (#:text "")
           (#:to #f) (#:rx 0) (#:ry 0) (#:rz 0)))

;; "a box or none", in place of a list of one or none
(define* find (subr spin (boxes box-id) (oneof false box))
  (lambda (bs id) (cond ((null? bs) #f) ((= (box-number (extract (car bs) #:id)) (box-number id)) (car bs)) (else (find (cdr bs) id)))))

;; a number or none, in place of -1000000000
(define* number (subr pure (string) (oneof false int))
  (lambda (s) (let ((v (string->integer s 10))) (typecase v (int k k) (else z #f)))))

(define-type xyz (productof (#:x int) (#:y int) (#:z int)))
(define-type command
  (sumof (#:add (productof (#:parent box-id) (#:at xyz)))
         (#:move (productof (#:id box-id) (#:at xyz)))
         (#:title (productof (#:id box-id) (#:title string)))
         (#:open (productof (#:id box-id) (#:open bool)))
         (#:delete box-id)
         (#:undo unit) (#:redo unit) (#:quit unit)
         (#:name string) (#:choose box-id)))

(define-type strings (listof string acyclic))
(define* words (subr spin (string) strings)
  (lambda (s)
    (loop go spin ((from int 0) (acc strings nil)) strings
      (let ((at (string-search s " " from)))
        (if (< at 0) (reverse (if (< from (string-length s)) (cons (substring s from (string-length s)) acc) acc))
            (go (+ at 1) (if (> at from) (cons (substring s from at) acc) acc)))))))

;; the line parsed once: a command, or #f if it is none
(define* parse (subr spin (string) (oneof false command))
  (lambda (text)
    (let* ((ws (words text))
           (at (lambda ((k int)) (loop w spin ((l strings ws) (k int k)) string (cond ((null? l) "") ((= k 0) (car l)) (else (w (cdr l) (- k 1)))))))
           (kind (at 0))
           (id (number (at 1))) (x (number (at 2))) (y (number (at 3))) (z (number (at 4))))
      (cond ((string=? kind "u") (sum #:undo #u))
            ((string=? kind "q") (sum #:quit #u))
            ((not (int? id)) #f)
            ((string=? kind "d") (sum #:delete (as-box id)))
            ((string=? kind "o") (sum #:open (product (#:id (as-box id)) (#:open (string=? (at 2) "1")))))
            ((string=? kind "n") (sum #:title (product (#:id (as-box id)) (#:title (at 2)))))
            ((and (string=? kind "m") (int? x) (int? y) (int? z)) (sum #:move (product (#:id (as-box id)) (#:at (product (#:x x) (#:y y) (#:z z))))))
            ((and (string=? kind "a") (int? x) (int? y) (int? z)) (sum #:add (product (#:parent (as-box id)) (#:at (product (#:x x) (#:y y) (#:z z))))))
            (else #f)))))

(define* change (subr spin (boxes box) boxes)
  (lambda (bs new)
    (cond ((null? bs) nil)
          ((= (box-number (extract (car bs) #:id)) (box-number (extract new #:id))) (cons new (cdr bs)))
          (else (cons (car bs) (change (cdr bs) new))))))

;; the world after, or #f: nothing changed (in place of "the same list", told by eq?)
(define* apply-command (subr spin (boxes command) (oneof false boxes))
  (lambda (bs c)
    (tagcase c
      (#:move m (let ((b (find bs (extract m #:id))) (p (extract m #:at)))
                  (if (bool? b) #f (change bs (box-but b (#:x (extract p #:x)) (#:y (extract p #:y)) (#:z (extract p #:z)))))))
      (#:title t (let ((b (find bs (extract t #:id)))) (if (bool? b) #f (change bs (box-but b (#:title (extract t #:title)))))))
      (#:open o (let ((b (find bs (extract o #:id)))) (if (bool? b) #f (change bs (box-but b (#:open (extract o #:open)))))))
      (else y #f))))

(define* show (subr spin ((oneof false boxes)) string)
  (lambda (r) (if (pair? r) (let ((b (car r))) (string-append (extract b #:title) " at " (int->string (extract b #:x)) (if (extract b #:open) " open" " shut")))
                  "nothing")))
(define* try (subr (maxeff spin (io stdout)) (string) unit)
  (lambda (line) (let ((c (parse line)))
    (begin (write-out (string-append line " => " (if (bool? c) "not a command" (show (apply-command (list b0) c))) "\n")) #u))))
(try "m 0 5 6 7") (try "m 0 5 six 7") (try "n 0 vault") (try "o 0 0") (try "m 9 1 1 1") (try "zz")
