;;; calls.fx: the *xref* buffer -- places listed, a line each (`file:line:
;;; text`), RET on one visiting it -- and C-c t, the type at point.
;;;
;;; What a call can call (C-c e) and what calls a lambda (C-c r) are the
;;; CFA's (cfa.fx), which lists them here.
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)
                    (m-buffer (load-moduleof "buffer.fx" m-base) #:qualified)
                    (m-keymap (load-moduleof "keymap.fx" m-base) #:qualified)
                    (m-frame (load-moduleof "frame.fx" m-base m-buffer m-keymap) #:qualified)))
(hide (import m-keymap define-key! define-buffer-key!))
(hide (import m-base text-of-file spawn-actor tell tell! actor-state reply-with string->rope rope->string
              rope-length rope-ref rope-substring rope-line-start rope-line-end rope-line-of
              fx26-file? base-name directory-of (type actor msg face strings) (effect turn-eff)))
(hide (import m-buffer new-buffer with-marks done binder-at uses-of show-uses
              (type text-face text-faces)))

(hide (import m-frame with-echo selected-window draw echo in-buffer show-buffer and-then
 other-window-or-split find-buffer find-file-buffer unique-name buffer-made
 file-text replace-text goto-position go-to-place define-command! 
 (type buffer-infos frame)))
(hide (import-with-syntax m-buffer (only define-buffer-command)))
(hide (import-with-syntax m-frame (only define-frame-command frame-lambda)))

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists member? map remove))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-split))

"Each visited buffer's file and text, for the analysis."
(define* buffer-texts (subr turn-eff (buffer-infos) (listof (productof (#:file string) (#:text string)) acyclic))
  (lambda (bs)
    (if (null? bs) nil
        (let ((st (actor-state (extract (car bs) #:actor))))
          (if (string=? (extract (car bs) #:file) "")
              (buffer-texts (cdr bs))
              (cons (product (#:file (extract (car bs) #:file)) (#:text (rope->string (extract st #:text))))
                    (buffer-texts (cdr bs))))))))

"A place, `file` at `start`, as an *xref* line: `file:line: text of the
line`; the text the buffers have (`texts`), else the file's."
(define* place-line (subr (maxeff (io fs-read) spin) (string int (listof (productof (#:file string) (#:text string)) acyclic) string) string)
  (lambda (file start texts what)
    (let* ((t (string->rope (loop go (maxeff (io fs-read) spin) ((ts (listof (productof (#:file string) (#:text string)) acyclic) texts)) string
                              (cond ((null? ts) (text-of-file file))
                                    ((string=? (extract (car ts) #:file) file) (extract (car ts) #:text))
                                    (else (go (cdr ts)))))))
           (line (rope-line-of t start))
           (end (rope-line-end t line))
           ;; The line without its indentation, whole: *xref*'s window
           ;; cuts it, or wraps it (M-x toggle-truncate-lines).
           (from (loop go spin ((i int (rope-line-start t line))) int
                   (if (and (< i end) (let ((c (rope-ref t i))) (or (char=? c #\space) (char=? c #\tab)))) (go (+ i 1)) i))))
      (string-append (base-name file) ":" (int->string (+ line 1)) ": " what (if (string=? what "") "" "  ")
                     (rope-substring t from end)
                     "\n"))))

"Message for the frame: *xref* to say `text`, and be shown."
(define* show-xref (subr pure ((actor frame) string) (msg frame))
  (lambda (fr text)
    (lambda ((f frame))
      (let ((name "*xref*"))
        (tagcase (find-buffer (extract f #:buffers) name)
          (#:found info (let-fields info ((actor #:actor)) (reply-with f (list (tell actor (replace-text (string->rope text)))
                                          (tell fr (lambda ((f frame)) (show-buffer fr f actor)))))))
          (#:none u (let ((b (spawn-actor name (new-buffer name "" (string->rope text)))))
                    (reply-with f (list (lambda () (tell! fr (buffer-made fr name "" b))))))))))))

"Message for the frame: visit `file` at `pos`."
(define* visit-position (subr pure ((actor frame) string int) (msg frame))
  (lambda (fr file pos)
    (lambda ((f frame))
      (let-fields f ((buffers #:buffers)) (tagcase (find-file-buffer buffers file)
        (#:found info (go-to-place fr f (product (#:buffer (extract info #:actor)) (#:point pos))))
        (#:none u
          (let ((bname (unique-name buffers (base-name file))))
            (reply-with f (list (lambda ()
                                  (let* ((got (file-text file))
                                         (b (spawn-actor bname (new-buffer bname file (extract got #:text)))))
                                    (begin (tell! fr (buffer-made fr bname file b))
                                      (tell! b (in-buffer fr (goto-position pos)))))))))))))))

"RET in *xref*: visit the place on the line point is on."
(define-frame-command (xref-visit) (fr f)
  (let* ((st (actor-state (extract (selected-window f) #:buffer)))
         (t (extract st #:text))
         (n (rope-line-of t (extract st #:point)))
         (line (rope-substring t (rope-line-start t n) (rope-line-end t n)))
         (c1 (string-search line ":" 0))
         (c2 (if (< c1 0) -1 (string-search line ":" (+ c1 1)))))
    (if (< c2 0)
        (draw (with-echo f "No place on this line"))
        (let* ((header (rope-substring t 0 (rope-line-end t 0)))
               ;; Names relative to the directory the first line gives.
               (dir (if (and (> (string-length header) 3) (string=? (substring header 0 3) "In "))
                        (substring header 3 (string-length header))
                        ""))
               (file (string-append dir (substring line 0 c1)))
               (lineno (letrec ((digits (->* (int int) int)
                                  (lambda (i acc) (if (and (< i c2) (char-numeric? (string-ref line i)))
                                                      (digits (+ i 1) (+ (* 10 acc) (- (char->integer (string-ref line i)) 48)))
                                                      acc))))
                         (digits (+ c1 1) 0))))
          (reply-with f (list (lambda ()
                                (let* ((got (file-text file))
                                       (pos (rope-line-start (extract got #:text) (max 0 (- lineno 1)))))
                                  (tell! fr (visit-position fr file pos))))))))))

"M-?: the uses of the binder at point (or that the name at point refers
to) marked, as xref-mark-references does, and listed in *xref*, in
another window (Yank's *Uses*)."
(hide (define-frame-command (find-references) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (st (actor-state b))
         (at (binder-at st))
         (marked (reply-with f (list (tell b (in-buffer fr (show-uses)))))))
    (let-fields st ((st-file #:file) (text #:text)) (if (< at 0)
        marked
        (let* ((file st-file)
               (t text)
               (name (rope-substring t at (min (rope-length t) (let ((ms (uses-of st at)))
                                                                 (letrec ((end (subr spin (text-faces) int)
                                                                                 (lambda (ms) (cond ((null? ms) at)
                                                                                                    ((= (extract (car ms) #:start) at) (extract (car ms) #:end))
                                                                                                    (else (end (cdr ms)))))))
                                                                   (end ms))))))
               (starts (map (lambda ((m text-face)) (extract m #:start)) (uses-of st at)))
               (texts (buffer-texts (extract f #:buffers))))
          (if (string=? file "")
              marked
              (and-then fr marked
                        (frame-lambda (fr f)
                          (and-then fr ((other-window-or-split) fr f)
                                    (frame-lambda (fr f)
                                      (reply-with f (list (lambda ()
                                                            (tell! fr (show-xref fr (string-append
                                                                                      "In " (directory-of file) "\n"
                                                                                      "Uses of " name ":\n"
                                                                                      (apply string-append
                                                                                             (map (lambda ((p int)) (place-line file p texts ""))
                                                                                                  starts)))))))))))))))))))

(define-command! "xref-visit" (sum #:on-frame (xref-visit)))
(define-command! "xref-find-references" (sum #:on-frame (find-references)))
(define-key! "M-?" "xref-find-references")
(define-buffer-key! "*xref*" "RET" "xref-visit")
(define-buffer-key! "*xref*" "n" "next-line")
(define-buffer-key! "*xref*" "p" "previous-line")
(define-buffer-key! "*xref*" "q" "quit-window")

;;; ------------------------------------------------------------ the type at point (C-c t)

"The files of the program `file` is part of, in order: those its
directory's `program` file lists (one a line), if it has one, and `file`
among them; else `file` alone."
(hide (define* program-files-of (subr (maxeff (io fs-read) spin) (string) strings)
  (lambda (file)
    (let* ((dir (directory-of file))
           (listing (text-of-file (string-append dir "program")))
           (names (map (lambda ((l string)) (string-append dir l))
                       (remove (lambda ((l string)) (string=? l "")) (string-split listing #\newline)))))
      (if (member? file names string=?) names (list file))))))

"Message for a buffer: `a`..`e` marked, in face `face`, alone."
(hide (define-buffer-command (mark-span (a int) (e int) (fc face)) (b)
  (done (with-marks b (list (product (#:start a) (#:end e) (#:face fc)))))))

"C-c t: the type the checker gives the expression at point, shown and
said; or why the program does not check."
(define-frame-command (type-at-point) (fr f)
  (let* ((b (extract (selected-window f) #:buffer))
         (st (actor-state b))
         (file (extract st #:file))
         (p (extract st #:point))
         (texts (buffer-texts (extract f #:buffers))))
    (if (not (fx26-file? file))
        (draw (with-echo f "Not an FX-26 file"))
        (reply-with f
                    (list (lambda ()
                            (let* ((files (program-files-of file))
                                   (text-for (lambda ((name string))
                                               (letrec ((go (->* ((listof (productof (#:file string) (#:text string)) acyclic)) string)
                                                          (lambda (ts) (cond ((null? ts) (text-of-file name))
                                                                             ((string=? (extract (car ts) #:file) name) (extract (car ts) #:text))
                                                                             (else (go (cdr ts)))))))
                                                 (go texts))))
                                   ;; The program's text, each file's after a newline, and where this file starts in it.
                                   (joined (letrec ((go (->* (strings int strings int)
                                                             (productof (#:pieces strings) (#:offset int)))
                                                      (lambda (fs at acc offset)
                                                        (if (null? fs)
                                                            (product (#:pieces (reverse acc)) (#:offset offset))
                                                            (let ((t (string-append (text-for (car fs)) "\n")))
                                                              (go (cdr fs) (+ at (string-length t)) (cons t acc)
                                                                  (if (string=? (car fs) file) at offset)))))))
                                             (go files 0 nil 0)))
                                   (offset (extract joined #:offset))
                                   (answer (type-at (apply string-append (extract joined #:pieces)) (+ offset p)))
                                   (sp1 (string-search answer " " 0))
                                   (sp2 (string-search answer " " (+ sp1 1)))
                                   (sp3 (string-search answer " " (+ sp2 1)))
                                   (num (lambda ((from int) (to int))
                                          (loop go spin ((i int from) (acc int 0)) int
                                            (if (>= i to) acc
                                                (go (+ i 1) (+ (* 10 acc) (- (char->integer (string-ref answer i)) 48))))))))
                              (if (string=? (substring answer 0 (max 0 sp1)) "error")
                                  (let ((a (- (num (+ sp1 1) sp2) offset)) (e (- (num (+ sp2 1) sp3) offset))
                                        (why (substring answer (+ sp3 1) (string-length answer))))
                                    (if (and (>= a 0) (<= e (string-length (text-for file))))
                                        (begin (tell! b (in-buffer fr (mark-span a e 'error)))
                                          (tell! fr (echo (string-append "Does not check: " why))))
                                        (tell! fr (echo (string-append "The program does not check (another file): " why)))))
                                  (let ((a (- (num 0 sp1) offset)) (e (- (num (+ sp1 1) sp2) offset))
                                        (ty (substring answer (+ sp2 1) (string-length answer))))
                                    (begin (tell! b (in-buffer fr (mark-span a e 'use)))
                                      (tell! fr (echo ty))))))))))))

(define-command! "type-at-point" (sum #:on-frame (type-at-point)))
(define-key! "C-c t" "type-at-point")
