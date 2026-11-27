;;; xref.fx: M-., the definition of the name at point (xref-find-definitions),
;;; out of frame.fx so that the frame needs no file's analysis: it finds a
;;; name through the buffer's links (syntax.fx) and the index of the files
;;; around (index.fx). M-, (xref-go-back) and what M-. shares with eldoc
;;; (`find-definition`, `symbol-at`, the places visited) stay in frame.fx.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)))
(hide (import m-lower m-base m-buffer))
(hide (import m-mid m-index m-frame))
(hide (import m-base spawn-actor tell! actor-state reply-with rope->string base-name
 (type actor reply) (effect turn-eff)))
(hide (import m-buffer analyze-text new-buffer reference-at (type links buffer)))
(hide (import m-frame say-standard symbol-start string-at file-name? linked-file definition-in with-echo selected-window draw echo in-buffer find-file-buffer unique-name
              buffer-made file-text places symbol-at goto-position find-definition go-to-place
              scheme-no-definition define-command! (type buffer-infos frame place)))

;; Macros: kit's (docs/macros.md), and the frame's.
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))
(hide (import-with-syntax m-mid::m-frame (only define-frame-command)))

"Visit `file` at the definition of `name` there (its start if there is
none): in the buffer that visits it, or, read and analysed in a command,
in a new one."
(hide (define* visit-definition (subr turn-eff ((actor frame) frame string string) (reply frame))
  (lambda (fr f file name)
    (let-fields f ((buffers #:buffers)) (tagcase (find-file-buffer buffers file)
      (#:found info
        (let-fields info ((actor #:actor)) (let ((st (actor-state actor)))
          (go-to-place fr f (product (#:buffer actor)
                                     (#:point (max 0 (definition-in (extract (extract st #:annotation) #:definitions) name))))))))
      (#:none u
        (let ((bname (unique-name buffers (base-name file))))
          (reply-with f
                      (list (lambda ()
                              (let* ((got (file-text file))
                                     (at (if (extract got #:found)
                                             (definition-in (extract (analyze-text (rope->string (extract got #:text))) #:definitions) name)
                                             -1))
                                     (b (spawn-actor bname (new-buffer bname file (extract got #:text)))))
                                (begin
                                  (tell! fr (buffer-made fr bname file b))
                                  (tell! b (in-buffer fr (goto-position (max 0 at))))
                                  (if (extract got #:found) #u
                                      (tell! fr (echo (string-append "No file " file))))))))))))))))

"Go to place `pl`; or, if a name imported from a file is there, on to its
definition in that file."
(hide (define* land (subr turn-eff ((actor frame) frame place) (reply frame))
  (lambda (fr f pl)
    (let-fields pl ((point #:point) (buffer #:buffer)) (let* ((st (actor-state buffer))
           (lk (loop go spin ((ls links (extract (extract st #:annotation) #:links))) string
                 (cond ((null? ls) "")
                       ((= (extract (car ls) #:start) point) (extract (car ls) #:file))
                       (else (go (cdr ls)))))))
      (let-fields st ((file #:file) (text #:text)) (if (string=? lk "")
          (go-to-place fr f pl)
          (visit-definition fr f (linked-file file lk) (symbol-at text (+ 1 point))))))))))

"The file the module named `m` is loaded from, as a link of a buffer's or
of the index says it (resolve.fx's `import-links`), resolved from the
file that names it; \"\" if none says. This buffer first."
(hide (define* module-file (subr turn-eff (frame (actor buffer) string) string)
  (lambda (f current m)
    (let ((in (lambda ((b (actor buffer)))
                (let ((st (actor-state b)))
                  (let-fields st ((file #:file) (annotation #:annotation)) (loop go spin ((ls links (extract annotation #:links))) string
                    (cond ((null? ls) "")
                          ((string=? (extract (car ls) #:name) m) (linked-file file (extract (car ls) #:file)))
                          (else (go (cdr ls))))))))))
      (let* ((found
              (let ((here (in current)))
                (if (not (string=? here "")) here
                    (let ((other (loop go turn-eff ((bs buffer-infos (extract f #:buffers))) string
                                   (if (null? bs) ""
                                       (let ((x (in (extract (car bs) #:actor)))) (if (string=? x "") (go (cdr bs)) x))))))
                      (if (not (string=? other "")) other
                          (tagcase (m-index::index-lookup m)
                            (#:found hit (let-fields hit ((link #:link) (file #:file)) (if (string=? link "") "" (linked-file file link))))
                            (#:none u "")))))))
             ;; The links of `file`: a buffer's that visits it, else the index's.
             (links-of (lambda ((file string))
                         (tagcase (find-file-buffer (extract f #:buffers) file)
                           (#:found info (extract (extract (actor-state (extract info #:actor)) #:annotation) #:links))
                           (#:none u (m-index::index-links-of file))))))
        ;; A module a file imports from a bundle (`(hide (import m-mid m-frame))`)
        ;; is linked to the bundle; the bundle's own link of the name
        ;; (`(define m-frame ((load-module "frame.fx") …))`) goes on to its file.
        (loop chase turn-eff ((file string found) (hops int 3)) string
          (if (or (string=? file "") (= hops 0)) file
              (let ((next (loop go spin ((ls links (links-of file))) string
                            (cond ((null? ls) "")
                                  ((string=? (extract (car ls) #:name) m) (linked-file file (extract (car ls) #:file)))
                                  (else (go (cdr ls)))))))
                (if (or (string=? next "") (string=? next file)) file (chase next (- hops 1)))))))))))

"M-.: the definition of the name at point. A file named in a string (a
`load-module`'s), visited. In `m::x`, `x` in the file module `m` is loaded
from, or, point in `m`, that file. Else the name's binder in this text, if
it is here; else a definition in a buffer, else in the index; through an
`import`, or a module's name, on to the file it comes from; else a
standard name's documentation (`say-standard`)."
(hide (define-frame-command (find-definition-at-point) (fr f)
  (let* ((current (extract (selected-window f) #:buffer))
         (st (actor-state current))
         (name (symbol-at (extract st #:text) (extract st #:point)))
         (bound (tagcase (reference-at st) (#:found r (extract r #:binder-start)) (#:none u -1)))
         (from (lambda ((r (reply frame)))
                 ;; Where M-. was from, kept for M-,.
                 (let-fields r ((state #:state) (cmds #:cmds)) (reply-with state
                             (cons (lambda () (set places (cons (product (#:buffer current) (#:point (extract st #:point)))
                                                                (get places))))
                                   cmds))))))
    (let-fields st ((text #:text) (point #:point) (st-file #:file) (kind #:kind)) (cond
      ((file-name? (string-at text point))
       (let ((file (linked-file st-file (string-at text point))))
         (from (visit-definition fr f file ""))))
      ((string=? name "") (draw (with-echo f "No name at point")))
      ((>= (string-search name "::" 0) 0)
       (let* ((k (string-search name "::" 0))
              (in-module (<= (- point (symbol-start text point)) k))
              (m (substring name 0 k))
              (x (substring name (+ k 2) (string-length name)))
              (file (module-file f current m)))
         (cond ((string=? file "") (draw (with-echo f (string-append "No file found for module " m))))
               (in-module (from (visit-definition fr f file "")))
               (else (from (visit-definition fr f file x))))))
      ((>= bound 0) (from (land fr f (product (#:buffer current) (#:point bound)))))
      (else
       (tagcase (find-definition f current name)
         (#:found pl (from (land fr f pl)))
         (#:none u
           (tagcase (m-index::index-lookup name)
             (#:found hit
               (let-fields hit ((link #:link) (file #:file)) (from (visit-definition fr f
                                       (if (string=? link "")
                                           file
                                           (linked-file file link))
                                       name))))
             (#:none u2 (reply-with f (list (if (and (string=? kind "<scheme>") (pair? (get scheme-no-definition)))
                                              ((car (get scheme-no-definition)) fr name)
                                              (say-standard fr name (product (#:buffer current) (#:point point))))))))))))))))

(define-command! "xref-find-definitions" (sum #:on-frame (find-definition-at-point)))
