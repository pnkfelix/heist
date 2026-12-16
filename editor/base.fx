;;; base.fx: what the editor's files share -- the modules they use, and
;;; the effect of what commands do outside. The editor is several files,
;;; each a module made once by editor.fx (`bin/heist-edit`) from the
;;; modules of those before it, in the order `program` lists them:
;;;   base.fx buffer.fx … frame.fx calls.fx process.fx main.fx
;;; This one takes none, but has state, so it too is made once.
(module-parameters ())

;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-lists (load-module "../kit/lists.fx"))
      (import kit-lists remove))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-split))

;; What Fixpt's own reader does to its regions: it keeps its state there,
;; and leaves a form it cannot read by an escape.
(define-effect reader-eff
  (maxeff (read @s) (write @s) (alloc @s) (read @m) (write @m) (alloc @m)
          (read @c) (write @c) (alloc @c) (read @e) (goto @e) (comefrom @e)))
(define-effect world (maxeff (io stdout) (io terminal) (io fs-read) (io fs-write) (io process) (io env-read) reader-eff
                             (read @pf) (alloc @pf)                  ; the files of a program, listed
                             stage))                                 ; code made of a form (eval.fx)
(define core ((proj (load-module "core.fx") @ed world)))
(import core spawn-actor set-class! interactive display idle tell tell-latest tell! start! activity-running? abort-activity! run-turns!
        turns-waiting? interactive-waiting? actor-state actor-name same reply-with
        on-turn-failure! turns-run (type actor msg reply cmd cmds) (effect turn-eff cmd-eff))
(hide (define rope-m (load-module "rope.fx")))
(import rope-m empty-rope string->rope rope->string rope-length rope-insert rope-delete rope-ref
        rope-substring rope-line-start rope-line-end rope-line-of rope-line-count (type rope))
(hide (define keys-m (load-module "keys.fx")))
(import keys-m read-key key->string keys->string kbd key=? meta-key (type key keys byte-source))
(hide (define regexp-m (load-module "regexp.fx")))
(import regexp-m make-regexp regexp-search regexp-match-at match-group regexp-fold-case? (type regexp rx-match))
(hide (define screen-m (load-module "screen.fx")))
(import screen-m no-screen make-row face-row blank-row make-screen screen-update with-images images=?
        (type row rows screen span spans face image-place image-places))

(hide (define json-m (load-module "json.fx")))
(import json-m json-parse json-write json-quote json-ref json-ref-string json-ref-int json-elements
        json-str json-int json-bool json-null json-array json-object json-field
        (type json json-member json-members jsons))


;; A session recorded, or one replayed (trace.fx, docs/editor-trace.md).
(hide (define trace-m ((load-module "trace.fx"))))
(import trace-m trace-recording? trace-replaying? trace-diverged trace-entries-met trace-write! trace-record!
        trace-byte! trace-bytes-written! trace-load! trace-part! trace-take! trace-note!)

(define-type strings (listof string acyclic))
(define-type ints (listof int acyclic))

"`s` with every `from` character replaced by `to`."
(hide (define* string-replace-char (subr spin (string char char) string)
  (lambda (s from to)
    (list->string
     (loop go spin ((i int (- (string-length s) 1)) (acc (listof char acyclic) nil)) (listof char acyclic)
       (if (< i 0) acc
           (go (- i 1) (cons (let ((c (string-ref s i))) (if (char=? c from) to c)) acc))))))))

"Whether a file is Scheme: its name ends in .scm, .sld, .ss or .sps."
(define* scheme-name? (subr pure (string) bool)
  (lambda (name)
    (let ((ends (lambda ((x string))
                  (let ((n (string-length name)) (k (string-length x)))
                    (and (> n k) (string=? (substring name (- n k) n) x))))))
      (or (ends ".scm") (ends ".sld") (ends ".ss") (ends ".sps")))))
"Whether a file is FX-26: its name ends in .fx."
(define* fx26-file? (subr pure (string) bool)
  (lambda (name)
    (let ((n (string-length name)))
      (and (> n 3) (string=? (substring name (- n 3) n) ".fx")))))

"What kind of buffer one visiting `file` is, for its keys, its analyses,
its indentation: a directory's listing (the file ends in `/`), Scheme,
FX-26, or none (\"\": a buffer of no file, or of another). Told by the file
when the buffer is made (buffer.fx's `new-buffer`), not by its name, which
may be another's with `<2>` after it."
"Whether `file` is an image a front end can show, by its name: PNG, JPEG,
GIF, BMP or WebP."
(define* image-file? (subr pure (string) bool)
  (lambda (file)
    (let* ((n (string-length file))
           (ends (lambda ((e string))
                   (let ((k (string-length e)))
                     (and (> n k) (string=? (string-downcase (substring file (- n k) n)) e))))))
      (or (ends ".png") (ends ".jpg") (ends ".jpeg") (ends ".gif") (ends ".bmp") (ends ".webp")))))

(define* file-kind (subr pure (string) string)
  (lambda (file)
    (let ((n (string-length file)))
      (cond ((and (> n 0) (char=? (string-ref file (- n 1)) #\/)) "<listing>")
            ((scheme-name? file) "<scheme>")
            ((fx26-file? file) "<fx26>")
            ((image-file? file) "<image>")
            (else "")))))

"The text of file `f`, as UTF-8; \"\" if it cannot be read or is not UTF-8."
(define* text-of-file (subr (maxeff (io fs-read) spin) (string) string)
  (lambda (f)
    (tagcase (read-file f)
      (#:data d (tagcase (bytes->utf8 d) (#:text u (utf8->string u)) (else y "")))
      (else y ""))))

"The words of `s`: what is between its spaces, none empty."
(define* words (subr spin (string) strings)
  (lambda (s) (remove (lambda ((w string)) (string=? w "")) (string-split s #\space))))

"The last part of a file name, after its last `/`."
(define* base-name (subr spin (string) string)
  (lambda (file)
    (loop go spin ((i int (- (string-length file) 1))) string
      (cond ((< i 0) file)
            ((char=? (string-ref file i) #\/) (substring file (+ i 1) (string-length file)))
            (else (go (- i 1)))))))

"A file name's directory, with its last `/`; \"\" if it has none."
(define* directory-of (subr spin (string) string)
  (lambda (file)
    (loop go spin ((i int (- (string-length file) 1))) string
      (cond ((< i 0) "")
            ((char=? (string-ref file i) #\/) (substring file 0 (+ i 1)))
            (else (go (- i 1)))))))

"Fixpt's own reader of FX-26 (`fx26:eager-reader.fx`), the one that reads
the editor itself: syntax with each form's span, in characters."
(define reader ((proj (load-module "fx26:eager-reader.fx") @s @e @m @c)))
(import reader eager-start-fx26 eager-feed-string eager-feed eager-status eager-state-syntax eager-context
        eager-state-message eager-state-position eager-state-data atom lst dotted vec (type syn syns state))
