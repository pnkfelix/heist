;;; terminal.fx: the terminal as a front end (frame.fx's `front-end`): its
;;; raw mode and alternate screen, its keys read as bytes (keys.fx), its
;;; size, and a screen shown as the escape sequences that change the last
;;; one into it (screen.fx's `screen-update`).
;;;
;;; No mouse yet: a terminal reports one only when asked to, in escape
;;; sequences this does not ask for or read.
;;;
;;; Images (a screen's `#:images`) are shown by a program run for each,
;;; `heist-image` (tools/heist-image, in Rust: it decodes them), which
;;; gives the bytes that show one in this terminal -- kitty's or iTerm2's
;;; way, sixels, or half-block characters, as the environment says -- for
;;; this to write. An image is no part of the text here: it stays until
;;; its cells are written over. So while the images shown and their
;;; places are the same, only the text that changed is written, as ever;
;;; when they change at all, the whole screen is written again, cleared
;;; first, and each image after it. If `heist-image` is not built
;;; (`cargo build --release -p heist-image`), its window is blank.
;;;
;;; With `report-idle` (bin/heist-edit --report-idle, as tests/drive.py
;;; runs it), `settled` says so to what drives the editor, with how many
;;; bytes have been read, as `ESC ] 7777 ; idle ; N BEL`, which a terminal
;;; ignores.
(module-parameters ((m-lower (load-moduleof "lower.fx") #:qualified)
                    (m-mid (load-moduleof "mid.fx" m-lower) #:qualified)))
(hide (import m-lower m-base))
(hide (import m-mid m-frame))
(hide (import m-base trace-byte! read-key screen-update images=? no-screen (type key screen image-places) (effect cmd-eff)))
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (import m-frame running (type input front-end) (effect front-end-eff)))

"How many bytes have been read from the terminal; whether the last wait
for a byte ended for a process's news; and the size last seen."
(hide (define bytes-read (ref int @ed) (new 0)))
(hide (define news-came (ref bool @ed) (new #f)))
(hide (define seen-rows (ref int @ed) (new 0)))
(hide (define seen-columns (ref int @ed) (new 0)))

"The next byte typed, or #f if none comes within `timeout` ms (0: only
one already there), or a process has news first (`news-came`)."
(hide (define* next-byte (subr (maxeff (io stdin) (io clock) (io process) (read @ed) (write @ed) (alloc @ed) nondet spin) (int) (oneof false int))
  (lambda (timeout)
    (let ((of (lambda ((r (sumof (#:byte u8) (#:eof unit) (#:failed io-error))))
                (the (oneof false int)
                     (tagcase r
                       (#:byte u (begin (set bytes-read (+ 1 (get bytes-read))) (trace-byte! (u8->int u)) (u8->int u)))
                       ;; The input ended (or failed): the editor ends.
                       (else y (begin (set running #f) #f)))))))
      (if (<= timeout 0)
          (if (stdin-ready?) (of (read-byte)) (the (oneof false int) #f))
          (pselect ((read-byte) r (of r))
            ((process-news) p (begin (set news-came #t) (the (oneof false int) #f)))
            ((sleep-until (i64+ (clock) (int->i64 (* timeout 1000000)))) u (the (oneof false int) #f))))))))

(hide (define* dimensions (subr (io terminal) () (productof (#:rows int) (#:columns int)))
  (lambda ()
    (tagcase (terminal-size)
      (#:size s s)
      (else y (product (#:rows 24) (#:columns 80)))))))

"What `heist-image` writes, run with `args` and given `input` to read (an
image literal's base64; \"\": none); \"\" if it cannot be run, or fails
(what it says then is not for the terminal)."
(hide (define* image-bytes (subr cmd-eff ((listof string acyclic) string) string)
  (lambda (args input)
    (tagcase (process-start (cons "../target/release/heist-image" args) "")
      (#:started pid
        (tagcase (begin (if (string=? input "") #u (begin (process-write pid input) #u))
                        (process-close-input pid)
                        (process-exit pid))
          (#:exited code (let ((out (process-output pid))) (if (= code 0) out "")))
          (else y (begin (process-output pid) ""))))
      (#:failed e "")))))

"Screen `new` written whole, the terminal cleared first, and its images
after: for when the images shown are not those of the screen before."
(hide (define* paint-with-images (subr cmd-eff (screen) unit)
  (lambda (new)
    (begin
      (write-out (screen-update no-screen new))
      (write-out (image-bytes (list "clear") ""))
      (loop go cmd-eff ((is image-places (extract new #:images))) unit
        (if (null? is) #u
            (let ((i (car is)))
              (begin
                ;; A file by its name; an image literal as `-`, its base64 given to read.
                (write-out (image-bytes (list "show" (int->string (extract i #:row)) (int->string (extract i #:column))
                                              (int->string (extract i #:rows)) (int->string (extract i #:columns))
                                              (if (string=? (extract i #:file) "") "-" (extract i #:file)))
                                        (extract i #:data)))
                (go (cdr is))))))
      ;; The cursor back where the screen has it.
      (write-out (string-append "\x1b;[0m\x1b;[" (int->string (+ 1 (extract new #:cursor-row))) ";"
                                (int->string (+ 1 (extract new #:cursor-column))) "H"))
      #u))))

"The terminal, as a front end. `report-idle`: whether `settled` says so."
(define* terminal-front-end (subr pure (bool) front-end)
  (lambda (report-idle)
    (product
     (#:start (lambda ()
                (let ((d (dimensions)))
                  (begin (set seen-rows (extract d #:rows)) (set seen-columns (extract d #:columns))
                         (terminal-raw)
                         (write-out "\x1b;[?1049h")
                         #t))))
     (#:stop (lambda () (begin (write-out "\x1b;[?1049l") (terminal-restore) #u)))
     (#:size (lambda () (dimensions)))
     (#:next (lambda ((timeout int))
               (begin
                 (set news-came #f)
                 (let ((k (read-key next-byte timeout)))
                   (typecase k
                     (bool f
                       (cond ((get news-came) (the input (sum #:news #u)))
                             ((<= timeout 0) (the input (sum #:none #u)))
                             (else
                              ;; A wait that ended with nothing typed: the size looked at.
                              (let ((d (dimensions)))
                                (if (and (= (extract d #:rows) (get seen-rows)) (= (extract d #:columns) (get seen-columns)))
                                    (the input (sum #:none #u))
                                    (begin (set seen-rows (extract d #:rows)) (set seen-columns (extract d #:columns))
                                           (the input (sum #:resize d))))))))
                     (else y (the input (sum #:key y))))))))
     (#:paint (lambda ((old screen) (new screen))
                (if (and (images=? (extract old #:images) (extract new #:images))
                         (or (null? (extract new #:images))
                             (and (= (extract old #:height) (extract new #:height)) (= (extract old #:width) (extract new #:width)))))
                    (let ((out (screen-update old new)))
                      (if (string=? out "") #u (begin (write-out out) #u)))
                    (paint-with-images new))))
     (#:settled (lambda ()
                  (if report-idle
                      (begin (write-out (string-append "\x1b;]7777;idle;" (int->string (get bytes-read)) "\x07;")) #u)
                      #u))))))
