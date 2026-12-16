;;; trace.fx: a session written down as it happens, and one written down
;;; run again (docs/editor-trace.md; `bin/heist-edit --record FILE`,
;;; `--replay FILE`).
;;;
;;; A trace is a file of lines, each a JSON object, in the order things
;;; happened:
;;;   {"t":"trace","v":1,...}          the first: what was recorded, and how
;;;   {"t":"size","rows":R,"columns":C}
;;;   {"t":"next","timeout":T,"ms":M,"got":"key","key":"C-x"}
;;;                                    what the front end's `next` gave: "got" is key, mouse
;;;                                    (row, column, to-row, to-column), resize (rows,
;;;                                    columns), news or none; "ms" how long it took
;;;   {"t":"bytes","hex":"1b5b41"}     with --record-bytes: what the terminal sent, before the
;;;                                    `next` it became; not looked at by a replay
;;;   {"t":"note","kind":K,"text":S}   what the editor made of it: K is command (the keys, the
;;;                                    command's name, the buffer), failed (an actor's turn
;;;                                    that failed: its name and why), echo (a message put in
;;;                                    the echo area), or screen (a hash of the screen painted)
;;;   {"t":"end","how":"quit"}         the last, when the editor ended as asked. If it died,
;;;                                    bin/heist-edit writes {"t":"end","how":"died","exit":N,
;;;                                    "stderr":S}: Fixpt's exit status and what it said. A
;;;                                    trace with no end was cut short (the machine, a kill).
;;; Recording, each is appended as it comes (one write: a trace is whole up
;;; to where the editor died). Replaying, the inputs are given from the
;;; trace in place of the front end's, and each note the editor makes is
;;; compared with the trace's next: the first that differs is where this
;;; run parts from the one recorded (`trace-diverged`), and from there the
;;; trace is let go.
;;;
;;; This file knows lines and their order. main.fx has the front ends that
;;; record and replay, and says what to note.
(module-parameters ())

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-split))
(hide (define json-m (load-module "json.fx")))
(hide (import json-m json-parse json-write json-ref-string json-str json-object json-field
              (type json json-members)))

"What recording and replaying do: the trace's own state, and its file."
(define-effect trace-eff (maxeff spin (read @ed) (write @ed) (alloc @ed) (io fs-read) (io fs-write)))

(define-type jsons (listof json acyclic))

"0: neither; 1: recording; 2: replaying."
(hide (define mode (ref int @ed) (new 0)))
(hide (define path (ref string @ed) (new "")))
"Replaying: the entries not yet met, and how many have been."
(hide (define left (ref jsons @ed) (new nil)))
(hide (define met (ref int @ed) (new 0)))
"Where a replay parted from its trace; \"\": it has not."
(hide (define parted (ref string @ed) (new "")))
"The terminal's bytes since the last `next`, newest first, as hex."
(hide (define bytes (ref (listof string acyclic) @ed) (new nil)))
(hide (define keep-bytes (ref bool @ed) (new #f)))

(define* trace-recording? (subr (read @ed) () bool) (lambda () (= (get mode) 1)))
(define* trace-replaying? (subr (read @ed) () bool) (lambda () (= (get mode) 2)))
(define* trace-diverged (subr (read @ed) () string) (lambda () (get parted)))
(define* trace-entries-met (subr (read @ed) () int) (lambda () (get met)))

"Entry `j` appended to the trace's file, if one is being recorded."
(define* trace-write! (subr trace-eff (json) unit)
  (lambda (j)
    (if (= (get mode) 1)
        (begin (append-file (get path) (the (bytevectorof @ed) (utf8->bytes (string->utf8 (string-append (json-write j) "\n")))))
               #u)
        #u)))

"Recording begun, into `file` (made empty), `header` its first entry;
`with-bytes`: the terminal's bytes kept too. #f if the file cannot be
written."
(define* trace-record! (subr trace-eff (string json bool) bool)
  (lambda (file header with-bytes)
    (tagcase (write-file file (the (bytevectorof @ed) (utf8->bytes (string->utf8 (string-append (json-write header) "\n")))))
      (#:done u (begin (set mode 1) (set path file) (set keep-bytes with-bytes) #t))
      (else y #f))))

"A byte the terminal sent, kept for the next `trace-bytes-written!`."
(define* trace-byte! (subr (maxeff (read @ed) (write @ed) (alloc @ed) spin) (int) unit)
  (lambda (b)
    (if (and (= (get mode) 1) (get keep-bytes))
        (let ((digit (lambda ((d int)) (string-ref "0123456789abcdef" d))))
          (set bytes (cons (list->string (list (digit (quotient b 16)) (digit (remainder b 16)))) (get bytes))))
        #u)))

"The bytes kept, written as one entry, if there are any."
(define* trace-bytes-written! (subr trace-eff () unit)
  (lambda ()
    (if (null? (get bytes))
        #u
        (let ((hex (loop go spin ((l (listof string acyclic) (get bytes)) (acc string "")) string
                     (if (null? l) acc (go (cdr l) (string-append (car l) acc))))))
          (begin (set bytes nil)
                 (trace-write! (json-object (list (json-field "t" (json-str "bytes")) (json-field "hex" (json-str hex))))))))))

"The trace in `file` taken up to replay: its first entry, or why not."
(define* trace-load! (subr trace-eff (string) (sumof (#:header json) (#:bad string)))
  (lambda (file)
    (tagcase (read-file file)
      (#:data d
        (tagcase (bytes->utf8 d)
          (#:text u
            (let ((entries
                   (loop go spin ((ls (listof string acyclic) (string-split (utf8->string u) #\newline)) (n int 1))
                            (sumof (#:ok jsons) (#:bad string))
                     (cond ((null? ls) (sum #:ok (the jsons nil)))
                           ((string=? (car ls) "") (go (cdr ls) (+ n 1)))
                           (else
                            (tagcase (json-parse (car ls))
                              (#:ok j (tagcase (go (cdr ls) (+ n 1))
                                        (#:ok js (sum #:ok (cons j js)))
                                        (#:bad why (sum #:bad why))))
                              (#:bad why (sum #:bad (string-append "line " (int->string n) ": " why)))))))))
              (tagcase entries
                (#:ok js
                  (if (and (pair? js) (string=? (json-ref-string (car js) "t") "trace"))
                      (begin (set mode 2) (set path file) (set left (cdr js)) (set met 1) (set parted "")
                             (sum #:header (car js)))
                      (sum #:bad "its first line is no trace's")))
                (#:bad why (sum #:bad why)))))
          (else y (sum #:bad "it is not text"))))
      (else y (sum #:bad "it cannot be read")))))

"The replay parted from its trace, for `why`: said once, the trace let go."
(define* trace-part! (subr (maxeff (read @ed) (write @ed) (alloc @ed)) (string) unit)
  (lambda (why)
    (if (= (get mode) 2)
        (begin (set parted (string-append "entry " (int->string (+ 1 (get met))) ": " why))
               (set mode 0) (set left nil))
        #u)))

"Replaying: the trace's next entry of kind `t` (\"next\", \"size\"), the
terminal's bytes passed over; none if the trace has ended (the replay is
over: `trace-replaying?` no longer) or its next is of another kind (the
replay has parted from it)."
(define* trace-take! (subr (maxeff (read @ed) (write @ed) (alloc @ed) spin) (string) (sumof (#:entry json) (#:none unit)))
  (lambda (t)
    (loop go (maxeff (read @ed) (write @ed) (alloc @ed) spin) () (sumof (#:entry json) (#:none unit))
      (let ((l (get left)))
        (cond ((not (= (get mode) 2)) (sum #:none #u))
              ((or (null? l) (string=? (json-ref-string (car l) "t") "end")) (begin (set mode 0) (set left nil) (sum #:none #u)))
              ((string=? (json-ref-string (car l) "t") "bytes") (begin (set left (cdr l)) (set met (+ 1 (get met))) (go)))
              ((string=? (json-ref-string (car l) "t") t)
               (begin (set left (cdr l)) (set met (+ 1 (get met))) (sum #:entry (car l))))
              (else (begin (trace-part! (string-append "the trace has " (json-write (car l)) ", and the editor asked for its " t))
                           (sum #:none #u))))))))

"Something the editor made of its input, `text`, of kind `kind`. Recording,
written. Replaying, it must be the trace's next entry, or the replay has
parted from it."
(define* trace-note! (subr trace-eff (string string) unit)
  (lambda (kind text)
    (let ((entry (lambda () (json-object (list (json-field "t" (json-str "note")) (json-field "kind" (json-str kind))
                                               (json-field "text" (json-str text)))))))
      (cond ((= (get mode) 1) (trace-write! (entry)))
            ((= (get mode) 2)
             (tagcase (trace-take! "note")
               (#:entry j
                 (if (and (string=? (json-ref-string j "kind") kind) (string=? (json-ref-string j "text") text))
                     #u
                     (begin (set met (- (get met) 1))
                            (trace-part! (string-append "the trace has " (json-write j) ", and the editor made " (json-write (entry)))))))
               ;; Parted already (said by `trace-take!`), or the trace ended before this note.
               (#:none u #u)))
            (else #u)))))
