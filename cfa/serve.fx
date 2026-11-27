;;; serve.fx: the CFA as a server (`bin/cfa --serve`), for a client such as
;;; the editor: requests on standard input, answers on standard output, a
;;; line each, as s7st's server's (s7st/main.fx): a word, a space, then
;;; fields separated by tabs, each with its backslashes, newlines and tabs
;;; escaped (\\, \n, \t).
;;;
;;; The dataset is texts by file name, of either language. A file's world
;;; is what is analysed with it: an FX-26 file's, every `.fx` file of its
;;; directory (as editor/calls.fx has it); a Scheme file's, itself. A text
;;; the dataset has is used in place of the file's.
;;;
;;; Requests:
;;;   file PATH TEXT      the dataset's text of PATH, now TEXT
;;;   forget PATH         PATH's text out of the dataset (the file's used)
;;;   notes KEY PATH      PATH's notes, answered once its world is analysed
;;;                       as the dataset has it now; KEY is given back
;;;   callees KEY PATH POS  the lambdas the innermost call around POS (in
;;;                       PATH, characters) can call, answered so too
;;;   callers KEY PATH POS  the calls that can call the innermost lambda
;;;                       around POS
;;;   contexts KEY PATH POS what the innermost variable or call around POS
;;;                       is in each context, where contexts differ
;;;   depth N             the depth of analyses from now (m-CFA; 0: 0CFA)
;;;   status              how the analysis that runs is doing
;;; Answers:
;;;   ready WHY           started: WHY empty, or why it did not
;;;   status WORLD TEXT   a `status`'s answer: the world analysed (empty:
;;;                       none), and engine.fx's `cf-status`
;;;   notes KEY PATH NOTES  each a line `start end text` (notes.fx)
;;;   callees KEY PATH FOUND UNKNOWN PLACE…
;;;                       FOUND 1 if there is a call around POS, else 0;
;;;                       UNKNOWN 1 if it may call code not known; each
;;;                       PLACE, a lambda it can call: four fields, PATH
;;;                       START END NAME
;;;   contexts KEY PATH TEXT  a `contexts`'s answer: notes.fx's context
;;;                       note there (`x: in line 4: inc ; in line 5: dec`),
;;;                       empty if none
;;;   callers KEY PATH FOUND NAME ESCAPED PLACE…
;;;                       the lambda's NAME (FOUND 0: none around POS);
;;;                       ESCAPED 1 if code not known may call it too; each
;;;                       PLACE a call that can call it, PATH START END and
;;;                       an empty NAME
;;;
;;; An analysis runs a slice at a time, requests read between slices: one
;;; that changes its world stops it, and it starts again.

(define* cf-text-of-file (subr (maxeff (io fs-read) spin) (string) string)
  (lambda (f) (tagcase (read-file f) (#:data d (tagcase (bytes->utf8 d) (#:text u (utf8->string u)) (else y ""))) (else y ""))))
"The number `s` writes in decimal (0 if none)."
(define* cf-decimal (subr spin (string) int)
  (lambda (s) (iterate go spin ((i int 0) (acc int 0)) int
                (if (>= i (string-length s)) acc
                    (let ((d (- (char->integer (string-ref s i)) 48)))
                      (if (and (>= d 0) (<= d 9)) (go (+ i 1) (+ (* acc 10) d)) acc))))))
"Whether `path` names a Scheme file, by its name."
(define* cf-scheme-file? (subr spin (string) bool)
  (lambda (p) (let ((n (string-length p)))
                (iterate ends spin ((l strings (list ".scm" ".sld" ".ss" ".sps" ".sch"))) bool
                  (and (pair? l) (or (and (>= n (string-length (car l))) (string=? (substring p (- n (string-length (car l))) n) (car l)))
                                     (ends (cdr l))))))))

(define-effect cf-serve-eff (maxeff fx-eff sc-eff (io fs-read) (io stdout) (io stdin) spin))

(define-type cf-text (productof (#:path string) (#:text string)))
(define-type cf-file-notes-of (productof (#:path string) (#:notes cf-notes)))
"A place in a file: a lambda's (named) or a call's."
(define-type cf-place (productof (#:path string) (#:start int) (#:end int) (#:name string)))
"What an analysed world keeps: each file's notes; each lambda, by number,
its place and whether it escaped; each call, its place, the lambdas it can
call, and whether it may call code not known."
(define-type cf-lambda-found (productof (#:place cf-place) (#:escaped bool)))
(define-type cf-call-found (productof (#:place cf-place) (#:callees ints) (#:unknown bool)))
"A reference's (or binder's) values: the lambdas among them, the sums
(where each is made, named by its tag, `#:none`), whether code not known
may be one, and the rest, said."
(define-type cf-ref-found (productof (#:place cf-place) (#:lambdas ints) (#:sums (listof cf-place acyclic)) (#:unknown bool) (#:others string)))
(define-type cf-world-notes
  (productof (#:key string) (#:files (listof cf-file-notes-of acyclic)) (#:contexts (listof cf-file-notes-of acyclic))
             (#:lambdas (arrayof cf-lambda-found @cf)) (#:calls (listof cf-call-found acyclic))
             (#:refs (listof cf-ref-found acyclic))))
"A request waiting for its world: `notes`, `callees` or `callers`, and
the name at its position (`cf-name-at`)."
(define-type cf-request-of (productof (#:kind string) (#:key string) (#:path string) (#:pos int) (#:at cf-name-here)))
"The name at a position: the name (\"\" if none), where it starts, and
whether it is the name a definition defines (`(define foo`, `(define*
foo`, `(define (foo`)."
(define-type cf-name-here (productof (#:name string) (#:start int) (#:defining bool)))
(define-type cf-job (productof (#:key string) (#:paths strings)))

(define cf-dataset (ref (listof cf-text acyclic) @cf) (new nil))
"Worlds analysed as the dataset has them: their files' notes."
(define cf-analysed (ref (listof cf-world-notes acyclic) @cf) (new nil))
(define cf-pending (ref (listof cf-request-of acyclic) @cf) (new nil))
(define cf-job-now (ref (sumof (#:none unit) (#:job cf-job)) @cf) (new (the (sumof (#:none unit) (#:job cf-job)) (sum #:none #u))))
(define cf-serve-depth (ref int @cf) (new 0))

;;; ------------------------------------------------------------ lines

"`s` with backslashes, newlines and tabs escaped; and back."
(define* cf-escape (subr spin (string) string)
  (lambda (s)
    (letrec ((go (subr spin (int (listof char acyclic)) (listof char acyclic))
               (lambda (i acc)
                 (if (>= i (string-length s)) acc
                     (let ((c (string-ref s i)))
                       (go (+ i 1) (cond ((char=? c #\\) (cons #\\ (cons #\\ acc)))
                                         ((char=? c #\newline) (cons #\n (cons #\\ acc)))
                                         ((char=? c #\tab) (cons #\t (cons #\\ acc)))
                                         (else (cons c acc)))))))))
      (reverse-list->string (go 0 nil)))))
(define* cf-unescape (subr spin (string) string)
  (lambda (s)
    (letrec ((go (subr spin (int (listof char acyclic)) (listof char acyclic))
               (lambda (i acc)
                 (cond ((>= i (string-length s)) acc)
                       ((and (char=? (string-ref s i) #\\) (< (+ i 1) (string-length s)))
                        (let ((c (string-ref s (+ i 1))))
                          (go (+ i 2) (cons (cond ((char=? c #\n) #\newline) ((char=? c #\t) #\tab) (else c)) acc))))
                       (else (go (+ i 1) (cons (string-ref s i) acc)))))))
      (reverse-list->string (go 0 nil)))))
(define* cf-answer (subr (maxeff spin (io stdout)) (string strings) unit)
  (lambda (word fields)
    (begin (write-out (string-append word " " (string-join (letrec ((go (subr spin (strings) strings)
                                                                      (lambda (l) (if (null? l) nil (cons (cf-escape (car l)) (go (cdr l)))))))
                                                             (go fields)) "\t")
                                     "\n"))
      #u)))

;;; ------------------------------------------------------------ worlds

"The world of `path`: its key."
(define* cf-world-key (subr spin (string) string)
  (lambda (p) (if (cf-scheme-file? p) (string-append "scheme:" p) (string-append "fx26:" (cf-directory-of p)))))
"The files of world `key`, sorted."
(define* cf-world-files (subr (maxeff (io fs-read) spin (alloc @cf)) (string) strings)
  (lambda (key)
    (if (and (>= (string-length key) 7) (string=? (substring key 0 7) "scheme:"))
        (list (substring key 7 (string-length key)))
        (let ((dir (substring key 5 (string-length key))))
          (tagcase (the (sumof (#:names (listof string @cf)) (#:failed io-error)) (list-dir (if (string=? dir "") "." dir)))
            (#:names ns (letrec ((go (subr (maxeff spin (read @cf) (read @globals)) ((listof string @cf) strings) strings)
                                     (lambda (l acc) (cond ((null? l) acc)
                                                           ((let ((n (string-length (car l)))) (and (> n 3) (string=? (substring (car l) (- n 3) n) ".fx")))
                                                            (go (cdr l) (cons (string-append dir (car l)) acc)))
                                                           (else (go (cdr l) acc))))))
                        (list-sort string<? (go ns nil))))
            (else y nil))))))
(define* cf-dataset-text (subr (maxeff (io fs-read) spin (read @cf)) (string) string)
  (lambda (p) (iterate go (maxeff (io fs-read) spin (read @cf)) ((l (listof cf-text acyclic) (get cf-dataset))) string
                (cond ((null? l) (cf-text-of-file p))
                      ((string=? (extract (car l) #:path) p) (extract (car l) #:text))
                      (else (go (cdr l)))))))

"World `key` out of those analysed (its dataset changed), and its
analysis, if it runs, stopped."
(define* cf-invalidate! (subr cf-eff (string) unit)
  (lambda (key)
    (begin
      (set cf-analysed (iterate go spin ((l (listof cf-world-notes acyclic) (get cf-analysed))) (listof cf-world-notes acyclic)
                         (cond ((null? l) nil) ((string=? (extract (car l) #:key) key) (go (cdr l)))
                               (else (cons (car l) (go (cdr l)))))))
      (tagcase (get cf-job-now)
        (#:job j (when (string=? (extract j #:key) key) (set cf-job-now (sum #:none #u))))
        (else y #u)))))

"Notes `ns`, as an answer's field: a line each."
(define* cf-notes-field (subr spin (cf-notes) string)
  (lambda (ns) (string-join (iterate go spin ((l cf-notes ns)) strings
                              (if (null? l) nil
                                  (cons (string-append (int->string (extract (car l) #:start)) " " (int->string (extract (car l) #:end)) " "
                                                       (extract (car l) #:text))
                                        (go (cdr l))))) "\n")))

"Every world file `path` is of (its own, and those importing it, a
library) out of those analysed, and the analysis that runs, if it is of
one, stopped: `path`'s text changed."
(define* cf-invalidate-path! (subr cf-eff (string) unit)
  (lambda (path)
    (begin
      (set cf-analysed (letrec ((has (subr spin ((listof cf-file-notes-of acyclic)) bool)
                                  (lambda (l) (and (pair? l) (or (string=? (extract (car l) #:path) path) (has (cdr l))))))
                                (go (subr spin ((listof cf-world-notes acyclic)) (listof cf-world-notes acyclic))
                                  (lambda (l) (cond ((null? l) nil) ((has (extract (car l) #:files)) (go (cdr l)))
                                                    (else (cons (car l) (go (cdr l))))))))
                         (go (get cf-analysed))))
      (tagcase (get cf-job-now)
        (#:job j (when (member? path (extract j #:paths) string=?) (set cf-job-now (sum #:none #u))))
        (else y #u))
      (cf-invalidate! (cf-world-key path)))))
(define* cf-world-notes-of (subr (maxeff spin (read @cf)) (string) (sumof (#:none unit) (#:some cf-world-notes)))
  (lambda (key) (iterate go (maxeff (read @cf) spin) ((l (listof cf-world-notes acyclic) (get cf-analysed))) (sumof (#:none unit) (#:some cf-world-notes))
                  (cond ((null? l) (sum #:none #u))
                        ((string=? (extract (car l) #:key) key) (sum #:some (car l)))
                        (else (go (cdr l)))))))

(define* cf-place-fields (subr spin (cf-place) strings)
  (lambda (p) (let-fields p ((path #:path) (start #:start) (end #:end) (name #:name)) (list path (int->string start) (int->string end) name))))
(define* cf-place-holds? (subr spin (cf-place string int) bool)
  (lambda (p path pos) (let-fields p ((p-path #:path) (start #:start) (end #:end)) (and (string=? p-path path) (<= start pos) (<= pos end)))))
(define* cf-place-size (subr pure (cf-place) int) (lambda (p) (let-fields p ((end #:end) (start #:start)) (- end start))))
(define* cf-flag (subr pure (bool) string) (lambda (b) (if b "1" "0")))

"The lambda of world `w` named `name`, by number, or -1: one in file
`path` first, the nearest at or after `from` (a definition's lambda
follows its name), then any."
(define* cf-lambda-named (subr (maxeff spin (read @cf)) (cf-world-notes string string int) int)
  (lambda (w name path from)
    (let ((ls (extract w #:lambdas)))
      (if (string=? name "") -1
          ;; Rank: 0 in `path` at or after `from` (nearer better), 1 in `path`, 2 elsewhere.
          (iterate go (maxeff spin (read @cf)) ((i int 0) (best int -1) (rank int 3) (dist int 0)) int
            (if (>= i (array-length ls)) best
                (let ((p (extract (array-ref ls i) #:place)))
                  (let-fields p ((p-name #:name) (p-path #:path) (start #:start)) (if (not (string=? p-name name)) (go (+ i 1) best rank dist)
                      (let* ((here (string=? p-path path))
                             (after (and here (>= start from)))
                             (r (cond (after 0) (here 1) (else 2)))
                             (d (if after (- start from) 0)))
                        (if (or (< r rank) (and (= r rank) (< d dist)))
                            (go (+ i 1) i r d)
                            (go (+ i 1) best rank dist))))))))))))
"Whether `c` ends a name."
(define* cf-delimiter? (subr pure (char) bool)
  (lambda (c) (or (char-whitespace? c) (char=? c #\() (char=? c #\)) (char=? c #\[) (char=? c #\])
                  (char=? c #\") (char=? c #\;) (char=? c #\') (char=? c #\`) (char=? c #\,))))
"The name at `pos` of text `t` (a position just after one counts), and
whether a definition defines it there."
(define* cf-name-at (subr spin (string int) cf-name-here)
  (lambda (t pos)
    (let* ((n (string-length t))
           (name-char? (lambda ((i int)) (and (>= i 0) (< i n) (not (cf-delimiter? (string-ref t i))))))
           (p (cond ((name-char? pos) pos) ((name-char? (- pos 1)) (- pos 1)) (else -1))))
      (if (< p 0) (product (#:name "") (#:start pos) (#:defining #f))
          (let* ((start (iterate go spin ((i int p)) int (if (name-char? (- i 1)) (go (- i 1)) i)))
                 (end (iterate go spin ((i int p)) int (if (name-char? i) (go (+ i 1)) i)))
                 (back (lambda ((from int)) (iterate go spin ((i int from)) int
                                              (if (and (> i 0) (char-whitespace? (string-ref t (- i 1)))) (go (- i 1)) i))))
                 ;; The word before the name, past a `(` (Scheme's `(define (foo`).
                 (b0 (back start))
                 (b (if (and (> b0 0) (char=? (string-ref t (- b0 1)) #\()) (back (- b0 1)) b0))
                 (w (iterate go spin ((i int b)) int (if (name-char? (- i 1)) (go (- i 1)) i)))
                 (word (substring t w b)))
            (product (#:name (substring t start end)) (#:start start)
                     (#:defining (and (< w b) (> w 0) (char=? (string-ref t (- w 1)) #\()
                                    (or (string=? word "define") (string=? word "define*"))))))))))
"Whether place `inner` lies within place `outer`."
(define* cf-place-within? (subr spin (cf-place cf-place) bool)
  (lambda (inner outer) (let-fields outer ((outer-path #:path) (outer-start #:start) (outer-end #:end)) (let-fields inner ((path #:path) (start #:start) (end #:end)) (and (string=? path outer-path)
                             (<= outer-start start) (<= end outer-end))))))

"The answer to a `callees` request `r` on lambda `l` of world `w`: every
lambda a call in `l`'s body can call, each once, and whether one may call
code not known; marked \"2\", with `l`'s name."
(define* cf-answer-calls-of! (subr (maxeff spin (io stdout) (read @cf)) (cf-request-of cf-world-notes int) unit)
  (lambda (r w l)
    (let-fields w ((lambdas #:lambdas) (calls #:calls)) (let-fields r ((key #:key) (path #:path)) (let* ((ls lambdas)
           (body (extract (array-ref ls l) #:place))
           (found (iterate go spin ((cs (listof cf-call-found acyclic) calls) (acc ints nil) (unknown bool #f))
                           (productof (#:lambdas ints) (#:unknown bool))
                    (cond ((null? cs) (product (#:lambdas (reverse acc)) (#:unknown unknown)))
                          ((cf-place-within? (extract (car cs) #:place) body)
                           (go (cdr cs)
                               (iterate add spin ((ks ints (extract (car cs) #:callees)) (acc ints acc)) ints
                                 (cond ((null? ks) acc) ((member? (car ks) acc =) (add (cdr ks) acc)) (else (add (cdr ks) (cons (car ks) acc)))))
                               (or unknown (extract (car cs) #:unknown))))
                          (else (go (cdr cs) acc unknown))))))
      (let-fields found ((unknown #:unknown) (found-lambdas #:lambdas)) (cf-answer "callees"
                 (append (list key path "2" (cf-flag unknown) (extract body #:name))
                         (iterate go (maxeff spin (read @cf)) ((k ints found-lambdas)) strings
                           (if (null? k) nil
                               (append (cf-place-fields (extract (array-ref ls (car k)) #:place)) (go (cdr k)))))))))))))

"The answer to request `r`, of world `w` analysed."
(define* cf-answer-request! (subr (maxeff spin (io stdout) (read @cf)) (cf-request-of cf-world-notes) unit)
  (lambda (r w)
    (let-fields w ((files #:files) (contexts #:contexts) (lambdas #:lambdas) (calls #:calls) (refs #:refs)) (let-fields r ((key #:key) (r-at #:at) (r-path #:path) (r-pos #:pos) (r-kind #:kind)) (let ((path r-path) (pos r-pos) (kind r-kind))
      (cond
        ((string=? kind "notes")
         (cf-answer "notes" (list key path
                                  (letrec ((find (subr spin ((listof cf-file-notes-of acyclic)) cf-notes)
                                                 (lambda (l) (cond ((null? l) nil)
                                                                   ((string=? (extract (car l) #:path) path) (extract (car l) #:notes))
                                                                   (else (find (cdr l)))))))
                                    (cf-notes-field (find files))))))
        ((string=? kind "contexts")
         ;; The narrowest context note around `pos`.
         (cf-answer "contexts"
                    (list key path
                          (letrec ((find (subr spin ((listof cf-file-notes-of acyclic)) cf-notes)
                                         (lambda (l) (cond ((null? l) nil) ((string=? (extract (car l) #:path) path) (extract (car l) #:notes)) (else (find (cdr l))))))
                                   (best (subr spin (cf-notes string int) string)
                                     (lambda (l t size)
                                       (cond ((null? l) t)
                                             ((and (<= (extract (car l) #:start) pos) (<= pos (extract (car l) #:end))
                                                   (or (< size 0) (< (- (extract (car l) #:end) (extract (car l) #:start)) size)))
                                              (best (cdr l) (extract (car l) #:text) (- (extract (car l) #:end) (extract (car l) #:start))))
                                             (else (best (cdr l) t size))))))
                            (best (find contexts) "" -1)))))
        ((string=? kind "callees")
         ;; The innermost call around `pos`; on a definition's name, or
         ;; where no call is, the calls in the body of the lambda the name
         ;; at `pos` names.
         (let* ((at r-at)
                (best (iterate go spin ((l (listof cf-call-found acyclic) calls) (best (sumof (#:none unit) (#:call cf-call-found)) (sum #:none #u))) (sumof (#:none unit) (#:call cf-call-found))
                       (cond ((null? l) best)
                             ((and (cf-place-holds? (extract (car l) #:place) path pos)
                                   (tagcase best (#:call b (< (cf-place-size (extract (car l) #:place)) (cf-place-size (extract b #:place)))) (else y #t)))
                              (go (cdr l) (sum #:call (car l))))
                             (else (go (cdr l) best)))))
                (named (if (or (extract at #:defining) (tagcase best (#:call c #f) (else y #t)))
                           (cf-lambda-named w (extract at #:name) path (extract at #:start))
                           -1)))
           (if (>= named 0)
               (cf-answer-calls-of! r w named)
           (tagcase best
             (#:call c (let-fields c ((unknown #:unknown) (callees #:callees)) (cf-answer "callees"
                                (append (list key path "1" (cf-flag unknown))
                                        (iterate go (maxeff spin (read @cf)) ((l ints callees)) strings
                                          (if (null? l) nil
                                              (append (cf-place-fields (extract (array-ref lambdas (car l)) #:place)) (go (cdr l)))))))))
             (else y (cf-answer "callees" (list key path "0" "0")))))))
        ((string=? kind "values")
         ;; The innermost reference or binder around `pos`: what reaches it.
         (let ((best (iterate go spin ((l (listof cf-ref-found acyclic) refs) (best (sumof (#:none unit) (#:ref cf-ref-found)) (sum #:none #u))) (sumof (#:none unit) (#:ref cf-ref-found))
                       (cond ((null? l) best)
                             ((and (cf-place-holds? (extract (car l) #:place) path pos)
                                   (tagcase best (#:ref b (< (cf-place-size (extract (car l) #:place)) (cf-place-size (extract b #:place)))) (else y #t)))
                              (go (cdr l) (sum #:ref (car l))))
                             (else (go (cdr l) best))))))
           (tagcase best
             (#:ref f (let-fields f ((place #:place) (unknown #:unknown) (others #:others) (f-lambdas #:lambdas) (sums #:sums)) (cf-answer "values"
                               (append (list key path "1" (extract place #:name) (cf-flag unknown) others)
                                       (iterate go (maxeff spin (read @cf)) ((l ints f-lambdas)) strings
                                         (if (null? l) nil
                                             (append (cf-place-fields (extract (array-ref lambdas (car l)) #:place)) (go (cdr l)))))
                                       ;; Then the sums, each named `#:tag`.
                                       (iterate go spin ((l (listof cf-place acyclic) sums)) strings
                                         (if (null? l) nil (append (cf-place-fields (car l)) (go (cdr l)))))))))
             (else y (cf-answer "values" (list key path "0" "" "0" ""))))))
        ((string=? kind "callers")
         ;; The lambda the name at `pos` names, else the innermost lambda
         ;; around `pos`.
         (let* ((ls lambdas)
                (at r-at)
                (named (cf-lambda-named w (extract at #:name) path (extract at #:start)))
                (best (iterate go (maxeff spin (read @cf)) ((i int 0) (best int -1)) int
                        (if (>= named 0) named
                        (if (>= i (array-length ls)) best
                            (let ((p (extract (array-ref ls i) #:place)))
                              (go (+ i 1)
                                  (if (and (cf-place-holds? p path pos)
                                           (or (< best 0) (< (cf-place-size p) (cf-place-size (extract (array-ref ls best) #:place)))))
                                      i best))))))))
           (if (< best 0)
               (cf-answer "callers" (list key path "0" "" "0"))
               (cf-answer "callers"
                          (append (list key path "1" (extract (extract (array-ref ls best) #:place) #:name)
                                        (cf-flag (extract (array-ref ls best) #:escaped)))
                                  (iterate go spin ((l (listof cf-call-found acyclic) calls)) strings
                                    (cond ((null? l) nil)
                                          ((member? best (extract (car l) #:callees) =)
                                           (append (cf-place-fields (extract (car l) #:place)) (go (cdr l))))
                                          (else (go (cdr l))))))))))
        (else #u)))))))

"The requests whose worlds are analysed, answered; the others kept."
(define* cf-answer-pending! (subr (maxeff cf-eff (io stdout)) () unit)
  (lambda ()
    (set cf-pending
         (iterate go (maxeff cf-eff (io stdout)) ((l (listof cf-request-of acyclic) (get cf-pending))) (listof cf-request-of acyclic)
           (if (null? l) nil
               (let ((r (car l)))
                 (tagcase (cf-world-notes-of (cf-world-key (extract r #:path)))
                   (#:some w (begin (cf-answer-request! r w) (go (cdr l))))
                   (else y (cons r (go (cdr l)))))))))))

"An analysis started, if none runs and a request waits for one."
(define* cf-schedule! (subr cf-serve-eff () unit)
  (lambda ()
    (tagcase (get cf-job-now)
      (#:job j #u)
      (else y
        (unless (null? (get cf-pending))
          (let* ((key (cf-world-key (extract (car (get cf-pending)) #:path)))
                 (scheme (and (>= (string-length key) 7) (string=? (substring key 0 7) "scheme:")))
                 (texts-of (lambda ((ps strings))
                             (iterate go (maxeff (io fs-read) spin (read @cf)) ((l strings ps)) strings
                               (if (null? l) nil (cons (cf-dataset-text (car l)) (go (cdr l)))))))
                 (own (cf-world-files key))
                 ;; A Scheme file's world: the libraries it imports too (scheme.fx).
                 (paths (if scheme
                            (iterate go spin ((l (listof sc-world-file acyclic) (sc-world-files own (texts-of own)))) strings
                              (if (null? l) nil (cons (extract (car l) #:path) (go (cdr l)))))
                            own))
                 (texts (texts-of paths)))
            (begin
              (if scheme
                  (cf-start! cf-scheme (sc-world paths texts) (get cf-serve-depth))
                  (cf-start! cf-fx26 (fx-world paths texts) (get cf-serve-depth)))
              (set cf-job-now (sum #:job (product (#:key key) (#:paths paths)))))))))))

"Where span `sp` is, as a place named `name`."
(define* cf-span-place (subr cf-eff (cf-span string) cf-place)
  (lambda (sp name) (let-fields sp ((file #:file) (start #:start) (end #:end)) (product (#:path (cf-file-name file)) (#:start start) (#:end end) (#:name name)))))
"The world just analysed's lambdas, as places, and whether each escaped."
(define* cf-lambdas-found (subr cf-eff () (arrayof cf-lambda-found @cf))
  (lambda ()
    (let* ((ls (get cf-lambda-array))
           (a (the (arrayof cf-lambda-found @cf) (make-array (array-length ls) (product (#:place (product (#:path "") (#:start 0) (#:end 0) (#:name ""))) (#:escaped #f))))))
      (iterate go cf-eff ((i int 0)) (arrayof cf-lambda-found @cf)
        (if (>= i (array-length ls)) a
            (let ((info (array-ref ls i)))
              (let-fields info ((span #:span) (name #:name)) (begin (array-set! a i (product (#:place (cf-span-place span name))
                                              (#:escaped (= (table-ref (get cf-escaped) i 0) 1))))
                (go (+ i 1))))))))))
"The world just analysed's calls: each its place, the lambdas it can call
(each once), and whether it may call code not known."
(define* cf-calls-found (subr cf-eff () (listof cf-call-found acyclic))
  (lambda ()
    (iterate go cf-eff ((cs (listof call-info acyclic) (get cf-calls)) (i int (- (length (get cf-calls)) 1)) (acc (listof cf-call-found acyclic) nil)) (listof cf-call-found acyclic)
      (if (null? cs) acc
          (let* ((ops (table-ref (get cf-callees) i nil))
                 (ls (delete-duplicates (map (lambda ((v int)) (closure-lambda (quotient v 4))) (filter closure-val? ops)) =)))
            (go (cdr cs) (- i 1)
                (cons (product (#:place (cf-span-place (extract (car cs) #:span) "")) (#:callees ls) (#:unknown (vals-has? ops cf-unknown)))
                      acc)))))))

"The world just analysed's references that some value reaches: each its
place, the lambdas among the values (each once), whether code not known
may be one, and the others, said."
(define* cf-refs-found (subr cf-eff () (listof cf-ref-found acyclic))
  (lambda ()
    (iterate go cf-eff ((rs (listof ref-info acyclic) (get cf-refs)) (i int (- (length (get cf-refs)) 1)) (acc (listof cf-ref-found acyclic) nil)) (listof cf-ref-found acyclic)
      (if (null? rs) acc
          (let ((vs (table-ref (get cf-ref-vals) i nil)))
            (if (null? vs) (go (cdr rs) (- i 1) acc)
                (let* ((ls (delete-duplicates (map (lambda ((v int)) (closure-lambda (quotient v 4))) (filter closure-val? vs)) =))
                       (sum-site? (lambda ((v int)) (and (site-val? v) (string=? (extract (site-info-of (quotient v 4)) #:kind) "sum"))))
                       ;; Each sum made, once a place: its site's span, named `#:tag`.
                       (sums (iterate s cf-eff ((l vals (filter sum-site? vs)) (acc (listof cf-place acyclic) nil)) (listof cf-place acyclic)
                               (if (null? l) (reverse acc)
                                   (let* ((info (site-info-of (quotient (car l) 4)))
                                          (pl (cf-span-place (extract info #:span) (string-append "#:" (extract info #:tag)))))
                                     (let-fields pl ((path #:path) (start #:start)) (s (cdr l) (if (iterate has spin ((a (listof cf-place acyclic) acc)) bool
                                                      (and (pair? a) (or (and (string=? (extract (car a) #:path) path)
                                                                              (= (extract (car a) #:start) start))
                                                                         (has (cdr a)))))
                                                    acc (cons pl acc))))))))
                       (rest (filter (lambda ((v int)) (not (or (closure-val? v) (= v cf-unknown) (sum-site? v)))) vs)))
                  (go (cdr rs) (- i 1)
                      (cons (product (#:place (cf-span-place (extract (car rs) #:span) (extract (car rs) #:name)))
                                     (#:lambdas ls) (#:sums sums) (#:unknown (vals-has? vs cf-unknown))
                                     (#:others (if (null? rest) "" (cf-say rest))))
                            acc)))))))))

"A slice of the analysis that runs; if it is done, its world's notes kept,
and the requests waiting on them answered."
(define* cf-slice! (subr (maxeff cf-eff (io stdout)) () unit)
  (lambda ()
    (tagcase (get cf-job-now)
      (#:job j (let-fields j ((key #:key) (paths #:paths)) (when (cf-step! 2000)
               (set cf-analysed (cons (product (#:key key)
                                               (#:files (iterate go cf-eff ((ps strings paths)) (listof cf-file-notes-of acyclic)
                                                        (if (null? ps) nil
                                                            (let ((n (cf-file-notes (cf-file (car ps)))))
                                                              (cons (product (#:path (car ps)) (#:notes n)) (go (cdr ps)))))))
                                               (#:contexts (iterate go cf-eff ((ps strings paths)) (listof cf-file-notes-of acyclic)
                                                           (if (null? ps) nil
                                                               (let ((n (cf-file-context-notes (cf-file (car ps)))))
                                                                 (cons (product (#:path (car ps)) (#:notes n)) (go (cdr ps)))))))
                                               (#:lambdas (cf-lambdas-found))
                                               (#:calls (cf-calls-found))
                                               (#:refs (cf-refs-found)))
                                      (get cf-analysed)))
               (set cf-job-now (sum #:none #u))
               (cf-answer-pending!))))
      (else y #u))))

(define* cf-serve-request! (subr cf-serve-eff (string) unit)
  (lambda (line)
    (let* ((sp (iterate go spin ((i int 0)) int
                 (cond ((>= i (string-length line)) i) ((char=? (string-ref line i) #\space) i) (else (go (+ i 1))))))
           (word (substring line 0 sp))
           (fields (if (>= sp (string-length line)) nil
                       (iterate go spin ((l strings (string-split (substring line (+ sp 1) (string-length line)) #\tab))) strings
                         (if (null? l) nil (cons (cf-unescape (car l)) (go (cdr l)))))))
           (field (lambda ((i int)) (letrec ((nth (subr spin (strings int) string) (lambda (l k) (cond ((null? l) "") ((= k 0) (car l)) (else (nth (cdr l) (- k 1)))))))
                                      (nth fields i)))))
      (cond
        ((string=? word "file")
         (let ((p (field 0)))
           (begin
             (set cf-dataset (cons (product (#:path p) (#:text (field 1)))
                                   (iterate go spin ((l (listof cf-text acyclic) (get cf-dataset))) (listof cf-text acyclic)
                                     (cond ((null? l) nil) ((string=? (extract (car l) #:path) p) (go (cdr l))) (else (cons (car l) (go (cdr l))))))))
             (cf-invalidate-path! p))))
        ((string=? word "forget")
         (let ((p (field 0)))
           (begin
             (set cf-dataset (iterate go spin ((l (listof cf-text acyclic) (get cf-dataset))) (listof cf-text acyclic)
                               (cond ((null? l) nil) ((string=? (extract (car l) #:path) p) (go (cdr l))) (else (cons (car l) (go (cdr l)))))))
             (cf-invalidate-path! p))))
        ((or (string=? word "notes") (string=? word "callees") (string=? word "callers") (string=? word "contexts") (string=? word "values"))
         (begin (set cf-pending (append (get cf-pending)
                                        (list (product (#:kind word) (#:key (field 0)) (#:path (field 1)) (#:pos (cf-decimal (field 2)))
                                                       (#:at (if (or (string=? word "callees") (string=? word "callers"))
                                                               (cf-name-at (cf-dataset-text (field 1)) (cf-decimal (field 2)))
                                                               (product (#:name "") (#:start 0) (#:defining #f))))))))
           (cf-answer-pending!)))
        ((string=? word "status")
         (cf-answer "status" (list (tagcase (get cf-job-now) (#:job j (extract j #:key)) (else y "")) (cf-status))))
        ((string=? word "depth")
         (begin (set cf-serve-depth (cf-decimal (field 0)))
           (set cf-analysed nil) (set cf-job-now (sum #:none #u))))
        (else #u)))))

"The server: requests read, and analyses run a slice at a time, requests
read between slices. Its exit status, when its input ends."
(define* cf-serve (subr cf-serve-eff () int)
  (lambda ()
    (let ((next (lambda ()
                  (tagcase (read-line)
                    (#:line l (begin (cf-serve-request! l) #t))
                    (else y #f)))))
      (begin
        (cf-schedule!)
        (tagcase (get cf-job-now)
          (#:job j (begin (cf-slice!) (if (stdin-ready?) (if (next) (cf-serve) 0) (cf-serve))))
          (else y (if (next) (cf-serve) 0)))))))
