;;; casing.fx: casing's command line. `casing FILE` reads a model and runs
;;; its commands in order, saying what each found. Options, for every
;;; command (a command's own `#:instances` and so on win):
;;;   --instances N   show up to N instances (or counterexamples) of each
;;;   --count         count them all
;;;   --limit N       find no more than N
;;;   --symmetry N    break symmetry with lex-leader predicates N cells long
;;;                   (20 if not said; 0, none) Its module files are
;;; made once, in order, from those before them (as combo/combo.fx makes
;;; combo).
;; Macros: kit's (docs/macros.md).
(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop let-fields)))

(define m-sat (load-module "../combo/sat.fx"))
(define m-circuit ((load-module "circuit.fx") m-sat))
(define m-matrix ((load-module "matrix.fx") m-sat m-circuit))
(hide (define m-model ((load-module "model.fx") m-sat m-circuit m-matrix)))
(hide (define m-draw (load-module "draw.fx")))
(hide (import m-draw with-pictures lines-of))
(import m-sat (effect cb-eff) (type strings))
(import m-model read-model run-model-with default-settings with-instances with-count with-limit with-symmetry with-check (type datums) (type settings))

"Fixpt's own reader of FX-26, which keeps its state in its regions and
leaves a form it cannot read by an escape."
(hide (define fx-reader ((proj (load-module "fx26:eager-reader.fx") @s @e @m @c))))
(import fx-reader eager-start-fx26 eager-feed-string eager-feed eager-status eager-state-message eager-state-data)
(define-effect reader-eff
  (maxeff (read @s) (write @s) (alloc @s) (read @m) (write @m) (alloc @m)
          (read @c) (write @c) (alloc @c) (read @e) (goto @e) (comefrom @e)))
(define-effect main-eff (maxeff cb-eff reader-eff (io stdout) (io stderr) (io fs-read) (io args) (alloc @a) (read @a)))

(define* say (subr (io stdout) (string) unit) (lambda (s) (tagcase (write-out s) (#:done u #u) (#:failed e #u))))
(define* say-err (subr (io stderr) (string) unit) (lambda (s) (tagcase (write-err s) (#:done u #u) (#:failed e #u))))

"A file's forms, or why they could not be read."
(define* read-forms (subr main-eff (string) (sumof (#:forms datums) (#:failed string)))
  (lambda (file)
    (tagcase (the (sumof (#:data (bytevectorof @cb)) (#:failed io-error)) (read-file file))
      (#:failed e (sum #:failed (string-append "casing: cannot read " file)))
      (#:data b
        (tagcase (bytes->utf8 b)
          (#:bad k (sum #:failed (string-append "casing: not UTF-8: " file)))
          (#:text t
            (let ((st (eager-feed (eager-feed-string (eager-start-fx26) (utf8->string t)) #\newline)))
              (case (eager-status st)
                ((complete)
                 (sum #:forms (loop go spin ((l (listof datum acyclic) (eager-state-data st))) datums
                              (if (null? l) nil (cons (car l) (go (cdr l)))))))
                ((error) (sum #:failed (string-append file (string-append ": " (eager-state-message st)))))
                (else (sum #:failed (string-append file ": a form is not closed")))))))))))

"A whole number written in decimal, or -1."
(define* whole (subr spin (string) int)
  (lambda (s)
    (letrec ((go (subr spin (int int) int)
               (lambda (i acc)
                 (if (>= i (string-length s)) acc
                     (let ((d (- (char->integer (string-ref s i)) 48)))
                       (if (and (>= d 0) (<= d 9)) (go (+ i 1) (+ (* acc 10) d)) -1))))))
      (if (= (string-length s) 0) -1 (go 0 0)))))

"The command line: its settings and its one file, or why not."
(define-type invocation (productof (#:settings settings) (#:file string) (#:bad string) (#:draw bool)))
(hide (define* invoked (subr (maxeff spin (read @a) (read @globals)) ((listof string @a)) invocation)
  (lambda (as)
    (loop go (maxeff spin (read @a) (read @globals)) ((l (listof string @a) as) (s settings default-settings) (file string "") (draw bool #f)) invocation
      (let ((bad (lambda ((why string)) (product (#:settings s) (#:file file) (#:bad why) (#:draw draw)))))
        (cond ((null? l) (if (string=? file "") (bad "no model named") (product (#:settings s) (#:file file) (#:bad "") (#:draw draw))))
              ((string=? (car l) "--count") (go (cdr l) (with-count s) file draw))
              ((string=? (car l) "--draw") (go (cdr l) s file #t))
              ((string=? (car l) "--check-symmetry") (go (cdr l) (with-check s) file draw))
              ((or (string=? (car l) "--instances") (string=? (car l) "--symmetry") (string=? (car l) "--limit"))
               (if (null? (cdr l)) (bad (string-append (car l) " needs a number"))
                   (let ((n (whole (car (cdr l)))))
                     (cond ((< n 0) (bad (string-append (car l) " needs a whole number")))
                           ((string=? (car l) "--instances") (go (cdr (cdr l)) (with-instances s n) file draw))
                           ((string=? (car l) "--limit") (go (cdr (cdr l)) (with-limit s n) file draw))
                           (else (go (cdr (cdr l)) (with-symmetry s n) file draw))))))
              ((and (> (string-length (car l)) 1) (char=? (string-ref (car l) 0) #\-))
               (bad (string-append "what option is this? " (car l))))
              ((not (string=? file "")) (bad "one model at a time"))
              (else (go (cdr l) s (car l) draw))))))))

(define* main (subr main-eff () int)
  (lambda ()
    (let ((inv (invoked (the (listof string @a) (args)))))
      (let-fields inv ((bad #:bad) (settings #:settings) (file #:file) (draw #:draw)) (if (not (string=? bad ""))
          (begin (say-err (string-append "casing: " (string-append bad
                            "\nusage: casing [--instances N] [--count] [--limit N] [--symmetry N] [--draw] FILE\n"))) 2)
          (tagcase (read-forms file)
            (#:failed why (begin (say-err (string-append why "\n")) 1))
            (#:forms ds
              (begin
                ;; --draw: a picture after each instance (draw.fx), from what is written of it.
                (loop go main-eff ((l strings (let ((said (run-model-with (read-model ds) settings)))
                                                (if (not draw) said
                                                    (with-pictures (loop flat spin ((l strings said)) strings
                                                                     (if (null? l) nil (append (lines-of (car l)) (flat (cdr l))))))))))
                           unit
                  (if (null? l) #u (begin (say (string-append (car l) "\n")) (go (cdr l)))))
                0))))))))
