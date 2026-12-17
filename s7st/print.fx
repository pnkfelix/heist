;;; print.fx: `write` and `display` -- a value's external representation.
;;;
;;; A cyclic list or vector is not written with datum labels (R7RS's
;;; `write` would): printing stops after `s7-print-limit` items with
;;; `...`, so that it ends.


"`s` on `l`, an immutable list."
(define* s7-push (subr pure (string (listof string acyclic)) (listof string acyclic))
  (lambda (s l) (cons s l)))

(define s7-print-limit int 100000)

"Whether symbol name `s` must be written between bars: it is empty, would
read as a number, or has a character a symbol read cannot."
(define* s7-bar-symbol? (subr (maxeff spin (alloc @sc) (read @sc)) (string) bool)
  (lambda (s)
    (let ((n (string-length s)))
      (letrec ((odd (subr spin (int) bool)
                 (lambda (i) (and (< i n)
                                  (or (char-delimiter? (string-ref s i)) (char-in? (string-ref s i) "'`,#")
                                      (char=? (string-ref s i) #\[) (char=? (string-ref s i) #\])
                                      (odd (+ i 1)))))))
        (or (= n 0)
            (string=? s ".")
            (char=? (string-ref s 0) #\#)
            (odd 0)
            (typecase (s7-parse-number s 10) (bool b #f) (else y #t)))))))


"Ints `l`, each after a space but the first, then `end`."
(define* s7-join-ints (subr spin ((listof int acyclic) string) (listof string acyclic))
  (lambda (l end)
    (cond ((null? l) (list end))
          ((null? (cdr l)) (list (int->string (car l)) end))
          (else (cons (int->string (car l)) (cons " " (s7-join-ints (cdr l) end)))))))


"String `s` as `write` writes it: quoted, escaped."
(define* s7-quote-string (subr spin (string string) string)
  (lambda (s quote)
    (let ((n (string-length s)))
      (letrec ((go (subr spin (int (listof string acyclic)) (listof string acyclic))
                 (lambda (i acc)
                   (if (>= i n) acc
                       (let* ((c (string-ref s i)) (k (char->integer c)))
                         (go (+ i 1)
                             (cons (cond ((char=? c #\\) "\\\\")
                                         ((string=? (char->string c) quote) (string-append "\\" quote))
                                         ((char=? c #\newline) "\\n")
                                         ((char=? c #\tab) "\\t")
                                         ((= k 13) "\\r")
                                         ((< k 32) (string-append "\\x" (hex-string k) ";"))
                                         (else (char->string c)))
                                   acc)))))))
        (string-concatenate (reverse (the (listof string acyclic) (cons quote (go 0 (list quote))))))))))

"Which pairs (by car cell) and vectors of `v` a datum label must mark, as
`write` marks them: those a cycle comes back to; or, if `shared`, those met
more than once. Each mapped to -1 (not yet numbered). A list's tail is
walked in a loop, not by recursion."
(define-type s7-marks (productof (#:pairs (mapping (ref s7-value @sc) int @sc)) (#:vecs (mapping (arrayof s7-value @sc) int @sc))))
(define* s7-label-marks (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value bool) s7-marks)
  (lambda (v shared)
    (let ((need (product (#:pairs (the (mapping (ref s7-value @sc) int @sc) (make-mapping (identity-of (ref s7-value @sc)))))
                         (#:vecs (the (mapping (arrayof s7-value @sc) int @sc) (make-mapping (identity-of (arrayof s7-value @sc)))))))
          ;; 1: being walked (on the stack); 2: walked.
          (pstate (the (mapping (ref s7-value @sc) int @sc) (make-mapping (identity-of (ref s7-value @sc)))))
          (vstate (the (mapping (arrayof s7-value @sc) int @sc) (make-mapping (identity-of (arrayof s7-value @sc))))))
      (let-fields need ((pairs #:pairs) (vecs #:vecs)) (letrec ((seen-pair (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) ((ref s7-value @sc)) bool)
                 ;; Whether pair (cell) `c` has been met: if so, marked if it must be.
                 (lambda (c)
                   (let ((st (mapping-ref pstate c 0)))
                     (cond ((= st 0) #f)
                           ((or (= st 1) shared) (begin (mapping-set! pairs c -1) #t))
                           (else #t)))))
               (visit (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value) unit)
                 (lambda (x)
                   (tagcase x
                     (#:pair p (unless (seen-pair (extract p #:car)) (chain x nil)))
                     (#:vec a (let ((st (mapping-ref vstate a 0)))
                              (cond ((= st 0) (begin (mapping-set! vstate a 1)
                                                (iterate each (maxeff spin (read @sc) (write @sc) (alloc @sc)) ((l s7-values (array->list a))) unit
                                                  (unless (null? l) (visit (car l)) (each (cdr l))))
                                                (mapping-set! vstate a 2)))
                                    ((or (= st 1) shared) (mapping-set! vecs a -1))
                                    (else #u))))
                     (else y #u))))
               ;; A list's pairs from `x` (not met yet), each on the stack while its tail is walked.
               (chain (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value (listof (ref s7-value @sc) acyclic)) unit)
                 (lambda (x walked)
                   (tagcase x
                     (#:pair p (let-fields p ((car #:car) (cdr #:cdr)) (if (seen-pair car) (done walked)
                                 (begin (mapping-set! pstate car 1)
                                   (visit (get car))
                                   (chain (get cdr) (cons car walked))))))
                     (else y (begin (visit y) (done walked))))))
               (done (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) ((listof (ref s7-value @sc) acyclic)) unit)
                 (lambda (l) (unless (null? l) (mapping-set! pstate (car l) 2) (done (cdr l))))))
        (begin (visit v) need))))))

"Value `v` shown, its datum labels as `labels` says: 0, none (`write-simple`:
it ends, on a cycle, at `s7-print-limit` items); 1, where a cycle comes
back (`write`, `display`); 2, wherever a pair or vector is met twice
(`write-shared`)."
(define* s7-show-with (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value bool int) string)
  (lambda (v write? labels)
   (let* ((marks (if (= labels 0)
                     (product (#:pairs (the (mapping (ref s7-value @sc) int @sc) (make-mapping (identity-of (ref s7-value @sc)))))
                              (#:vecs (the (mapping (arrayof s7-value @sc) int @sc) (make-mapping (identity-of (arrayof s7-value @sc))))))
                     (s7-label-marks v (= labels 2))))
          (next (the (ref int @sc) (new 0)))
          ;; The label `x` has, if it must have one: "#n=" the first time, "#n#" after; else "".
          (label (lambda ((x s7-value))
                   (let ((number (lambda ((n int) (fresh (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (int) unit)))
                                   (if (>= n 0) (string-append "#" (int->string n) "#")
                                       (let ((k (get next)))
                                         (begin (set next (+ k 1)) (fresh k) (string-append "#" (int->string k) "=")))))))
                     (tagcase x
                       (#:pair p (let-fields p ((car #:car)) (let ((n (mapping-ref (extract marks #:pairs) car -2)))
                                 (if (= n -2) "" (number n (lambda ((k int)) (mapping-set! (extract marks #:pairs) car k)))))))
                       (#:vec a (let ((n (mapping-ref (extract marks #:vecs) a -2)))
                                (if (= n -2) "" (number n (lambda ((k int)) (mapping-set! (extract marks #:vecs) a k))))))
                       (else y ""))))))
    (letrec ((go (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value (listof string acyclic) int)
                       (productof (#:out (listof string acyclic)) (#:left int)))
               ;; `v` shown onto `acc` (last first), `left` items more allowed.
               (lambda (v acc left)
                 (let ((one (lambda ((s string)) (product (#:out (s7-push s acc)) (#:left (- left 1))))))
                   (if (<= left 0) (product (#:out (s7-push "..." acc)) (#:left 0))
                       (tagcase v
                         (#:null u (one "()"))
                         (#:unspec u (one "#<unspecified>"))
                         (#:undef u (one "#<undefined>"))
                         (#:eof u (one "#<eof>"))
                         (#:bool b (one (if b "#t" "#f")))
                         (#:int i (one (int->string i)))
                         (#:ratio q (let-fields q ((num #:num) (den #:den)) (one (string-append (int->string num) "/" (int->string den)))))
                         (#:real r (one (f64->string r)))
                         (#:char c (one (if write? (written-char c) (char->string c))))
                         (#:str s (one (if write? (s7-quote-string (get s) "\"") (get s))))
                         (#:sym s (let ((name (s7-symbol-name s)))
                                  (one (if (and write? (s7-bar-symbol? name)) (s7-quote-string name "|") name))))
                         (#:pair p (let ((l (label v)))
                                   (cond ((string=? l "") (pair-items v (s7-push "(" acc) (- left 1) #t))
                                         ((char=? (string-ref l (- (string-length l) 1)) #\#) (one l))
                                         (else (pair-items v (s7-push "(" (s7-push l acc)) (- left 1) #t)))))
                         (#:vec a (let ((l (label v)))
                                  (cond ((string=? l "") (items (array->list a) (s7-push "#(" acc) left #t))
                                        ((char=? (string-ref l (- (string-length l) 1)) #\#) (one l))
                                        (else (items (array->list a) (s7-push "#(" (s7-push l acc)) left #t)))))
                         (#:bytes a (one (string-concatenate (cons "#u8(" (s7-join-ints (array->list a) ")")))))
                         (#:proc c (one (let ((n (get (extract c #:name))))
                                        (if (string=? n "") "#<procedure>" (string-append "#<procedure " n ">")))))
                         (#:prim p (one (string-append "#<procedure " (extract p #:name) ">")))
                         (#:cont c (one "#<continuation>"))
                         (#:multi l (if (null? l) (product (#:out acc) (#:left left))
                                      (items l acc left #f)))
                         (#:record r (let ((data (s7-image-data v)))
                                       (typecase data
                                         (string d (let ((svg (s7-image-svg v)))
                                                     (typecase svg
                                                       (string t (one (svg-literal t)))
                                                       (else y (one (string-append "#Limg\"" d "\""))))))
                                         (else y (let ((l (s7-literal-parts v)))
                                                   (if (pair? l)
                                                       (one (string-append "#L" (car l) (s7-quote-string (car (cdr l)) "\"")))
                                                       (record-of r acc left)))))))
                         (#:rtd r (one (string-append "#<record-type " (extract r #:name) ">")))
                         (#:port p (one (if (extract p #:input) "#<input-port>" "#<output-port>")))
                         (#:table t (one (string-append "#<hash-table " (int->string (get (extract t #:count))) ">")))
                         (#:env u (one "#<environment>"))
                         (#:errobj e (let-fields e ((message #:message) (e-irritants #:irritants)) (let ((irritants (tagcase (s7-list-items e-irritants) (#:some l l) (#:none u nil))))
                                     (if write?
                                         (items-then irritants (cons (string-append "#<error " (s7-quote-string message "\""))
                                                                     acc)
                                                     left ">")
                                         (items-then irritants (cons message acc) left ""))))))))))
             ;; A list's items from pair `v`, the first not to have a space before it.
             (pair-items (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value (listof string acyclic) int bool)
                               (productof (#:out (listof string acyclic)) (#:left int)))
               (lambda (v acc left first)
                 (tagcase v
                   (#:null u (product (#:out (s7-push ")" acc)) (#:left left)))
                   (#:pair p (let-fields p ((car #:car) (cdr #:cdr)) (if (and (not first) (not (= (mapping-ref (extract marks #:pairs) car -2) -2)))
                               ;; A tail a label marks: written after a dot.
                               (let ((r (go v (s7-push " . " acc) left)))
                                 (let-fields r ((out #:out) (left #:left)) (product (#:out (s7-push ")" out)) (#:left left))))
                               (let ((r (go (get car) (if first acc (s7-push " " acc)) left)))
                                 (let-fields r ((out #:out) (left #:left)) (pair-items (get cdr) out left #f))))))
                   (else y (let ((r (go y (cons " . " acc) left)))
                             (let-fields r ((out #:out) (left #:left)) (product (#:out (s7-push ")" out)) (#:left left))))))))
             ;; Items `l`, then `)` if `close`.
             (items (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-values (listof string acyclic) int bool)
                          (productof (#:out (listof string acyclic)) (#:left int)))
               (lambda (l acc left close)
                 (iterate each (maxeff spin (read @sc) (write @sc) (alloc @sc)) ((l s7-values l) (acc (listof string acyclic) acc) (left int left) (first bool #t)) (productof (#:out (listof string acyclic)) (#:left int))
                   (if (null? l) (product (#:out (if close (s7-push ")" acc) acc)) (#:left left))
                       (let ((r (go (car l) (if first acc (cons " " acc)) left)))
                         (let-fields r ((out #:out) (left #:left)) (each (cdr l) out left #f)))))))
             ;; Irritants after a message, each after a space, then `end`.
             (items-then (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-values (listof string acyclic) int string)
                               (productof (#:out (listof string acyclic)) (#:left int)))
               (lambda (l acc left end)
                 (if (null? l) (product (#:out (s7-push end acc)) (#:left left))
                     (let ((r (go (car l) (cons " " acc) left)))
                       (let-fields r ((out #:out) (left #:left)) (items-then (cdr l) out left end))))))
             (record-of (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-record (listof string acyclic) int)
                              (productof (#:out (listof string acyclic)) (#:left int)))
               (lambda (r acc left)
                 (let-fields r ((rtd #:rtd) (r-fields #:fields)) (letrec ((fields (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-symbols int (listof string acyclic) int)
                                        (productof (#:out (listof string acyclic)) (#:left int)))
                            (lambda (names i acc left)
                              (if (null? names) (product (#:out (s7-push ">" acc)) (#:left left))
                                  (let ((g (go (array-ref r-fields i)
                                               (cons (string-append " " (s7-symbol-name (car names)) "=") acc) left)))
                                    (let-fields g ((out #:out) (left #:left)) (fields (cdr names) (+ i 1) out left)))))))
                   (fields (extract rtd #:fields) 0
                           (cons (string-append "#<" (extract rtd #:name)) acc) left))))))
      (string-concatenate (reverse (extract (go v nil s7-print-limit) #:out)))))))

"Value `v` as `write` (if `write?`) or `display` shows it, a cycle marked
with datum labels."
(define* s7-show (subr (maxeff spin (read @sc) (write @sc) (alloc @sc)) (s7-value bool) string)
  (lambda (v write?) (s7-show-with v write? 1)))
