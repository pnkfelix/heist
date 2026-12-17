;;; symbol.fx: alibi's ground symbols (terms with no variables): ratso's
;;; symbol.rs (which is libgringo's symbol.cc), in FX-26.
;;;
;;; A symbol is written as alibi's notation has it (read.fx): `#:a` a name,
;;; `(f #:x 1)`, `[#:x 1]` a tuple, `(- #:a)` and `(- (f 1))` classically
;;; negated. A name that is an atom (it has no arguments) is written `(a)`:
;;; `sym-atom-text`. `sym-clingo` writes a symbol as clingo does (`f(x,1)`,
;;; `(x,1)`, `-a`).
;;;
;;; A symbol is an int: its number in the tables here, where each symbol
;;; is once (interned), so that two are the same symbol exactly when they
;;; are the same int. A symbol is
;;;   #inf, #sup          the least and the greatest
;;;   a number            (clingo's are 32-bit; here whole numbers, unbounded)
;;;   a name              `a`, or classically negated `-a`
;;;   a string            "..."
;;;   a function          `f(x,y)`, or negated `-f(x,y)`; a tuple `(x,y)` is
;;;                       one of no name. `f()` with a name is the name `f`.
;;; Their order is clingo's: #inf < numbers < names < -names < strings <
;;; functions < #sup; functions by sign, then arity, then name, then
;;; arguments.
;;;
;;; State: the tables, in region @al. So the module is given by applying it,
;;; once: `(define m-sym ((load-module "symbol.fx")))`, and the others of
;;; alibi are given that one (`module-parameters`).

(module-parameters ())

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))

(define-type ints (listof int acyclic))
(define-type strings (listof string acyclic))
"What alibi does to its own state."
(define-effect al-eff (maxeff spin (read @al) (write @al) (alloc @al)))

(define tag-inf int 0)
(define tag-num int 1)
(define tag-id int 2)
(define tag-nid int 3)
(define tag-str int 4)
(define tag-fun int 5)
(define tag-sup int 7)

;; Each symbol's tag; its number (a number's value; a function's sign, 1 if negated); its name (a name's, a
;; string's text, a function's name); a function's arguments; and how it is written, which is also what it is
;; found by (no two symbols are written alike).
(hide (define count (ref int @al) (new 0)))
(hide (define tags (ref (arrayof int @al) @al) (new (the (arrayof int @al) (make-array 1024 0)))))
(hide (define nums (ref (arrayof int @al) @al) (new (the (arrayof int @al) (make-array 1024 0)))))
(hide (define names (ref (arrayof string @al) @al) (new (the (arrayof string @al) (make-array 1024 "")))))
(hide (define argss (ref (arrayof ints @al) @al) (new (the (arrayof ints @al) (make-array 1024 (the ints nil))))))
(hide (define texts (ref (arrayof string @al) @al) (new (the (arrayof string @al) (make-array 1024 "")))))
(hide (define n-buckets int 16384))
(hide (define buckets (ref (arrayof ints @al) @al) (new (the (arrayof ints @al) (make-array 16384 (the ints nil))))))

(hide (define* widen-ints (subr al-eff ((arrayof int @al) int) (arrayof int @al))
  (lambda (a m)
    (let ((b (the (arrayof int @al) (make-array m 0))))
      (loop go al-eff ((i int 0)) (arrayof int @al)
        (if (>= i (array-length a)) b (begin (array-set! b i (array-ref a i)) (go (+ i 1)))))))))
(hide (define* widen-strings (subr al-eff ((arrayof string @al) int) (arrayof string @al))
  (lambda (a m)
    (let ((b (the (arrayof string @al) (make-array m ""))))
      (loop go al-eff ((i int 0)) (arrayof string @al)
        (if (>= i (array-length a)) b (begin (array-set! b i (array-ref a i)) (go (+ i 1)))))))))
(hide (define* widen-lists (subr al-eff ((arrayof ints @al) int) (arrayof ints @al))
  (lambda (a m)
    (let ((b (the (arrayof ints @al) (make-array m (the ints nil)))))
      (loop go al-eff ((i int 0)) (arrayof ints @al)
        (if (>= i (array-length a)) b (begin (array-set! b i (array-ref a i)) (go (+ i 1)))))))))

"How many symbols there are (they are 0 to that less one)."
(define* sym-count (subr (read @al) () int) (lambda () (get count)))
(define* sym-tag (subr (read @al) (int) int) (lambda (s) (array-ref (get tags) s)))
"A number's value."
(define* sym-num-value (subr (read @al) (int) int) (lambda (s) (array-ref (get nums) s)))
"A name's name, a string's text, a function's name (a tuple's: \"\")."
(define* sym-name (subr (read @al) (int) string) (lambda (s) (array-ref (get names) s)))
"Whether a name or a function is classically negated."
(define* sym-neg? (subr (read @al) (int) bool)
  (lambda (s) (or (= (array-ref (get tags) s) tag-nid) (and (= (array-ref (get tags) s) tag-fun) (= (array-ref (get nums) s) 1)))))
"A function's arguments (a name's: none)."
(define* sym-args (subr (read @al) (int) ints) (lambda (s) (array-ref (get argss) s)))
"How a symbol is written."
(define* sym-text (subr (read @al) (int) string) (lambda (s) (array-ref (get texts) s)))
(define* sym-num? (subr (read @al) (int) bool) (lambda (s) (= (array-ref (get tags) s) tag-num)))
"Whether a symbol can be an atom: a name or a function with a name."
(define* sym-atom? (subr (read @al) (int) bool)
  (lambda (s)
    (let ((t (array-ref (get tags) s)))
      (or (= t tag-id) (= t tag-nid) (and (= t tag-fun) (not (string=? (array-ref (get names) s) "")))))))

;; The symbol of this tag, number, name and arguments, written `text`: found, or made.
(hide (define* intern (subr al-eff (int int string ints string) int)
  (lambda (tag num name args text)
    (let* ((h (remainder (let ((v (string-hash text))) (if (< v 0) (- 0 v) v)) n-buckets))
           (found (loop go (read @al) ((l ints (array-ref (get buckets) h))) int
                    (cond ((null? l) -1)
                          ((and (= (array-ref (get tags) (car l)) tag) (string=? (array-ref (get texts) (car l)) text)) (car l))
                          (else (go (cdr l)))))))
      (if (>= found 0) found
          (let ((id (get count)))
            (begin
              (if (>= id (array-length (get tags)))
                  (let ((m (* 2 (array-length (get tags)))))
                    (begin (set tags (widen-ints (get tags) m)) (set nums (widen-ints (get nums) m))
                           (set names (widen-strings (get names) m)) (set texts (widen-strings (get texts) m))
                           (set argss (widen-lists (get argss) m))))
                  #u)
              (array-set! (get tags) id tag) (array-set! (get nums) id num) (array-set! (get names) id name)
              (array-set! (get argss) id args) (array-set! (get texts) id text)
              (array-set! (get buckets) h (cons id (array-ref (get buckets) h)))
              (set count (+ id 1))
              id)))))))

(define* sym-inf (subr al-eff () int) (lambda () (intern tag-inf 0 "" nil "#inf")))
(define* sym-sup (subr al-eff () int) (lambda () (intern tag-sup 0 "" nil "#sup")))
;; The symbols of the numbers -1024 to 7167, once made: found without writing the number out (arithmetic
;; in a grounder makes the same small numbers a great many times). -1: not made yet.
(hide (define small-nums (ref (arrayof int @al) @al) (new (the (arrayof int @al) (make-array 8192 -1)))))
(define* sym-num (subr al-eff (int) int)
  (lambda (n)
    (if (and (>= n -1024) (< n 7168))
        (let ((s (array-ref (get small-nums) (+ n 1024))))
          (if (>= s 0) s
              (let ((made (intern tag-num n "" nil (int->string n)))) (begin (array-set! (get small-nums) (+ n 1024) made) made))))
        (intern tag-num n "" nil (int->string n)))))
"A name, classically negated or not."
(define* sym-id (subr al-eff (string bool) int)
  (lambda (name neg) (intern (if neg tag-nid tag-id) 0 name nil (if neg (string-append "(- #:" name ")") (string-append "#:" name)))))
"A string: written in quotes, with `\"`, `\\` and a newline escaped."
(define* sym-str (subr al-eff (string) int)
  (lambda (s)
    (intern tag-str 0 s nil
            (string-append
             "\""
             (apply string-append
                    (loop go spin ((i int (- (string-length s) 1)) (acc strings nil)) strings
                      (if (< i 0) acc
                          (let ((c (string-ref s i)))
                            (go (- i 1)
                                (cons (cond ((char=? c #\") "\\\"") ((char=? c #\\) "\\\\") ((char=? c #\newline) "\\n") (else (substring s i (+ i 1))))
                                      acc))))))
             "\""))))
"A function `(name arg ...)`, negated or not. With no arguments and a name
it is the name; with no name it is a tuple, `[arg ...]`."
;; Functions are found by what they are made of (the name, the arguments' numbers), in a table of their
;; own: a grounder makes the same function a great many times, and its text need be written only when it
;; is new. `fun-buckets`: the functions whose parts hash alike; `fun-count`: how many there are.
(hide (define fun-buckets (ref (arrayof ints @al) @al) (new (the (arrayof ints @al) (make-array 16384 (the ints nil))))))
(hide (define fun-count (ref int @al) (new 0)))
(hide (define* fun-hash (subr (maxeff spin (read @al)) (string ints bool) int)
  (lambda (name args neg)
    (loop go (maxeff spin (read @al)) ((l ints args) (h int (remainder (+ (let ((v (string-hash name))) (if (< v 0) (- 0 v) v)) (if neg 1 0)) 1000003))) int
      (if (null? l) h (go (cdr l) (remainder (+ (* h 31) (+ (car l) 1)) 1000003)))))))
(define* sym-fun (subr al-eff (string ints bool) int)
  (lambda (name args neg)
    (if (and (null? args) (not (string=? name ""))) (sym-id name neg)
        (let* ((h (fun-hash name args neg))
               (b (get fun-buckets))
               (num (if neg 1 0))
               (found (loop go (maxeff spin (read @al)) ((l ints (array-ref b (remainder h (array-length b))))) int
                        (cond ((null? l) -1)
                              ((and (= (array-ref (get nums) (car l)) num)
                                    (loop same (maxeff spin (read @al)) ((x ints (array-ref (get argss) (car l))) (y ints args)) bool
                                      (cond ((null? x) (null? y)) ((null? y) #f) ((= (car x) (car y)) (same (cdr x) (cdr y))) (else #f)))
                                    (string=? (array-ref (get names) (car l)) name))
                               (car l))
                              (else (go (cdr l)))))))
          (if (>= found 0) found
              (let ((id (intern tag-fun num name args
                                (string-append
                                 (if neg "(- " "") (if (string=? name "") "[" (string-append "(" name))
                                 (apply string-append
                                        (loop go (read @al) ((l ints args) (first bool (string=? name ""))) strings
                                          (if (null? l) nil
                                              (cons (string-append (if first "" " ") (array-ref (get texts) (car l))) (go (cdr l) #f)))))
                                 (if (string=? name "") "]" ")") (if neg ")" "")))))
                (begin
                  (set fun-count (+ (get fun-count) 1))
                  (if (> (get fun-count) (* 2 (array-length b)))
                      ;; (two to a list or so: the table made again, larger, of every function there is)
                      (let ((nb (the (arrayof ints @al) (make-array (* 4 (array-length b)) (the ints nil)))))
                        (begin
                          (loop each al-eff ((i int 0)) unit
                            (if (>= i (get count)) #u
                                (begin
                                  (if (= (array-ref (get tags) i) tag-fun)
                                      (let ((k (remainder (fun-hash (array-ref (get names) i) (array-ref (get argss) i) (= (array-ref (get nums) i) 1)) (array-length nb))))
                                        (array-set! nb k (cons i (array-ref nb k))))
                                      #u)
                                  (each (+ i 1)))))
                          (set fun-buckets nb)))
                      (array-set! b (remainder h (array-length b)) (cons id (array-ref b (remainder h (array-length b))))))
                  id)))))))
(define* sym-tuple (subr al-eff (ints) int) (lambda (args) (sym-fun "" args #f)))

"How a symbol is written where it is an atom: a name `a` is `(a)`, the
atom of no arguments (and `(- (a))`); the others as `sym-text`."
(define* sym-atom-text (subr (read @al) (int) string)
  (lambda (s)
    (let ((t (array-ref (get tags) s)))
      (cond ((= t tag-id) (string-append "(" (array-ref (get names) s) ")"))
            ((= t tag-nid) (string-append "(- (" (array-ref (get names) s) "))"))
            (else (array-ref (get texts) s))))))

"How clingo (and ratso) write a symbol: `f(x,y)`, a tuple `(x,y)` (of one:
`(x,)`), `-a`."
(define* sym-clingo (subr (maxeff spin (read @al)) (int) string)
  (lambda (s)
    (let ((t (array-ref (get tags) s)))
      (cond ((= t tag-nid) (string-append "-" (array-ref (get names) s)))
            ((= t tag-fun)
             (let ((name (array-ref (get names) s)) (args (array-ref (get argss) s)))
               (string-append
                (if (= (array-ref (get nums) s) 1) "-" "") name "("
                (apply string-append
                       (loop go (maxeff spin (read @al)) ((l ints args) (first bool #t)) strings
                         (if (null? l) nil (cons (string-append (if first "" ",") (sym-clingo (car l))) (go (cdr l) #f)))))
                (if (and (string=? name "") (pair? args) (null? (cdr args))) "," "")
                ")")))
            ((= t tag-id) (array-ref (get names) s))
            (else (array-ref (get texts) s))))))

"A symbol with its sign flipped: a number negated, a name or function
classically negated or not; -1 for one that has no sign."
(define* sym-flip (subr al-eff (int) int)
  (lambda (s)
    (let ((t (sym-tag s)))
      (cond ((= t tag-num) (sym-num (- 0 (sym-num-value s))))
            ((= t tag-id) (sym-id (sym-name s) #t))
            ((= t tag-nid) (sym-id (sym-name s) #f))
            ((= t tag-fun) (sym-fun (sym-name s) (sym-args s) (not (sym-neg? s))))
            (else -1)))))

(hide (define* string-compare (subr pure (string string) int)
  (lambda (a b) (cond ((string=? a b) 0) ((string<? a b) -1) (else 1)))))

"Clingo's order of two symbols: -1, 0 or 1."
(define* sym-compare (subr (maxeff spin (read @al)) (int int) int)
  (lambda (a b)
    (if (= a b) 0
        (let ((ta (sym-tag a)) (tb (sym-tag b)))
          (cond ((< ta tb) -1)
                ((> ta tb) 1)
                ((= ta tag-num) (let ((x (sym-num-value a)) (y (sym-num-value b))) (cond ((< x y) -1) ((> x y) 1) (else 0))))
                ((or (= ta tag-id) (= ta tag-nid) (= ta tag-str)) (string-compare (sym-name a) (sym-name b)))
                ((= ta tag-fun)
                 ;; By sign, then arity, then name; then the arguments, one by one (the shorter first if all agree).
                 (let ((sa (sym-num-value a)) (sb (sym-num-value b))
                       (na (length (sym-args a))) (nb (length (sym-args b))))
                   (cond ((< sa sb) -1) ((> sa sb) 1)
                         ((< na nb) -1) ((> na nb) 1)
                         (else
                          (let ((c (string-compare (sym-name a) (sym-name b))))
                            (if (not (= c 0)) c
                                (loop go (maxeff spin (read @al)) ((x ints (sym-args a)) (y ints (sym-args b))) int
                                  (cond ((null? x) (if (null? y) 0 -1))
                                        ((null? y) 1)
                                        (else (let ((c (sym-compare (car x) (car y)))) (if (= c 0) (go (cdr x) (cdr y)) c)))))))))))
                (else 0))))))
(define* sym<? (subr (maxeff spin (read @al)) (int int) bool) (lambda (a b) (< (sym-compare a b) 0)))
