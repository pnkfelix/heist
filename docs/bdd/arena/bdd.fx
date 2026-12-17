;;; kit/bdd.fx as of 2026-12-03 with its arrays in an arena (a copy made by replacing `make-array` and `new`; docs/bdd.md).
;;; bdd.fx: kit's binary decision diagrams (docs/bdd.md).
;;;
;;; A `bdds` holds the nodes of every diagram made in it; a `bdd` is an
;;; edge to one, an int: twice the node's number, plus 1 if the edge
;;; negates (complement edges: `bdd-not` is one `xor`, and a function and
;;; its negation share their nodes). Node 0 is the leaf: `bdd-true` is 0,
;;; `bdd-false` is 1. Variables are ints from 0, tested in their order. A
;;; node's `then` edge never negates, so each function has one edge: two
;;; diagrams are the same function when they are `=`.
;;;
;;; Nodes are dense in three arrays, in the order made, found again by an
;;; open table of their numbers; a cache of results, lossy, one entry a
;;; slot, an eighth of the nodes' room. All double when the nodes are full. Nothing is collected: the
;;; nodes are the region's, and go when it does.
;;;
;;; A node's place in the table is by its greater child: nodes are made
;;; next to their children's, which were touched a moment before. With a
;;; scattering hash the table is a miss of the cache a node (measured:
;;; docs/bdd.md).
;;;
;;; A module file of no state: (define bdd (load-module "kit/bdd.fx")),
;;; (import bdd make-bdds bdd-var bdd-and … (type bdds) (type bdd)).

(define-type bdd int)
(define-type (bdds (r place))
  (productof (#:place (place r)) (#:vars (ref (arrayof int r) r)) (#:los (ref (arrayof int r) r)) (#:his (ref (arrayof int r) r))
             (#:uniq (ref (arrayof int r) r)) (#:count (ref int r))
             (#:cache (ref (arrayof int r) r))))

"The leaf's variable: after every variable."
(define no-var int 1073741823)
(define bdd-true bdd 0)
(define bdd-false bdd 1)

"A store of diagrams, at the region the caller chooses, with room for
`room` nodes to begin with (a power of two; it doubles as needed)."
"The cache's words for a room of nodes: four an entry (a, b, c and the
result, side by side), an entry for every `cache-share` nodes of room,
1024 entries at least. A cache as large as the room was twice as slow as
this (docs/bdd.md): what it saves in work it loses in memory."
(define cache-share int 32)
(hide (define* cache-words (subr pure (int) int)
  (lambda (room) (if (< (quotient room cache-share) 1024) 4096 (* 4 (quotient room cache-share))))))

(define* make-bdds-of
  (poly ((r place)) (subr (alloc r) ((place r) int) (bdds r)))
  (lambda (pl room)
    ;; node 0, the leaf, is after every variable (the rest are filled as made)
    (let ((vs (the (arrayof int r) (rmake-array pl room no-var))))
      (product (#:place pl) (#:vars (rnew pl vs)) (#:los (rnew pl (the (arrayof int r) (rmake-array pl room 0))))
               (#:his (rnew pl (the (arrayof int r) (rmake-array pl room 0))))
               (#:uniq (rnew pl (the (arrayof int r) (rmake-array pl (* 2 room) 0)))) (#:count (rnew pl 1))
               (#:cache (rnew pl (the (arrayof int r) (rmake-array pl (cache-words room) -1))))))))

(hide (define* widen
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((place r) (arrayof int r) int) (arrayof int r)))
  (lambda (pl v n)
    (let ((w (the (arrayof int r) (rmake-array pl n 0))))
      (letrec ((go (subr (maxeff spin (read r) (write r)) (int) (arrayof int r))
                 (lambda (i) (if (>= i (array-length v)) w (begin (array-set! w i (array-ref v i)) (go (+ i 1)))))))
        (go 0))))))

(hide (define* slot
  (subr pure (int int int int) int)
  (lambda (v lo hi mask)
    (bitwise-and (if (> lo hi) (+ (* 4 lo) (+ (* 2 (bitwise-and hi 3)) (bitwise-and v 1)))
                     (+ (* 4 hi) (+ (* 2 (bitwise-and lo 3)) (bitwise-and v 1))))
                 mask))))

"Where to look after eight slots from `slot`'s were all taken by other
nodes: anywhere. (Many nodes of one greater child would else make one
long run.)"
(hide (define* far-slot
  (subr pure (int int int int) int)
  (lambda (v lo hi mask) (bitwise-and (+ (* lo 12582917) (+ (* hi 4256249) (* v 741457))) mask))))

"Twice the room: the nodes kept, the table of them made again, the cache
emptied."
(hide (define* grow!
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r)) unit))
  (lambda (m)
    (let* ((room (* 2 (array-length (get (extract m #:vars))))) (top (get (extract m #:count)))
           (u (the (arrayof int r) (rmake-array (extract m #:place) (* 2 room) 0))) (mask (- (* 2 room) 1)))
      (begin
        (set (extract m #:vars) (widen (extract m #:place) (get (extract m #:vars)) room))
        (set (extract m #:los) (widen (extract m #:place) (get (extract m #:los)) room))
        (set (extract m #:his) (widen (extract m #:place) (get (extract m #:his)) room))
        (if (> (cache-words room) (array-length (get (extract m #:cache))))
            (set (extract m #:cache) (the (arrayof int r) (rmake-array (extract m #:place) (cache-words room) -1)))
            #u)
        (let ((vs (get (extract m #:vars))) (ls (get (extract m #:los))) (hs (get (extract m #:his))))
          (letrec ((put (subr (maxeff spin (read r) (write r)) (int int int) unit)   ; as `find` looks
                     (lambda (i n tried)
                       (cond ((= (array-ref u i) 0) (array-set! u i n))
                             ((= tried 8) (put (far-slot (array-ref vs n) (array-ref ls n) (array-ref hs n) mask) n 9))
                             (else (put (bitwise-and (+ i 1) mask) n (+ tried 1))))))
                   (go (subr (maxeff spin (read r) (write r)) (int) unit)
                     (lambda (n) (if (>= n top) #u
                                     (begin (put (slot (array-ref vs n) (array-ref ls n) (array-ref hs n) mask) n 1)
                                            (go (+ n 1)))))))
            (begin (go 1) (set (extract m #:uniq) u)))))))))

"The node (v, lo, hi), `hi` not negating: found from slot `i` on, the
`tried`th looked at, or made."
(hide (define* find
  (poly ((r place)) (subr (maxeff spin (read r) (write r)) ((bdds r) int int int int int) int))
  (lambda (m v lo hi i tried)
    (let* ((u (get (extract m #:uniq))) (n (array-ref u i)))
      (cond ((= n 0)
             (let ((n (get (extract m #:count))))
               (begin (set (extract m #:count) (+ n 1))
                      (array-set! (get (extract m #:vars)) n v) (array-set! (get (extract m #:los)) n lo)
                      (array-set! (get (extract m #:his)) n hi) (array-set! u i n) (* 2 n))))
            ((and (= (array-ref (get (extract m #:los)) n) lo) (= (array-ref (get (extract m #:his)) n) hi)
                  (= (array-ref (get (extract m #:vars)) n) v))
             (* 2 n))
            ((= tried 8) (find m v lo hi (far-slot v lo hi (- (array-length u) 1)) 9))
            (else (find m v lo hi (bitwise-and (+ i 1) (- (array-length u) 1)) (+ tried 1))))))))

"The diagram that is `hi` where variable `v` is true and `lo` where not;
both of variables after `v`."
(hide (define* mk
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) int bdd bdd) bdd))
  (lambda (m v lo hi)
    (if (= lo hi) lo
        (begin
          (if (< (get (extract m #:count)) (array-length (get (extract m #:vars)))) #u (grow! m))
          (let ((mask (- (array-length (get (extract m #:uniq))) 1)))
            (if (= (bitwise-and hi 1) 1)
                (+ 1 (find m v (bitwise-xor lo 1) (- hi 1) (slot v (bitwise-xor lo 1) (- hi 1) mask) 1))
                (find m v lo hi (slot v lo hi mask) 1))))))))

;;; The cache: (a, b, c) to a result; c says the operation.
"(a, b, c) has result `x`; `x` again. Its slot is found now, not when it
was looked for: the cache may have been made again since."
(hide (define* cache!
  (poly ((r place)) (subr (maxeff (read r) (write r)) ((bdds r) int int int bdd) bdd))
  (lambda (m a b c x)
    (let* ((k (get (extract m #:cache)))
           (i (bitwise-and (* 4 (+ (* a 12582917) (+ (* b 4256249) c))) (- (array-length k) 1))))
      (begin (array-set! k i a) (array-set! k (+ i 1) b) (array-set! k (+ i 2) c) (array-set! k (+ i 3) x) x)))))

;;; In this file's own loops a node's fields and the cache are read in
;;; line: as calls of small procedures they were most of the time
;;; (docs/bdd.md).
"`(memo% m a b c body)`: what the cache has for (a, b, c), or `body`,
kept."
(define-syntax memo%
  (macro (_ m @ expr a @ expr b @ expr c @ expr body @ expr) expr)
  (syntax-rules
    ((_ m0 a0 b0 c0 body)
     (let* ((mm m0) (a a0) (b b0) (c c0) (k (get (extract mm #:cache)))
            (i (bitwise-and (* 4 (+ (* a 12582917) (+ (* b 4256249) c))) (- (array-length k) 1))))
       (if (and (= (array-ref k i) a) (= (array-ref k (+ i 1)) b) (= (array-ref k (+ i 2)) c))
           (array-ref k (+ i 3))
           (cache! mm a b c body))))))
(define-syntax top%
  (macro (_ m @ expr f @ expr) expr)
  (syntax-rules ((_ m f) (array-ref (get (extract m #:vars)) (arithmetic-shift f -1)))))
(define-syntax low%
  (macro (_ m @ expr f @ expr) expr)
  (syntax-rules ((_ m f0) (let ((f f0)) (bitwise-xor (array-ref (get (extract m #:los)) (arithmetic-shift f -1)) (bitwise-and f 1))))))
(define-syntax high%
  (macro (_ m @ expr f @ expr) expr)
  (syntax-rules ((_ m f0) (let ((f f0)) (bitwise-xor (array-ref (get (extract m #:his)) (arithmetic-shift f -1)) (bitwise-and f 1))))))

"The variable `f` tests first; past every variable, for a leaf."
(define* bdd-top
  (poly ((r place)) (subr (read r) ((bdds r) bdd) int))
  (lambda (m f) (array-ref (get (extract m #:vars)) (arithmetic-shift f -1))))
"`f` where its first variable is false, and where it is true."
(define* bdd-low
  (poly ((r place)) (subr (read r) ((bdds r) bdd) bdd))
  (lambda (m f) (bitwise-xor (array-ref (get (extract m #:los)) (arithmetic-shift f -1)) (bitwise-and f 1))))
(define* bdd-high
  (poly ((r place)) (subr (read r) ((bdds r) bdd) bdd))
  (lambda (m f) (bitwise-xor (array-ref (get (extract m #:his)) (arithmetic-shift f -1)) (bitwise-and f 1))))

"How many nodes `m` holds, the leaf too."
(define* bdds-count
  (poly ((r place)) (subr (read r) ((bdds r)) int))
  (lambda (m) (get (extract m #:count))))

(define* bdd-not (subr pure (bdd) bdd) (lambda (f) (bitwise-xor f 1)))

"Variable `v`, and its negation."
(define* bdd-var
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) int) bdd))
  (lambda (m v) (mk m v 1 0)))
(define* bdd-nvar
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) int) bdd))
  (lambda (m v) (mk m v 0 1)))

"`f` and `g`."
(define* bdd-and
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f g)
    (cond ((= f g) f)
          ((= f 1) 1) ((= g 1) 1)
          ((= f 0) g) ((= g 0) f)
          ((= (bitwise-xor f g) 1) 1)
          ((> f g) (bdd-and m g f))
          (else
           (memo% m f g 0
             (let* ((fv (top% m f)) (gv (top% m g)) (v (if (< fv gv) fv gv))
                    (f0 (if (= fv v) (low% m f) f)) (f1 (if (= fv v) (high% m f) f))
                    (g0 (if (= gv v) (low% m g) g)) (g1 (if (= gv v) (high% m g) g))
                    (r0 (bdd-and m f0 g0)) (r1 (bdd-and m f1 g1)))
               (mk m v r0 r1)))))))

"`f` or `g`; `f` implies `g`; if `f` then `g` else `h`."
(define* bdd-or
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f g) (bitwise-xor 1 (bdd-and m (bitwise-xor f 1) (bitwise-xor g 1)))))
(define* bdd-implies
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f g) (bitwise-xor 1 (bdd-and m f (bitwise-xor g 1)))))
(define* bdd-ite
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd bdd) bdd))
  (lambda (m f g h) (bdd-and m (bdd-implies m f g) (bdd-or m f h))))

"`f` or `g`, not both. (`bdd-iff` is its negation.)"
(define* bdd-xor
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f0 g0)
    ;; the negations out: (not f) xor g = not (f xor g)
    (let* ((c (bitwise-xor (bitwise-and f0 1) (bitwise-and g0 1)))
           (f (- f0 (bitwise-and f0 1))) (g (- g0 (bitwise-and g0 1))))
      (cond ((= f g) (bitwise-xor 1 c))
            ((= f 0) (bitwise-xor (bitwise-xor g 1) c))
            ((= g 0) (bitwise-xor (bitwise-xor f 1) c))
            ((> f g) (bdd-xor m g0 f0))
            (else
             (bitwise-xor c
               (memo% m f g 1
                 (let* ((fv (top% m f)) (gv (top% m g)) (v (if (< fv gv) fv gv))
                        (fl (if (= fv v) (low% m f) f)) (fh (if (= fv v) (high% m f) f))
                        (gl (if (= gv v) (low% m g) g)) (gh (if (= gv v) (high% m g) g))
                        (r0 (bdd-xor m fl gl)) (r1 (bdd-xor m fh gh)))
                   (mk m v r0 r1)))))))))
(define* bdd-iff
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f g) (bitwise-xor 1 (bdd-xor m f g))))

"The variables `vs` (in any order) as a set: their conjunction."
(define* bdd-cube
  (poly ((r place) (p place)) (subr (maxeff spin (read r) (write r) (alloc r) (read (acyclic p))) ((bdds r) (listof int (acyclic p))) bdd))
  (lambda (m vs) (if (null? vs) 0 (bdd-and m (bdd-var m (car vs)) (bdd-cube m (cdr vs))))))

"`f` for some values of the variables in `cube` (a `bdd-cube`)."
(define* bdd-exists
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f cube)
    (cond ((< f 2) f)
          ((= cube 0) f)
          ((< (top% m cube) (top% m f)) (bdd-exists m f (high% m cube)))
          (else
           (memo% m f cube 2
             (let* ((v (top% m f)) (f0 (low% m f)) (f1 (high% m f)))
               (if (= (top% m cube) v)
                   (let* ((rest (high% m cube)) (r0 (bdd-exists m f0 rest)))
                     (if (= r0 0) 0 (bdd-or m r0 (bdd-exists m f1 rest))))
                   (let* ((r0 (bdd-exists m f0 cube)) (r1 (bdd-exists m f1 cube)))
                     (mk m v r0 r1)))))))))

"`f` for every value of the variables in `cube`."
(define* bdd-forall
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd) bdd))
  (lambda (m f cube) (bitwise-xor 1 (bdd-exists m (bitwise-xor f 1) cube))))

"(`f` and `g`) for some values of the variables in `cube`, the
conjunction never made whole: a relation's image."
(define* bdd-and-exists
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd bdd bdd) bdd))
  (lambda (m f g cube)
    (cond ((= f 1) 1) ((= g 1) 1)
          ((= (bitwise-xor f g) 1) 1)
          ((= f 0) (bdd-exists m g cube))
          ((= g 0) (bdd-exists m f cube))
          ((= f g) (bdd-exists m f cube))
          ((= cube 0) (bdd-and m f g))
          ((> f g) (bdd-and-exists m g f cube))
          (else
           (let* ((fv (top% m f)) (gv (top% m g)) (v (if (< fv gv) fv gv)))
             (if (< (top% m cube) v) (bdd-and-exists m f g (high% m cube))
                 (memo% m f g (+ (* 8 cube) 3)
                   (let ((f0 (if (= fv v) (low% m f) f)) (f1 (if (= fv v) (high% m f) f))
                         (g0 (if (= gv v) (low% m g) g)) (g1 (if (= gv v) (high% m g) g)))
                     (if (= (top% m cube) v)
                         (let* ((rest (high% m cube)) (r0 (bdd-and-exists m f0 g0 rest)))
                           (if (= r0 0) 0 (bdd-or m r0 (bdd-and-exists m f1 g1 rest))))
                         (let* ((r0 (bdd-and-exists m f0 g0 cube)) (r1 (bdd-and-exists m f1 g1 cube)))
                           (mk m v r0 r1)))))))))))

"`f` with each variable v become v + `d` (a state's variables to the
next state's, or back)."
(define* bdd-shift
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd int) bdd))
  (lambda (m f0 d)
    (if (< f0 2) f0
        (let* ((c (bitwise-and f0 1)) (f (- f0 c)))
          (bitwise-xor c
            (memo% m f (+ d 1048576) 4
              (let* ((v (top% m f)) (r0 (bdd-shift m (low% m f) d)) (r1 (bdd-shift m (high% m f) d)))
                (mk m (+ v d) r0 r1))))))))

(hide (define* pow2 (subr spin (int) int) (lambda (k) (if (<= k 0) 1 (* 2 (pow2 (- k 1)))))))

"How many of the 2^n assignments of variables 0 to n-1 make `f` true:
exact."
(define* bdd-count
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd int) int))
  (lambda (m f n)
    (let ((memo (the (arrayof int r) (rmake-array (extract m #:place) (get (extract m #:count)) -1)))
          (top (lambda ((e bdd)) (let ((v (bdd-top m e))) (if (> v n) n v)))))
      ;; assignments of the variables from e's first to n-1 that make e true
      (letrec ((cnt (subr (maxeff spin (read r) (write r)) (bdd) int)
                 (lambda (e)
                   (let* ((nd (arithmetic-shift e -1)) (v (top e))
                          (c (if (= nd 0) 1
                                 (let ((known (array-ref memo nd)))
                                   (if (>= known 0) known
                                       (let* ((lo (array-ref (get (extract m #:los)) nd)) (hi (array-ref (get (extract m #:his)) nd))
                                              (s (+ (* (cnt lo) (pow2 (- (top lo) (+ v 1))))
                                                    (* (cnt hi) (pow2 (- (top hi) (+ v 1)))))))
                                         (begin (array-set! memo nd s) s)))))))
                     (if (= (bitwise-and e 1) 1) (- (pow2 (- n v)) c) c)))))
        (* (cnt f) (pow2 (top f)))))))

"How many nodes `f` has, the leaf not counted."
(define* bdd-size
  (poly ((r place)) (subr (maxeff spin (read r) (write r) (alloc r)) ((bdds r) bdd) int))
  (lambda (m f)
    (let ((seen (the (arrayof bool r) (rmake-array (extract m #:place) (get (extract m #:count)) #f))))
      (letrec ((go (subr (maxeff spin (read r) (write r)) (bdd int) int)
                 (lambda (e acc)
                   (let ((nd (arithmetic-shift e -1)))
                     (if (or (= nd 0) (array-ref seen nd)) acc
                         (begin (array-set! seen nd #t)
                                (go (array-ref (get (extract m #:his)) nd)
                                    (go (array-ref (get (extract m #:los)) nd) (+ acc 1)))))))))
        (go f 0)))))

"Whether `f` is true where variable v is `(at v)`."
(define* bdd-eval
  (poly ((r place) (e effect)) (subr (maxeff e spin (read r)) ((bdds r) bdd (subr e (int) bool)) bool))
  (lambda (m f at)
    (cond ((= f 0) #t) ((= f 1) #f)
          ((at (bdd-top m f)) (bdd-eval m (bdd-high m f) at))
          (else (bdd-eval m (bdd-low m f) at)))))
