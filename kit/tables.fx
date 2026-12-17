;;; tables.fx: kit's hash table, `htable` (`table` is Fixpt's own, fx26:table.fx:
;;; a pure hash and equality, buckets of lists), its hash and equality given -- for keys
;;; that Fixpt's `mapping` is slower at (a list of ints: 0.43 s against
;;; 0.27 s here, docs/kit.md) or cannot describe.
;;;
;;; `(make-htable hash same k0 v0)`: `hash` gives any int for a key, `same`
;;; says whether two keys are one; both of an effect `e`, which every
;;; operation that calls them has too. `k0` and `v0` are a key and a value
;;; to fill the places not yet used (FX-26's arrays are made of an
;;; element); neither is ever given back. The table is at a region `r`
;;; the caller chooses.
;;;
;;; Laid out as casing's and combo's own tables were: entries dense in
;;; arrays, in the order made (keys, values, kept hashes), chained from
;;; buckets by number, entry 0 the end of a chain; twice the room when
;;; full. Every operation says `spin`: a chain's end is not known to a type.
;;; No delete yet.
;;;
;;; A module file of no state: (define tables (load-module "kit/tables.fx")),
;;; (import tables make-htable htable-ref htable-set! (type htable)).

(define-type (htable (k type) (v type) (e effect) (r region))
  (productof (#:hash (subr e (k) int)) (#:same (subr e (k k) bool))
             (#:keys (ref (arrayof k r) r)) (#:vals (ref (arrayof v r) r))
             (#:hashes (ref (arrayof int r) r)) (#:chain (ref (arrayof int r) r))
             (#:buckets (ref (arrayof int r) r)) (#:count (ref int r))))

(define* make-htable
  (poly ((k type) (v type) (e effect) (r region))
    (subr (alloc r) ((subr e (k) int) (subr e (k k) bool) k v) (htable k v e r)))
  (lambda (hash same k0 v0)
      (product (#:hash hash) (#:same same)
               (#:keys (new (the (arrayof k r) (make-array 16 k0))))
               (#:vals (new (the (arrayof v r) (make-array 16 v0))))
               (#:hashes (new (the (arrayof int r) (make-array 16 0))))
               (#:chain (new (the (arrayof int r) (make-array 16 0))))
               (#:buckets (new (the (arrayof int r) (make-array 16 0))))
               (#:count (new 1)))))

(hide (define* widen
  (poly ((a type) (r region)) (subr (maxeff spin (read r) (write r) (alloc r)) ((arrayof a r) int) (arrayof a r)))
  (lambda (v n)
      (let ((w (the (arrayof a r) (make-array n (array-ref v 0)))))
        (letrec ((go (subr (maxeff spin (read r) (write r)) (int) (arrayof a r))
                   (lambda (i) (if (>= i (array-length v)) w (begin (array-set! w i (array-ref v i)) (go (+ i 1)))))))
          (go 0))))))

(hide (define* find
  (poly ((k type) (v type) (e effect) (r region)) (subr (maxeff e spin (read r)) ((htable k v e r) k int) int))
  (lambda (t key h)
      (let ((same (extract t #:same)) (hs (get (extract t #:hashes))) (ks (get (extract t #:keys)))
            (ch (get (extract t #:chain))) (b (get (extract t #:buckets))))
        (letrec ((look (subr (maxeff e spin (read r)) (int) int)
                   (lambda (n) (cond ((= n 0) 0)
                                     ((and (= (array-ref hs n) h) (same (array-ref ks n) key)) n)
                                     (else (look (array-ref ch n)))))))
          (look (array-ref b (modulo h (array-length b)))))))))

"The value of `key` in `t`, or `default`."
(define* htable-ref
  (poly ((k type) (v type) (e effect) (r region)) (subr (maxeff e spin (read r)) ((htable k v e r) k v) v))
  (lambda (t key default)
      (let ((n (find t key ((extract t #:hash) key))))
        (if (= n 0) default (array-ref (get (extract t #:vals)) n)))))

(hide (define* grow!
  (poly ((k type) (v type) (e effect) (r region)) (subr (maxeff spin (read r) (write r) (alloc r)) ((htable k v e r)) unit))
  (lambda (t)
      (let* ((m (* 2 (array-length (get (extract t #:hashes))))) (top (get (extract t #:count))))
        (begin
          (set (extract t #:keys) (widen (get (extract t #:keys)) m))
          (set (extract t #:vals) (widen (get (extract t #:vals)) m))
          (set (extract t #:hashes) (widen (get (extract t #:hashes)) m))
          (set (extract t #:chain) (widen (get (extract t #:chain)) m))
          (let ((b (the (arrayof int r) (make-array m 0))) (ch (get (extract t #:chain))) (hs (get (extract t #:hashes))))
            (letrec ((go (subr (maxeff spin (read r) (write r)) (int) unit)
                       (lambda (i) (if (>= i top) #u
                                       (let ((j (modulo (array-ref hs i) m)))
                                         (begin (array-set! ch i (array-ref b j)) (array-set! b j i) (go (+ i 1))))))))
              (begin (go 1) (set (extract t #:buckets) b)))))))))

"`key` has `val` in `t` from now on."
(define* htable-set!
  (poly ((k type) (v type) (e effect) (r region)) (subr (maxeff e spin (read r) (write r) (alloc r)) ((htable k v e r) k v) unit))
  (lambda (t key val)
      (let* ((h ((extract t #:hash) key)) (n (find t key h)))
        (if (> n 0) (array-set! (get (extract t #:vals)) n val)
            (let ((n (get (extract t #:count))))
              (begin
                (if (< n (array-length (get (extract t #:hashes)))) #u (grow! t))
                (set (extract t #:count) (+ n 1))
                (array-set! (get (extract t #:keys)) n key) (array-set! (get (extract t #:vals)) n val)
                (array-set! (get (extract t #:hashes)) n h)
                (let* ((b (get (extract t #:buckets))) (i (modulo h (array-length b))))
                  (begin (array-set! (get (extract t #:chain)) n (array-ref b i)) (array-set! b i n)))))))))

"How many keys `t` has."
(define* htable-count
  (poly ((k type) (v type) (e effect) (r region)) (subr (read r) ((htable k v e r)) int))
  (lambda (t) (- (get (extract t #:count)) 1)))

"Whether `t` has `key`."
(define* htable-has?
  (poly ((k type) (v type) (e effect) (r region)) (subr (maxeff e spin (read r)) ((htable k v e r) k) bool))
  (lambda (t key) (> (find t key ((extract t #:hash) key)) 0)))

"`(f key value acc)` over `t`'s entries in the order they were made,
from `acc`."
(define* htable-fold
  (poly ((k type) (v type) (e effect) (r region) (a type) (g effect))
    (subr (maxeff g spin (read r)) ((subr g (k v a) a) a (htable k v e r)) a))
  (lambda (f acc t)
      (let ((top (get (extract t #:count))))
        (letrec ((go (subr (maxeff g spin (read r)) (int a) a)
                   (lambda (i acc)
                     (if (>= i top) acc
                         (go (+ i 1) (f (array-ref (get (extract t #:keys)) i) (array-ref (get (extract t #:vals)) i) acc))))))
          (go 1 acc)))))

"`t` with no keys; its room kept."
(define* htable-clear!
  (poly ((k type) (v type) (e effect) (r region)) (subr (maxeff spin (read r) (write r)) ((htable k v e r)) unit))
  (lambda (t)
      (let ((b (get (extract t #:buckets))))
        (letrec ((go (subr (maxeff spin (write r)) (int) unit)
                   (lambda (i) (if (>= i (array-length b)) #u (begin (array-set! b i 0) (go (+ i 1)))))))
          (begin (go 0) (set (extract t #:count) 1))))))

"A hash `h` carried on by an int `x`: 48 bits, never negative."
(define* hash-mix (subr pure (int int) int)
  (lambda (h x) (bitwise-and (+ (* h 31) x) 281474976710655)))

(hide (define* ints-hash-from
  (poly ((p place)) (subr (read (acyclic p)) (int (listof int (acyclic p))) int))
  (lambda (h l) (if (null? l) h (ints-hash-from (hash-mix h (+ (car l) 1099511627776)) (cdr l))))))

"A hash of a list of ints (`=` of each is its equality: lists' `list=?`)."
(define* ints-hash
  (poly ((p place)) (subr (read (acyclic p)) ((listof int (acyclic p))) int))
  (lambda (l) (ints-hash-from 7 l)))
