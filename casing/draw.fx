;;; draw.fx: casing's instances drawn (`casing --draw`): after each
;;; instance or counterexample in what casing writes, a picture of it, as
;;; an SVG literal (`#Lsvg"..."`), by ring.
;;;
;;; It works from the text casing writes, not from the solver's values: an
;;; instance is lines "  name = {tuple, ...}" under a line that says what
;;; was found, and, of a trace, under a line "state N..." for each state.
;;; That text is casing's own and says all a picture needs.
;;;
;;; The picture, as Alloy's visualizer has it:
;;;   an atom              a box. Its name is `Sig$N`; a number is itself.
;;;   a signature          a group: the atoms whose names begin with it
;;;                        (numbers: the group Int).
;;;   a set of atoms that  written in each atom's box after its name: a
;;;   is no signature      signature under another, a field of one column,
;;;                        a witness (`$x`).
;;;   a pair a->b          an arrow from a to b with the relation's name.
;;;   a longer tuple       an arrow from its first to its last, the name
;;;                        and the atoms between: "name [b]".
;;; A trace is a picture for each state: what does not change, and that
;;; state's relations.
;;;
;;; A module file of no state: (define draw (load-module "casing/draw.fx")).

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop)))
(hide (define kit-strings (load-module "../kit/strings.fx"))
      (import kit-strings string-prefix? string-join))
(hide (define svg (load-module "../blueprint/svg.fx"))
      (import svg svg-literal))
(hide (define ring (load-module "../ring/ring.fx"))
      (import ring edge group graph-svg (type item items)))

(define-type strings (listof string acyclic))
"A relation as written: its name and its tuples, each its atoms."
(define-type relation (productof (#:name string) (#:tuples (listof strings acyclic))))
(define-type relations (listof relation acyclic))

;; `s` cut at each `sep`.
(hide (define cut (subr spin (string string) strings)
  (lambda (s sep)
    (loop go spin ((from int 0) (acc strings nil)) strings
      (let ((at (string-search s sep from)))
        (if (< at 0) (reverse (cons (substring s from (string-length s)) acc))
            (go (+ at (string-length sep)) (cons (substring s from at) acc))))))))

(hide (define member? (subr spin (string strings) bool)
  (lambda (s l) (loop go spin ((l strings l)) bool (cond ((null? l) #f) ((string=? (car l) s) #t) (else (go (cdr l))))))))

"The relation a line \"  name = {a, b->c}\" says: none or one."
(define line-relation (subr spin (string) relations)
  (lambda (line)
    (let ((at (string-search line " = {" 0)) (n (string-length line)))
      (if (or (< at 0) (< n 2) (not (string-prefix? "  " line)) (not (char=? (string-ref line (- n 1)) #\}))) nil
          (let ((inside (substring line (+ at 4) (- n 1))))
            (list (product (#:name (substring line 2 at))
                           (#:tuples (if (string=? inside "") nil
                                         (loop go spin ((l strings (cut inside ", ")) (acc (listof strings acyclic) nil)) (listof strings acyclic)
                                           (if (null? l) (reverse acc) (go (cdr l) (cons (cut (car l) "->") acc)))))))))))))

;; An atom's signature, by its name: what is before its `$`; a number's, Int.
(hide (define sig-of (subr pure (string) string)
  (lambda (atom)
    (let ((at (string-search atom "$" 0)))
      (if (< at 0) "Int" (substring atom 0 at))))))

"The picture of the instance `rs` says, under `title`; \"\" if it has no atom."
(define instance-svg (subr spin (string relations) string)
  (lambda (title rs)
    (let* (;; Every atom, in the order met.
           (atoms (reverse (loop go spin ((rs relations rs) (acc strings nil)) strings
                             (if (null? rs) acc
                                 (go (cdr rs)
                                     (loop each spin ((ts (listof strings acyclic) (extract (car rs) #:tuples)) (acc strings acc)) strings
                                       (if (null? ts) acc
                                           (each (cdr ts)
                                                 (loop one spin ((t strings (car ts)) (acc strings acc)) strings
                                                   (cond ((null? t) acc)
                                                         ((member? (car t) acc) (one (cdr t) acc))
                                                         (else (one (cdr t) (cons (car t) acc)))))))))))))
           ;; An atom's box: its name, and the sets it is in that are not its signature.
           (label (lambda ((atom string))
                    (let ((in (reverse (loop go spin ((rs relations rs) (acc strings nil)) strings
                                         (if (null? rs) acc
                                             (go (cdr rs)
                                                 (if (and (not (string=? (extract (car rs) #:name) (sig-of atom)))
                                                          (loop any spin ((ts (listof strings acyclic) (extract (car rs) #:tuples))) bool
                                                            (cond ((null? ts) #f)
                                                                  ((and (null? (cdr (car ts))) (string=? (car (car ts)) atom)) #t)
                                                                  (else (any (cdr ts))))))
                                                     (cons (extract (car rs) #:name) acc) acc)))))))
                      (if (null? in) atom (string-append atom " (" (string-join in ", ") ")")))))
           (sigs (reverse (loop go spin ((l strings atoms) (acc strings nil)) strings
                            (cond ((null? l) acc)
                                  ((member? (sig-of (car l)) acc) (go (cdr l) acc))
                                  (else (go (cdr l) (cons (sig-of (car l)) acc)))))))
           (groups (loop go spin ((l strings sigs)) items
                     (if (null? l) nil
                         (cons (group (car l)
                                      (loop of spin ((as strings atoms)) strings
                                        (cond ((null? as) nil)
                                              ((string=? (sig-of (car as)) (car l)) (cons (label (car as)) (of (cdr as))))
                                              (else (of (cdr as))))))
                               (go (cdr l))))))
           (arrows (loop go spin ((rs relations rs)) items
                     (if (null? rs) nil
                         (append
                          (loop each spin ((ts (listof strings acyclic) (extract (car rs) #:tuples))) items
                            (cond ((null? ts) nil)
                                  ((null? (cdr (car ts))) (each (cdr ts)))
                                  (else
                                   (let* ((t (car ts))
                                          (last (loop end spin ((t strings t)) string (if (null? (cdr t)) (car t) (end (cdr t)))))
                                          (between (loop mid spin ((t strings (cdr t))) strings
                                                     (if (or (null? t) (null? (cdr t))) nil (cons (car t) (mid (cdr t)))))))
                                     (cons (edge (label (car t)) (label last)
                                                 (if (null? between) (extract (car rs) #:name)
                                                     (string-append (extract (car rs) #:name) " [" (string-join between ", ") "]")))
                                           (each (cdr ts)))))))
                          (go (cdr rs)))))))
      (if (null? atoms) ""
          (graph-svg title
                     (loop go spin ((l strings atoms)) strings (if (null? l) nil (cons (label (car l)) (go (cdr l)))))
                     (append groups arrows))))))

"What casing wrote, `lines`, with a picture after each instance in it (a
line of its own, an SVG literal); after each state, of a trace."
(define with-pictures (subr spin (strings) strings)
  (lambda (lines)
    (let ((picture (lambda ((title string) (rs relations))
                     (let ((s (instance-svg title rs))) (if (string=? s "") (the strings nil) (list (svg-literal s)))))))
      ;; `title`: the line that said what was found. `statics`: what does not change, of a trace. `rels`: the
      ;; relations of the lines just passed. `state`: the state's line they are under, or "".
      (loop go spin ((l strings lines) (title string "") (statics relations nil) (rels relations nil) (state string "") (acc strings nil)) strings
        (let ((done (lambda ((next-is-state bool))
                      (cond ((not (string=? state "")) (picture (string-append title ", " state) (append statics (reverse rels))))
                            ((or (null? rels) next-is-state) (the strings nil))
                            (else (picture title (reverse rels)))))))
          (cond ((null? l) (reverse (append (reverse (done #f)) acc)))
                ((string-prefix? "  " (car l))
                 (go (cdr l) title statics (append (line-relation (car l)) rels) state (cons (car l) acc)))
                ((string-prefix? "state " (car l))
                 (go (cdr l) title (if (string=? state "") (reverse rels) statics) nil
                     ;; "state 0 (the loop comes back here):" -> "state 0"
                     (let ((sp (string-search (car l) " " 6)) (colon (string-search (car l) ":" 6)))
                       (substring (car l) 0 (cond ((>= sp 0) sp) ((>= colon 0) colon) (else (string-length (car l))))))
                     (cons (car l) (append (reverse (done #t)) acc))))
                (else
                 (go (cdr l)
                     ;; "run chain: instance found (scope 3)" -> "run chain"
                     (let ((at (string-search (car l) ": " 0))) (if (< at 0) (car l) (substring (car l) 0 at)))
                     nil nil ""
                     (cons (car l) (append (reverse (done #f)) acc))))))))))

"`text` (lines, with newlines in it) as its lines."
(define lines-of (subr spin (string) strings) (lambda (text) (cut text "\n")))
