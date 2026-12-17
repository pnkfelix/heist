;;; read.fx: alibi's reader: a logic program's text, in gringo's input
;;; language, as statements. ratso's lexer.rs (hand-written there too) and
;;; grammar.lalrpop; here the parser is by recursive descent, to the same
;;; grammar and the same precedence of terms:
;;;     ..   ^   ?   &   + -   * / \   **   unary - ~   |t|, f(...), (...)
;;;
;;; What is read is a tree of nodes, each a kind, a string, a number and its
;;; parts (a program's shape is not worth a type of its own for each form:
;;; the grounder takes it apart once):
;;;   terms       num n | str s | inf | sup | var s | anon | fun s (args; n 1: negated)
;;;               | tuple (parts) | bin s (l r) | un s (t) | range (l r) | pool (terms) | ext s (args)
;;;   atom        atom s (args-lists, each `args` (terms): more than one is a pool; n 1: classically negated)
;;;   literals    true | false | pred (atom; n: 0, 1 `not`, 2 `not not`)
;;;               | rel (first, then `link s (term)` for each comparison; n as pred)
;;;   in a body   a literal | cond (literal, then its condition's literals)
;;;               | agg s (parts; n as pred; s the function, "" for the `{...}` shorthand):
;;;                 `lo s (t)` (t s AGG, as written), `hi s (t)` (AGG s t), then
;;;                 `elem (tuple (terms), cond (literals))`, or for the shorthand `cond (literal, ...)`
;;;   heads       disj (cond ...) | choice (lo? hi? cond ...) | hagg s (lo? hi? helem (tuple, literal, cond) ...)
;;;   statements  rule (head, body (...)) | weak (body, weight) | minimize (melem (weight, cond) ...; n 1: maximize)
;;;               | const s (term) | showsig s (n arity; `neg` part if negated) | showterm (term, body) | shownothing
;;;               | external (atom, body) | include s | sysinclude s | program s (params) | project s (n arity)
;;;               weight: weight (w, prio or `none`, tuple (terms))
;;; Every statement has where it began (its `at` part: at n, a character of the text).
;;;
;;; An error is a statement of kind `error`, its string what was wrong, the last of what is given.

(module-parameters ())

(hide (define kit-macros (load-module "../kit/macros.fx"))
      (import-with-syntax kit-macros (only loop map-each)))

"A node: its kind, a string, a number, its parts; and its kind again as
a number (`kind-code`: for the grounder, which looks at kinds a million
times, and for which comparing strings was a tenth of its time)."
(define-type node (productof (#:k string) (#:s string) (#:n int) (#:kids (listof node acyclic)) (#:c int)))
(define-type nodes (listof node acyclic))
(define-effect read-eff (maxeff spin (read @al) (write @al) (alloc @al)))

"A kind's number (0: one the grounder does not ask about by number)."
(define* kind-code (subr pure (string) int)
  (lambda (k) (cond ((string=? k "var") 5) ((string=? k "num") 1) ((string=? k "fun") 7) ((string=? k "atom") 20) ((string=? k "pred") 14) ((string=? k "rel") 15) ((string=? k "link") 21) ((string=? k "args") 22) ((string=? k "bin") 9) ((string=? k "tuple") 8) ((string=? k "sym") 13) ((string=? k "cond") 19) ((string=? k "agg") 18) ((string=? k "str") 2) ((string=? k "anon") 6) ((string=? k "un") 10) ((string=? k "range") 11) ((string=? k "pool") 12) ((string=? k "inf") 3) ((string=? k "sup") 4) ((string=? k "true") 16) ((string=? k "false") 17) (else 0))))
(define* mk (subr pure (string string int nodes) node)
  (lambda (k s n kids) (product (#:k k) (#:s s) (#:n n) (#:kids kids) (#:c (kind-code k)))))
"`mk`, of a kind whose number is given (it is not worked out again)."
(define* mk-of (subr pure (string int string int nodes) node)
  (lambda (k c s n kids) (product (#:k k) (#:s s) (#:n n) (#:kids kids) (#:c c))))
(define* kind? (subr pure (node string) bool) (lambda (x k) (string=? (extract x #:k) k)))
"The `i`th part of a node (an `error` node if it has none)."
(define* part (subr spin (node int) node)
  (lambda (x i)
    (let ((kids (extract x #:kids)))
      ;; (the first and the second, which are most of what is asked for, without a loop)
      (cond ((and (= i 0) (pair? kids)) (car kids))
            ((and (= i 1) (pair? kids) (pair? (cdr kids))) (car (cdr kids)))
            (else
             (loop go spin ((l nodes kids) (i int i)) node
               (cond ((null? l) (mk "error" "no such part" 0 nil)) ((= i 0) (car l)) (else (go (cdr l) (- i 1))))))))))

;;; ------------------------------------------------------------ tokens

"A token: its kind (id, var, num, str, anon, not, `#` (a directive, its
name in `s`), p (punctuation), eof, error), its text or name, a number's
value, and where it begins."
(define-type token (productof (#:k string) (#:s string) (#:n int) (#:at int)))
(define-type tokens (listof token acyclic))

(hide (define* tok (subr pure (string string int int) token)
  (lambda (k s n at) (product (#:k k) (#:s s) (#:n n) (#:at at)))))

"The tokens of `text`, the last an `eof` (or an `error`)."
(define* lex (subr spin (string) tokens)
  (lambda (text)
    (let* ((n (string-length text))
           (ch (lambda ((i int)) (if (< i n) (char->integer (string-ref text i)) 0)))
           (digit? (lambda ((c int)) (and (>= c 48) (<= c 57))))
           (lower? (lambda ((c int)) (and (>= c 97) (<= c 122))))
           (upper? (lambda ((c int)) (and (>= c 65) (<= c 90))))
           (word? (lambda ((c int)) (or (and (>= c 48) (<= c 57)) (and (>= c 97) (<= c 122)) (and (>= c 65) (<= c 90)) (= c 95) (= c 39))))
           (hex (lambda ((c int)) (cond ((and (>= c 48) (<= c 57)) (- c 48)) ((and (>= c 97) (<= c 102)) (- c 87)) ((and (>= c 65) (<= c 70)) (- c 55)) (else -1)))))
      (loop go spin ((i int 0) (acc tokens nil)) tokens
        (let ((c (ch i)))
          (cond ((>= i n) (reverse (cons (tok "eof" "" 0 i) acc)))
                ((or (= c 32) (= c 9) (= c 10) (= c 13)) (go (+ i 1) acc))
                ;; %* a block comment, which may hold others *%; % a comment to the line's end
                ((and (= c 37) (= (ch (+ i 1)) 42))
                 (let ((end (loop skip spin ((j int (+ i 2)) (depth int 1)) int
                              (cond ((>= j n) -1)
                                    ((and (= (ch j) 37) (= (ch (+ j 1)) 42)) (skip (+ j 2) (+ depth 1)))
                                    ((and (= (ch j) 42) (= (ch (+ j 1)) 37)) (if (= depth 1) (+ j 2) (skip (+ j 2) (- depth 1))))
                                    (else (skip (+ j 1) depth))))))
                   (if (< end 0) (reverse (cons (tok "error" "a block comment is not closed" 0 i) acc)) (go end acc))))
                ((= c 37) (go (loop skip spin ((j int i)) int (if (or (>= j n) (= (ch j) 10)) j (skip (+ j 1)))) acc))
                ((digit? c)
                 (let* ((base (cond ((and (= c 48) (= (ch (+ i 1)) 120)) 16) ((and (= c 48) (= (ch (+ i 1)) 111)) 8) ((and (= c 48) (= (ch (+ i 1)) 98)) 2) (else 10)))
                        (from (if (= base 10) i (+ i 2)))
                        (end (loop scan spin ((j int from)) int (if (and (>= (hex (ch j)) 0) (< (hex (ch j)) base)) (scan (+ j 1)) j)))
                        (v (loop val spin ((j int from) (v int 0)) int (if (>= j end) v (val (+ j 1) (+ (* v base) (hex (ch j))))))))
                   (go end (cons (tok "num" (substring text i end) v i) acc))))
                ((= c 34)
                 (let ((r (loop scan spin ((j int (+ i 1)) (out (listof string acyclic) nil)) (productof (#:end int) (#:s string))
                            (cond ((>= j n) (product (#:end -1) (#:s "")))
                                  ((= (ch j) 34) (product (#:end (+ j 1)) (#:s (apply string-append (reverse out)))))
                                  ((= (ch j) 92)
                                   (scan (+ j 2) (cons (cond ((= (ch (+ j 1)) 110) "\n") ((>= (+ j 1) n) "") (else (substring text (+ j 1) (+ j 2)))) out)))
                                  (else (scan (+ j 1) (cons (substring text j (+ j 1)) out)))))))
                   (if (< (extract r #:end) 0) (reverse (cons (tok "error" "a string is not closed" 0 i) acc))
                       (go (extract r #:end) (cons (tok "str" (extract r #:s) 0 i) acc)))))
                ((= c 35)
                 (let* ((end (loop scan spin ((j int (+ i 1))) int (if (word? (ch j)) (scan (+ j 1)) j)))
                        (name (substring text (+ i 1) end))
                        (plus (and (string=? name "sum") (= (ch end) 43))))
                   (go (if plus (+ end 1) end)
                       (cons (tok "#" (cond (plus "sum+") ((string=? name "infimum") "inf") ((string=? name "supremum") "sup")
                                            ((string=? name "minimise") "minimize") ((string=? name "maximise") "maximize") (else name))
                                  0 i)
                             acc))))
                ((word? c)
                 ;; _ and ' may lead; then a small letter makes a name, a capital a variable; neither, the anonymous variable.
                 (let* ((lead (loop scan spin ((j int i)) int (if (or (= (ch j) 95) (= (ch j) 39)) (scan (+ j 1)) j)))
                        (end (loop scan spin ((j int lead)) int (if (word? (ch j)) (scan (+ j 1)) j)))
                        (s (substring text i end)))
                   (go end
                       (cons (cond ((lower? (ch lead)) (if (string=? s "not") (tok "not" s 0 i) (tok "id" s 0 i)))
                                   ((upper? (ch lead)) (tok "var" s 0 i))
                                   ((= end lead) (tok "anon" s 0 i))
                                   (else (tok "error" (string-append "what is `" s "`?") 0 i)))
                             acc))))
                (else
                 (let* ((two (if (< (+ i 1) n) (substring text i (+ i 2)) ""))
                        (len (if (or (string=? two ":-") (string=? two ":~") (string=? two "..") (string=? two "**") (string=? two ">=")
                                     (string=? two "<=") (string=? two "!=") (string=? two "==") (string=? two "<>")) 2 1))
                        (s (substring text i (+ i len))))
                   (if (or (= len 2) (>= (string-search "+&@~,={[(}]);/-|^?.:<>*\\" s 0) 0))
                       (go (+ i len) (cons (tok "p" (cond ((string=? s "==") "=") ((string=? s "<>") "!=") (else s)) 0 i) acc))
                       (reverse (cons (tok "error" (string-append "what is `" s "`?") 0 i) acc)))))))))))

;;; ------------------------------------------------------------ the parser

"The statements of `text`, a program in clingo's notation (for
`--from-clingo`: alibi's own notation is below). If something is wrong, the last is of kind
`error`, its string saying what and its number where (a character of the
text), and nothing after it is read."
(define* read-clingo (subr read-eff (string) nodes)
  (lambda (text)
    (let* ((all (lex text))
           (count (length all))
           (toks (the (arrayof token @al) (make-array (max count 1) (tok "eof" "" 0 0))))
           (pos (the (ref int @al) (new 0)))
           ;; What went wrong, the first time: nothing more is read after.
           (wrong (the (ref string @al) (new "")))
           (wrong-at (the (ref int @al) (new 0)))
           (cur (lambda () (array-ref toks (min (get pos) (- count 1)))))
           (pk (lambda () (extract (array-ref toks (min (get pos) (- count 1))) #:k)))
           (ps (lambda () (extract (array-ref toks (min (get pos) (- count 1))) #:s)))
           (ahead (lambda ((d int)) (array-ref toks (min (+ (get pos) d) (- count 1)))))
           (next! (lambda () (set pos (+ (get pos) 1))))
           (fail! (lambda ((why string))
                    (if (string=? (get wrong) "")
                        (begin (set wrong (string-append why (if (string=? (pk) "eof") " (at the end)" (string-append " (at `" (ps) "`)"))))
                               (set wrong-at (extract (array-ref toks (min (get pos) (- count 1))) #:at)))
                        #u)))
           (p? (lambda ((s string)) (and (string=? (pk) "p") (string=? (ps) s))))
           (hash? (lambda ((s string)) (and (string=? (pk) "#") (string=? (ps) s))))
           (expect! (lambda ((s string)) (if (and (string=? (pk) "p") (string=? (ps) s)) (set pos (+ (get pos) 1)) (fail! (string-append "`" s "` was expected")))))
           (rel? (lambda () (and (string=? (pk) "p") (or (string=? (ps) ">") (string=? (ps) "<") (string=? (ps) ">=") (string=? (ps) "<=") (string=? (ps) "!=") (string=? (ps) "=")))))
           (fun? (lambda () (and (string=? (pk) "#") (or (string=? (ps) "count") (string=? (ps) "sum") (string=? (ps) "sum+") (string=? (ps) "min") (string=? (ps) "max")))))
           (agg? (lambda () (or (and (string=? (pk) "p") (string=? (ps) "{"))
                                (and (string=? (pk) "#") (or (string=? (ps) "count") (string=? (ps) "sum") (string=? (ps) "sum+") (string=? (ps) "min") (string=? (ps) "max"))))))
           ;; Whether a term can begin here (for a bound written with no comparison after `}`).
           (term-start? (lambda ()
                          (let ((k (pk)) (s (ps)))
                            (or (string=? k "num") (string=? k "str") (string=? k "id") (string=? k "var") (string=? k "anon")
                                (and (string=? k "#") (or (string=? s "inf") (string=? s "sup")))
                                (and (string=? k "p") (or (string=? s "(") (string=? s "-") (string=? s "~") (string=? s "|") (string=? s "@")))))))
           (bad (mk "error" "" 0 nil)))
      (begin
        (loop fill (maxeff spin (write @al)) ((l tokens all) (i int 0)) unit
          (if (null? l) #u (begin (array-set! toks i (car l)) (fill (cdr l) (+ i 1)))))
        (if (string=? (extract (array-ref toks (- count 1)) #:k) "error")
            (list (mk "error" (extract (array-ref toks (- count 1)) #:s) (extract (array-ref toks (- count 1)) #:at) nil))
            (letrec
                ;; A term at binary level `lv`: 0 `..`, 1 `^`, 2 `?`, 3 `&`, 4 `+ -`, 5 `* / \`; then `**`, unary, primary.
                ((term (subr read-eff () node)
                   (lambda ()
                     (let ((l (level 1)))
                       (if (p? "..") (begin (next!) (mk "range" "" 0 (list l (level 1)))) l))))
                 (level (subr read-eff (int) node)
                   (lambda (lv)
                     (if (> lv 5) (power)
                         (loop more read-eff ((l node (level (+ lv 1)))) node
                           (let ((s (ps)))
                             (if (and (string=? (pk) "p")
                                      (cond ((= lv 1) (string=? s "^")) ((= lv 2) (string=? s "?")) ((= lv 3) (string=? s "&"))
                                            ((= lv 4) (or (string=? s "+") (string=? s "-")))
                                            (else (or (string=? s "*") (string=? s "/") (string=? s "\\")))))
                                 (begin (next!) (more (mk "bin" s 0 (list l (level (+ lv 1))))))
                                 l))))))
                 (power (subr read-eff () node)
                   (lambda ()
                     (let ((l (unary)))
                       (if (p? "**") (begin (next!) (mk "bin" "**" 0 (list l (power)))) l))))
                 (unary (subr read-eff () node)
                   (lambda ()
                     (cond ((p? "-") (begin (next!) (mk "un" "-" 0 (list (unary)))))
                           ((p? "~") (begin (next!) (mk "un" "~" 0 (list (unary)))))
                           (else (primary)))))
                 ;; Terms by commas.
                 (terms (subr read-eff () nodes)
                   (lambda ()
                     (let ((t (term)))
                       ;; (A comma before `)` is not between two terms: it marks a tuple of one, `(t,)`.)
                       (if (and (p? ",") (string=? (get wrong) "")
                                (not (and (string=? (extract (ahead 1) #:k) "p") (string=? (extract (ahead 1) #:s) ")"))))
                           (begin (next!) (cons t (terms)))
                           (list t)))))
                 ;; After `name(`: its arguments, to the `)`; several lists by `;` are a pool of `name(...)`s.
                 (call (subr read-eff (string string) node)
                   (lambda (kind name)
                     (if (p? ")") (begin (next!) (mk kind name 0 nil))
                         (let ((lists (loop more read-eff ((acc (listof nodes acyclic) nil)) (listof nodes acyclic)
                                        (let ((ts (terms)))
                                          (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (more (cons ts acc))) (reverse (cons ts acc)))))))
                           (begin
                             (expect! ")")
                             (if (null? (cdr lists)) (mk kind name 0 (car lists))
                                 (mk "pool" "" 0 (map-each spin (l (listof nodes acyclic) lists) nodes
                                                   (mk kind name 0 (car l))))))))))
                 (primary (subr read-eff () node)
                   (lambda ()
                     (let ((k (pk)) (s (ps)) (t (cur)))
                       (cond ((string=? k "num") (begin (next!) (mk "num" "" (extract t #:n) nil)))
                             ((string=? k "str") (begin (next!) (mk "str" s 0 nil)))
                             ((string=? k "var") (begin (next!) (mk "var" s 0 nil)))
                             ((string=? k "anon") (begin (next!) (mk "anon" "" 0 nil)))
                             ((hash? "inf") (begin (next!) (mk "inf" "" 0 nil)))
                             ((hash? "sup") (begin (next!) (mk "sup" "" 0 nil)))
                             ((string=? k "id")
                              (begin (next!)
                                     (if (p? "(") (begin (next!) (call "fun" s)) (mk "fun" s 0 nil))))
                             ((p? "@")
                              (begin (next!)
                                     (let ((name (ps)))
                                       (if (not (string=? (pk) "id")) (begin (fail! "a name was expected after `@`") bad)
                                           (begin (next!) (if (p? "(") (begin (next!) (call "ext" name)) (mk "ext" name 0 nil)))))))
                             ((p? "|") (begin (next!) (let ((x (term))) (begin (expect! "|") (mk "un" "|" 0 (list x))))))
                             ((p? "(")
                              (begin
                                (next!)
                                (if (p? ")") (begin (next!) (mk "tuple" "" 0 nil))
                                    ;; (t) is t; (t,) and (t,u) are tuples; several by `;` are a pool.
                                    (let ((alts (loop more read-eff ((acc nodes nil)) nodes
                                                  (let* ((ts (terms))
                                                         (trailing (if (p? ",") (begin (next!) #t) #f))
                                                         (one (if (and (null? (cdr ts)) (not trailing)) (car ts) (mk "tuple" "" 0 ts))))
                                                    (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (more (cons one acc))) (reverse (cons one acc)))))))
                                      (begin (expect! ")") (if (null? (cdr alts)) (car alts) (mk "pool" "" 0 alts)))))))
                             (else (begin (fail! "a term was expected") (next!) bad))))))
                 ;; A term as an atom, if it has an atom's shape: name(args), or `-` before one; a pool of them, of
                 ;; one name, is an atom of several argument lists. Else an `error` node.
                 (as-atom (subr read-eff (node) node)
                   (lambda (t)
                     (cond ((kind? t "fun") (mk "atom" (extract t #:s) 0 (list (mk "args" "" 0 (extract t #:kids)))))
                           ((and (kind? t "un") (string=? (extract t #:s) "-"))
                            (let ((a (as-atom (part t 0))))
                              (if (and (kind? a "atom") (= (extract a #:n) 0)) (mk "atom" (extract a #:s) 1 (extract a #:kids)) bad)))
                           ((and (kind? t "pool") (pair? (extract t #:kids)) (kind? (car (extract t #:kids)) "fun"))
                            (let ((name (extract (car (extract t #:kids)) #:s)))
                              (if (loop same spin ((l nodes (extract t #:kids))) bool
                                    (cond ((null? l) #t) ((and (kind? (car l) "fun") (string=? (extract (car l) #:s) name)) (same (cdr l))) (else #f)))
                                  (mk "atom" name 0 (map-each spin (l nodes (extract t #:kids)) nodes
                                                      (mk "args" "" 0 (extract (car l) #:kids))))
                                  bad)))
                           (else bad))))
                 ;; After a term `t` that begins a literal of sign `sign`: its comparisons, or `t` as an atom.
                 (literal-after (subr read-eff (node int) node)
                   (lambda (t sign)
                     (if (rel?)
                         (mk "rel" "" sign
                             (cons t (loop more read-eff () nodes
                                       (if (rel?) (let ((r (ps))) (begin (next!) (let ((x (term))) (cons (mk "link" r 0 (list x)) (more))))) nil))))
                         (let ((a (as-atom t)))
                           (if (kind? a "atom") (mk "pred" "" sign (list a)) (begin (fail! "an atom or a comparison was expected") bad))))))
                 (nots (subr read-eff () int)
                   (lambda () (if (string=? (pk) "not") (begin (next!) (if (string=? (pk) "not") (begin (next!) 2) 1)) 0)))
                 (literal (subr read-eff () node)
                   (lambda ()
                     (let ((sign (nots)))
                       (cond ((hash? "true") (begin (next!) (mk (if (= sign 1) "false" "true") "" 0 nil)))
                             ((hash? "false") (begin (next!) (mk (if (= sign 1) "true" "false") "" 0 nil)))
                             (else (literal-after (term) sign))))))
                 (literals (subr read-eff () nodes)
                   (lambda ()
                     (let ((l (literal)))
                       (if (and (p? ",") (string=? (get wrong) "")) (begin (next!) (cons l (literals))) (list l)))))
                 ;; `: literals`, or nothing: a condition's literals.
                 (condition (subr read-eff () nodes)
                   (lambda ()
                     (if (p? ":")
                         (begin (next!) (if (or (p? ";") (p? "}") (p? ".") (p? ":-")) nil (literals)))
                         nil)))
                 ;; `literal : condition`, several by `;`, to a `}`.
                 (cond-lits (subr read-eff () nodes)
                   (lambda ()
                     (if (p? "}") nil
                         (let* ((l (literal)) (c (condition)) (one (mk "cond" "" 0 (cons l c))))
                           (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (cons one (cond-lits))) (list one))))))
                 ;; A bound after `}`: a comparison and a term, or a term alone (at most that).
                 (upper (subr read-eff () nodes)
                   (lambda ()
                     (cond ((rel?) (let ((r (ps))) (begin (next!) (list (mk "hi" r 0 (list (term)))))))
                           ((term-start?) (list (mk "hi" "<=" 0 (list (term)))))
                           (else nil))))
                 ;; An aggregate from its function (or `{`), given the bound before it (`lo`, or none) and its sign.
                 (aggregate (subr read-eff (nodes int) node)
                   (lambda (lo sign)
                     (let ((f (if (fun?) (let ((s (ps))) (begin (next!) s)) "")))
                       (begin
                         (expect! "{")
                         (let ((elems (if (string=? f "") (cond-lits)
                                          (loop more read-eff () nodes
                                            (if (p? "}") nil
                                                (let* ((ts (if (p? ":") nil (terms)))
                                                       (c (condition))
                                                       (one (mk "elem" "" 0 (list (mk "tuple" "" 0 ts) (mk "cond" "" 0 c)))))
                                                  (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (cons one (more))) (list one))))))))
                           (begin
                             (expect! "}")
                             (mk "agg" f sign (append lo (append (upper) elems)))))))))
                 ;; One thing of a body: a literal, or an aggregate (which may have a term and a comparison before it).
                 (body-lit (subr read-eff () node)
                   (lambda ()
                     (let ((sign (nots)))
                       (cond ((agg?) (aggregate nil sign))
                             ((hash? "true") (begin (next!) (mk (if (= sign 1) "false" "true") "" 0 nil)))
                             ((hash? "false") (begin (next!) (mk (if (= sign 1) "true" "false") "" 0 nil)))
                             (else
                              (let ((t (term)))
                                (cond ((agg?) (aggregate (list (mk "lo" "<=" 0 (list t))) sign))
                                      ((and (rel?) (let ((a (ahead 1)))
                                                     (or (and (string=? (extract a #:k) "p") (string=? (extract a #:s) "{"))
                                                         (and (string=? (extract a #:k) "#")
                                                              (let ((s (extract a #:s))) (or (string=? s "count") (string=? s "sum") (string=? s "sum+") (string=? s "min") (string=? s "max")))))))
                                       (let ((r (ps))) (begin (next!) (aggregate (list (mk "lo" r 0 (list t))) sign))))
                                      (else (literal-after t sign)))))))))
                 ;; A body: things by commas; `:` after a group gives its last literal a condition; `;` parts groups.
                 (body (subr read-eff () nodes)
                   (lambda ()
                     (let ((group (loop more read-eff ((acc nodes nil)) nodes
                                    (let ((b (body-lit)))
                                      (cond ((and (p? ",") (string=? (get wrong) "")) (begin (next!) (more (cons b acc))))
                                            ((p? ":") (let ((c (condition))) (reverse (cons (mk "cond" "" 0 (cons b c)) acc))))
                                            (else (reverse (cons b acc))))))))
                       (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (append group (body))) group))))
                 ;; A head's disjunction from its first literal: literals with conditions, by `;` or `,` or `|`.
                 (disjunction (subr read-eff (node) node)
                   (lambda (first)
                     (mk "disj" "" 0
                         (loop more read-eff ((l node first)) nodes
                           (let* ((c (condition)) (one (mk "cond" "" 0 (cons l c))))
                             (if (and (or (p? ";") (p? ",") (p? "|")) (string=? (get wrong) ""))
                                 (begin (next!) (cons one (more (literal))))
                                 (list one)))))))
                 ;; A choice or a head aggregate, given the bound before it.
                 (braces (subr read-eff (nodes) node)
                   (lambda (lo)
                     (if (fun?)
                         (let ((f (ps)))
                           (begin
                             (next!) (expect! "{")
                             (let ((elems (loop more read-eff () nodes
                                            (if (p? "}") nil
                                                (let* ((ts (terms)) (u (expect! ":")) (l (literal)) (c (condition))
                                                       (one (mk "helem" "" 0 (list (mk "tuple" "" 0 ts) l (mk "cond" "" 0 c)))))
                                                  (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (cons one (more))) (list one)))))))
                               (begin (expect! "}") (mk "hagg" f 0 (append lo (append (upper) elems)))))))
                         (begin
                           (expect! "{")
                           (let ((elems (cond-lits)))
                             (begin (expect! "}") (mk "choice" "" 0 (append lo (append (upper) elems)))))))))
                 (head (subr read-eff () node)
                   (lambda ()
                     (cond ((agg?) (braces nil))
                           ((or (string=? (pk) "not") (hash? "true") (hash? "false")) (disjunction (literal)))
                           (else
                            (let ((t (term)))
                              (cond ((agg?) (braces (list (mk "lo" "<=" 0 (list t)))))
                                    ((and (rel?) (let ((a (ahead 1)))
                                                   (or (and (string=? (extract a #:k) "p") (string=? (extract a #:s) "{"))
                                                       (and (string=? (extract a #:k) "#")
                                                            (let ((s (extract a #:s))) (or (string=? s "count") (string=? s "sum") (string=? s "sum+") (string=? s "min") (string=? s "max")))))))
                                     (let ((r (ps))) (begin (next!) (braces (list (mk "lo" r 0 (list t)))))))
                                    (else (disjunction (literal-after t 0)))))))))
                 ;; `w`, `w@p`, `w@p,t,...`, `w,t,...`
                 (weight (subr read-eff () node)
                   (lambda ()
                     (let* ((w (term))
                            (p (if (p? "@") (begin (next!) (term)) (mk "none" "" 0 nil)))
                            (ts (if (p? ",") (begin (next!) (terms)) nil)))
                       (mk "weight" "" 0 (list w p (mk "tuple" "" 0 ts))))))
                 (statement (subr read-eff () node)
                   (lambda ()
                     (cond ((p? ":-")
                            (begin (next!)
                                   (let ((b (if (p? ".") nil (body))))
                                     (begin (expect! ".") (mk "rule" "" 0 (list (mk "disj" "" 0 nil) (mk "body" "" 0 b)))))))
                           ((p? ":~")
                            (begin (next!)
                                   (let ((b (if (p? ".") nil (body))))
                                     (begin (expect! ".") (expect! "[")
                                            (let ((w (weight))) (begin (expect! "]") (mk "weak" "" 0 (list (mk "body" "" 0 b) w))))))))
                           ((or (hash? "minimize") (hash? "maximize"))
                            (let ((max? (hash? "maximize")))
                              (begin
                                (next!) (expect! "{")
                                (let ((elems (loop more read-eff () nodes
                                               (if (p? "}") nil
                                                   (let* ((w (weight)) (c (condition)) (one (mk "melem" "" 0 (list w (mk "cond" "" 0 c)))))
                                                     (if (and (p? ";") (string=? (get wrong) "")) (begin (next!) (cons one (more))) (list one)))))))
                                  (begin (expect! "}") (expect! ".") (mk "minimize" "" (if max? 1 0) elems))))))
                           ((hash? "const")
                            (begin (next!)
                                   (let ((name (ps)))
                                     (if (not (string=? (pk) "id")) (begin (fail! "a name was expected after #const") bad)
                                         (begin (next!) (expect! "=") (let ((t (term))) (begin (expect! ".") (mk "const" name 0 (list t)))))))))
                           ((hash? "show")
                            (begin (next!)
                                   (if (p? ".") (begin (next!) (mk "shownothing" "" 0 nil))
                                       (let ((t (term)))
                                         ;; `name/arity` (or `-name/arity`) is a signature; anything else a term to show.
                                         (cond ((and (kind? t "bin") (string=? (extract t #:s) "/") (kind? (part t 1) "num") (p? ".")
                                                     (let ((l (part t 0)))
                                                       (or (and (kind? l "fun") (null? (extract l #:kids)))
                                                           (and (kind? l "un") (string=? (extract l #:s) "-") (kind? (part l 0) "fun") (null? (extract (part l 0) #:kids))))))
                                                (let ((l (part t 0)))
                                                  (begin (next!)
                                                         (if (kind? l "fun") (mk "showsig" (extract l #:s) (extract (part t 1) #:n) nil)
                                                             (mk "showsig" (extract (part l 0) #:s) (extract (part t 1) #:n) (list (mk "neg" "" 0 nil)))))))
                                               (else
                                                (let ((b (if (p? ":") (begin (next!) (if (p? ".") nil (body))) nil)))
                                                  (begin (expect! ".") (mk "showterm" "" 0 (list t (mk "body" "" 0 b)))))))))))
                           ((hash? "external")
                            (begin (next!)
                                   (let* ((a (as-atom (term)))
                                          (b (if (p? ":") (begin (next!) (if (p? ".") nil (body))) nil)))
                                     (begin (if (kind? a "atom") #u (fail! "an atom was expected after #external"))
                                            (expect! ".") (mk "external" "" 0 (list a (mk "body" "" 0 b)))))))
                           ((hash? "include")
                            (begin (next!)
                                   (cond ((string=? (pk) "str") (let ((s (ps))) (begin (next!) (expect! ".") (mk "include" s 0 nil))))
                                         ((p? "<") (begin (next!) (let ((s (ps))) (begin (next!) (expect! ">") (expect! ".") (mk "sysinclude" s 0 nil)))))
                                         (else (begin (fail! "a file's name was expected after #include") bad)))))
                           ((hash? "program")
                            (begin (next!)
                                   (let ((name (ps)))
                                     (begin (next!)
                                            (let ((params (if (p? "(") (begin (next!) (let ((ts (if (p? ")") nil (terms)))) (begin (expect! ")") ts))) nil)))
                                              (begin (expect! ".") (mk "program" name 0 params)))))))
                           ((hash? "project")
                            (begin (next!)
                                   (let ((t (term)))
                                     (begin (expect! ".")
                                            (if (and (kind? t "bin") (string=? (extract t #:s) "/") (kind? (part t 0) "fun") (kind? (part t 1) "num"))
                                                (mk "project" (extract (part t 0) #:s) (extract (part t 1) #:n) nil)
                                                (begin (fail! "name/arity was expected after #project") bad))))))
                           (else
                            (let* ((h (head))
                                   (b (if (p? ":-") (begin (next!) (if (p? ".") nil (body))) nil)))
                              (begin (expect! ".") (mk "rule" "" 0 (list h (mk "body" "" 0 b))))))))))
              (loop each read-eff ((acc nodes nil)) nodes
                (cond ((not (string=? (get wrong) "")) (reverse (cons (mk "error" (get wrong) (get wrong-at) nil) acc)))
                      ((string=? (pk) "eof") (reverse acc))
                      (else
                       (let* ((at (extract (cur) #:at)) (s (statement)))
                         (each (cons (mk (extract s #:k) (extract s #:s) (extract s #:n) (append (extract s #:kids) (list (mk "at" "" at nil)))) acc))))))))))))

;;; ------------------------------------------------------------ alibi's notation
;;;
;;; alibi's programs are written as s-expressions (the user's choice,
;;; 2026-11-28: ratso's meaning, not clingo's spelling). docs/alibi.md has the
;;; notation; in short:
;;;   terms       12  "text"  #:name (a constant)  var  _  (f t ...)  [t ...] (a tuple)
;;;               (a bare name is a variable, as in FX-26; one given a value by (const name t) is that value)
;;;               #inf  #sup (the least and the greatest of all terms: tokens of their own, as Scheme's #t is)
;;;               (+ t ...) (- t) (- t u) (* t ...) (/ t u) (mod t u) (** t u) (abs t)
;;;               (bitand t u) (bitor t u) (bitxor t u) (bitnot t)
;;;               (.. t u) an interval   (each t ...) a pool   (call name t ...) a function of a reserved name
;;;   literals    (p t ...)  (p) (no arguments)  (- (p t ...))  (not L)  (not (not L))  #true  #false
;;;               (< t u ...) and = != <= > >=  (chain t < u <= v) for mixed comparisons
;;;   in a body   a literal | (for L C ...) L for every way the Cs hold
;;;               | a comparison one of whose sides is (count E ...) (sum, sum+, min, max), each E
;;;                 (for [t ...] C ...) or [t ...]; for count also L or (for L C ...): the set { L : C }
;;;   heads       a literal | (or H ...) each H a literal or (for L C ...)
;;;               | (choose H ...), or a comparison with it: (<= 1 (choose (for (at g t) (table t))) 1)
;;;               | a comparison with (count (for [t ...] L C ...) ...): a head aggregate
;;;   statements  H   (:- H B ...)   (never B ...)   (const name t)   (show)   (show name n)   (show (- name) n)
;;;               (show-term t B ...)   (external L B ...)   (include "file")   (include incmode)
;;;               (program name param ...)   (project name n)
;;;               (minimize E ...)  (maximize E ...): E is (for [w t ...] B ...), w a weight or (@ weight priority)
;;; A comment is from `;` to the line's end, or #| ... |#.
;;; What is read is the same tree of nodes as read-clingo's.

;; A term as an atom, if it has an atom's shape (see as-atom, above): else an `error` node.
(hide (define* term->atom (subr spin (node) node)
  (lambda (t)
    (cond ((kind? t "fun") (mk "atom" (extract t #:s) 0 (list (mk "args" "" 0 (extract t #:kids)))))
          ((and (kind? t "un") (string=? (extract t #:s) "-"))
           (let ((a (term->atom (part t 0))))
             (if (and (kind? a "atom") (= (extract a #:n) 0)) (mk "atom" (extract a #:s) 1 (extract a #:kids)) (mk "error" "" 0 nil))))
          ((and (kind? t "pool") (pair? (extract t #:kids)) (kind? (car (extract t #:kids)) "fun"))
           (let ((name (extract (car (extract t #:kids)) #:s)))
             (if (loop same spin ((l nodes (extract t #:kids))) bool
                   (cond ((null? l) #t) ((and (kind? (car l) "fun") (string=? (extract (car l) #:s) name)) (same (cdr l))) (else #f)))
                 (mk "atom" name 0 (map-each spin (l nodes (extract t #:kids)) nodes
                                     (mk "args" "" 0 (extract (car l) #:kids))))
                 (mk "error" "" 0 nil))))
          (else (mk "error" "" 0 nil))))))

"The data of `text`: each a node of kind L (a list: its parts), V (in
square brackets), S (a symbol: its string), N (a number) or T (a string's
text); a list's number is where it began. If something is wrong, the last
is of kind `error`."
(hide (define* data-of (subr read-eff (string) nodes)
  (lambda (text)
    (let* ((n (string-length text))
           (pos (the (ref int @al) (new 0)))
           (wrong (the (ref string @al) (new "")))
           (wrong-at (the (ref int @al) (new 0)))
           (ch (lambda ((i int)) (if (< i n) (char->integer (string-ref text i)) 0)))
           (delim? (lambda ((c int)) (or (= c 0) (= c 32) (= c 9) (= c 10) (= c 13) (= c 40) (= c 41) (= c 91) (= c 93) (= c 34) (= c 59))))
           (fail! (lambda ((why string) (at int)) (if (string=? (get wrong) "") (begin (set wrong why) (set wrong-at at)) #u))))
      (letrec ((skip (subr read-eff () unit)
                 (lambda ()
                   (let ((i (get pos)))
                     (cond ((>= i n) #u)
                           ((or (= (ch i) 32) (= (ch i) 9) (= (ch i) 10) (= (ch i) 13)) (begin (set pos (+ i 1)) (skip)))
                           ((= (ch i) 59)
                            (begin (set pos (loop to spin ((j int i)) int (if (or (>= j n) (= (ch j) 10)) j (to (+ j 1))))) (skip)))
                           ((and (= (ch i) 35) (= (ch (+ i 1)) 124))
                            (let ((end (loop to spin ((j int (+ i 2)) (depth int 1)) int
                                         (cond ((>= j n) -1)
                                               ((and (= (ch j) 35) (= (ch (+ j 1)) 124)) (to (+ j 2) (+ depth 1)))
                                               ((and (= (ch j) 124) (= (ch (+ j 1)) 35)) (if (= depth 1) (+ j 2) (to (+ j 2) (- depth 1))))
                                               (else (to (+ j 1) depth))))))
                              (if (< end 0) (begin (fail! "a #| comment is not closed" i) (set pos n)) (begin (set pos end) (skip)))))
                           (else #u)))))
               (datum (subr read-eff () node)
                 (lambda ()
                   (begin
                     (skip)
                     (let* ((at (get pos)) (c (ch at)))
                       (cond ((>= at n) (begin (fail! "the text ends inside a form" at) (mk "error" "" 0 nil)))
                             ((or (= c 40) (= c 91))
                              (begin (set pos (+ at 1))
                                     (let ((items (seq (if (= c 40) 41 93) at))) (mk (if (= c 40) "L" "V") "" at items))))
                             ((or (= c 41) (= c 93)) (begin (fail! "a bracket closes nothing" at) (set pos (+ at 1)) (mk "error" "" 0 nil)))
                             ((= c 34)
                              (let ((r (loop scan spin ((j int (+ at 1)) (out (listof string acyclic) nil)) (productof (#:end int) (#:s string))
                                         (cond ((>= j n) (product (#:end -1) (#:s "")))
                                               ((= (ch j) 34) (product (#:end (+ j 1)) (#:s (apply string-append (reverse out)))))
                                               ((= (ch j) 92)
                                                (scan (+ j 2) (cons (cond ((= (ch (+ j 1)) 110) "\n") ((>= (+ j 1) n) "") (else (substring text (+ j 1) (+ j 2)))) out)))
                                               (else (scan (+ j 1) (cons (substring text j (+ j 1)) out)))))))
                                (if (< (extract r #:end) 0) (begin (fail! "a string is not closed" at) (set pos n) (mk "error" "" 0 nil))
                                    (begin (set pos (extract r #:end)) (mk "T" (extract r #:s) at nil)))))
                             (else
                              (let* ((end (loop to spin ((j int at)) int (if (delim? (ch j)) j (to (+ j 1)))))
                                     (s (substring text at end))
                                     (from (if (and (= c 45) (> (- end at) 1)) (+ at 1) at))
                                     (number (loop all spin ((j int from)) bool
                                               (cond ((>= j end) #t) ((and (>= (ch j) 48) (<= (ch j) 57)) (all (+ j 1))) (else #f)))))
                                (begin
                                  (set pos end)
                                  (if number
                                      (let ((v (loop val spin ((j int from) (v int 0)) int (if (>= j end) v (val (+ j 1) (+ (* v 10) (- (ch j) 48)))))))
                                        (mk "N" "" (if (= from at) v (- 0 v)) nil))
                                      (mk "S" s at nil))))))))))
               (seq (subr read-eff (int int) nodes)
                 (lambda (close opened)
                   (begin
                     (skip)
                     (cond ((not (string=? (get wrong) "")) nil)
                           ((>= (get pos) n) (begin (fail! "a bracket is not closed" opened) nil))
                           ((= (ch (get pos)) close) (begin (set pos (+ (get pos) 1)) nil))
                           (else (let ((d (datum))) (cons d (seq close opened)))))))))
        (let ((all (loop top read-eff () nodes
                     (begin
                       (skip)
                       (if (or (>= (get pos) n) (not (string=? (get wrong) ""))) nil
                           (let ((d (datum))) (cons d (top))))))))
          (if (string=? (get wrong) "") all
              (append all (list (mk "error" (get wrong) (get wrong-at) nil))))))))))

"The statements of `text`, a program in alibi's notation. If something is
wrong, the last is of kind `error`, its string saying what and its number
where (a character of the text: the form it is in), and nothing after it
is read."
(define* read-program (subr read-eff (string) nodes)
  (lambda (text)
    (let* ((wrong (the (ref string @al) (new "")))
           (fail! (lambda ((why string)) (if (string=? (get wrong) "") (set wrong why) #u)))
           (bad (mk "error" "" 0 nil))
           (sym? (lambda ((d node) (s string)) (and (kind? d "S") (string=? (extract d #:s) s))))
           ;; whether d is a list that begins with the symbol s
           (form? (lambda ((d node) (s string))
                    (and (kind? d "L") (pair? (extract d #:kids)) (kind? (car (extract d #:kids)) "S") (string=? (extract (car (extract d #:kids)) #:s) s))))
           (head-of (lambda ((d node)) (if (and (kind? d "L") (pair? (extract d #:kids)) (kind? (car (extract d #:kids)) "S")) (extract (car (extract d #:kids)) #:s) "")))
           (rel? (lambda ((s string)) (or (string=? s "=") (string=? s "!=") (string=? s "<") (string=? s "<=") (string=? s ">") (string=? s ">="))))
           (agg-name? (lambda ((s string)) (or (string=? s "count") (string=? s "sum") (string=? s "sum+") (string=? s "min") (string=? s "max"))))
           ;; a sign, with one more `not` before it (`not not not` is `not`)
           (bump (lambda ((x node))
                   (cond ((kind? x "true") (mk "false" "" 0 nil))
                         ((kind? x "false") (mk "true" "" 0 nil))
                         ((kind? x "error") x)
                         (else (mk (extract x #:k) (extract x #:s) (if (= (extract x #:n) 1) 2 1) (extract x #:kids)))))))
      (letrec
          ((term (subr read-eff (node) node)
             (lambda (d)
               (let ((k (extract d #:k)))
                 (cond ((string=? k "N") (mk "num" "" (extract d #:n) nil))
                       ((string=? k "T") (mk "str" (extract d #:s) 0 nil))
                       ((string=? k "V") (mk "tuple" "" 0 (terms (extract d #:kids))))
                       ((string=? k "S")
                        (let ((s (extract d #:s)))
                          (cond ((string=? s "_") (mk "anon" "" 0 nil))
                                ((string=? s "#inf") (mk "inf" "" 0 nil))
                                ((string=? s "#sup") (mk "sup" "" 0 nil))
                                ((and (> (string-length s) 2) (char=? (string-ref s 0) #\#) (char=? (string-ref s 1) #\:))
                                 (mk "fun" (substring s 2 (string-length s)) 0 nil))
                                ((char=? (string-ref s 0) #\#) (begin (fail! (string-append "what is `" s "`?")) bad))
                                (else (mk "var" s 0 nil)))))
                       ((string=? (head-of d) "") (begin (fail! "a term was expected: a list must begin with a name") bad))
                       (else
                        (let* ((op (head-of d)) (ds (cdr (extract d #:kids))) (count (length ds))
                               ;; (op a b c) is ((a op b) op c)
                               (fold (lambda ((o string) (as nodes))
                                       (if (null? as) (begin (fail! (string-append "`" op "` needs something to work on")) bad)
                                           (loop go spin ((acc node (car as)) (l nodes (cdr as))) node
                                             (if (null? l) acc (go (mk "bin" o 0 (list acc (car l))) (cdr l))))))))
                          (cond ((agg-name? op)
                                 (begin (fail! (string-append "(" op " ...) is an aggregate, and stands only as one side of a comparison in a body or a head; a function of that name is (call " op " ...)")) bad))
                                ((string=? op "call")
                                 (if (and (pair? ds) (kind? (car ds) "S")) (mk "fun" (extract (car ds) #:s) 0 (terms (cdr ds)))
                                     (begin (fail! "(call name term ...) was expected") bad)))
                                ((string=? op "..") (if (= count 2) (mk "range" "" 0 (terms ds)) (begin (fail! "(.. from to) was expected") bad)))
                                ((string=? op "each") (mk "pool" "" 0 (terms ds)))
                                ((string=? op "-") (if (= count 1) (mk "un" "-" 0 (terms ds)) (fold "-" (terms ds))))
                                ((string=? op "abs") (if (= count 1) (mk "un" "|" 0 (terms ds)) (begin (fail! "(abs term) was expected") bad)))
                                ((string=? op "bitnot") (if (= count 1) (mk "un" "~" 0 (terms ds)) (begin (fail! "(bitnot term) was expected") bad)))
                                ((or (string=? op "+") (string=? op "*") (string=? op "/") (string=? op "**")) (fold op (terms ds)))
                                ((string=? op "mod") (fold "\\" (terms ds)))
                                ((string=? op "bitand") (fold "&" (terms ds)))
                                ((string=? op "bitor") (fold "?" (terms ds)))
                                ((string=? op "bitxor") (fold "^" (terms ds)))
                                (else (mk "fun" op 0 (terms ds))))))))))
           (terms (subr read-eff (nodes) nodes)
             (lambda (ds) (if (null? ds) nil (let ((t (term (car ds)))) (cons t (terms (cdr ds)))))))
           (atom (subr read-eff (node) node)
             (lambda (d)
               (let ((a (term->atom (term d))))
                 (cond ((kind? a "atom") a)
                       ((kind? d "S") (begin (fail! (string-append "an atom was expected: `" (extract d #:s) "` is a variable (the atom of no arguments is (" (extract d #:s) "))")) bad))
                       (else (begin (fail! "an atom was expected") bad))))))
           ;; The sides and the comparisons of (op a b ...) or (chain a op b op ...): `ops` has one less than `sides`.
           (compared (subr read-eff (node) (productof (#:sides nodes) (#:ops (listof string acyclic))))
             (lambda (d)
               (let ((ds (cdr (extract d #:kids))))
                 (if (string=? (head-of d) "chain")
                     (loop go read-eff ((l nodes ds) (sides nodes nil) (ops (listof string acyclic) nil)) (productof (#:sides nodes) (#:ops (listof string acyclic)))
                       (cond ((null? l) (begin (fail! "(chain term op term ...) was expected") (product (#:sides nil) (#:ops nil))))
                             ((null? (cdr l)) (product (#:sides (reverse (cons (car l) sides))) (#:ops (reverse ops))))
                             ((and (kind? (car (cdr l)) "S") (rel? (extract (car (cdr l)) #:s)))
                              (go (cdr (cdr l)) (cons (car l) sides) (cons (extract (car (cdr l)) #:s) ops)))
                             (else (begin (fail! "in (chain ...), a comparison was expected between terms") (product (#:sides nil) (#:ops nil))))))
                     (product (#:sides ds)
                              (#:ops (map-each spin (l nodes (if (null? ds) nil (cdr ds))) (listof string acyclic) (head-of d))))))))
           ;; A comparison of terms alone.
           (relation (subr read-eff (node) node)
             (lambda (d)
               (let* ((c (compared d)) (sides (extract c #:sides)) (ops (extract c #:ops)))
                 (if (or (null? sides) (null? ops)) (begin (fail! "a comparison needs two sides") bad)
                     (mk "rel" "" 0
                         (cons (term (car sides))
                               (loop go read-eff ((l nodes (cdr sides)) (o (listof string acyclic) ops)) nodes
                                 (if (null? l) nil (let ((t (term (car l)))) (cons (mk "link" (car o) 0 (list t)) (go (cdr l) (cdr o))))))))))))
           (literal (subr read-eff (node) node)
             (lambda (d)
               (cond ((sym? d "#true") (mk "true" "" 0 nil))
                     ((sym? d "#false") (mk "false" "" 0 nil))
                     ((form? d "not")
                      (if (and (pair? (cdr (extract d #:kids))) (null? (cdr (cdr (extract d #:kids))))) (bump (literal (car (cdr (extract d #:kids)))))
                          (begin (fail! "(not literal) was expected") bad)))
                     ((or (rel? (head-of d)) (string=? (head-of d) "chain")) (relation d))
                     (else (let ((a (atom d))) (if (kind? a "atom") (mk "pred" "" 0 (list a)) bad))))))
           (literals (subr read-eff (nodes) nodes)
             (lambda (ds) (if (null? ds) nil (let ((l (literal (car ds)))) (cons l (literals (cdr ds)))))))
           ;; The bounds of a comparison one of whose sides (the `at`th) is an aggregate or a choice: `lo` and `hi` nodes.
           (bounds (subr read-eff (nodes (listof string acyclic) int) nodes)
             (lambda (sides ops at)
               (let ((count (length sides)))
                 (if (or (> at 1) (> count (+ at 2))) (begin (fail! "an aggregate takes one bound before it and one after") nil)
                     (append (if (= at 1) (list (mk "lo" (car ops) 0 (list (term (car sides))))) nil)
                             (if (= count (+ at 2))
                                 (list (mk "hi" (if (= at 1) (car (cdr ops)) (car ops)) 0 (list (term (if (= at 1) (car (cdr (cdr sides))) (car (cdr sides)))))))
                                 nil))))))
           ;; Which side of a comparison is (name ...) for a name `which?` takes: -1 if none.
           (special-side (subr read-eff (nodes bool) int)
             (lambda (sides head)
               (loop go spin ((l nodes sides) (i int 0)) int
                 (cond ((null? l) -1)
                       ((or (agg-name? (head-of (car l))) (and head (string=? (head-of (car l)) "choose"))) i)
                       (else (go (cdr l) (+ i 1)))))))
           ;; A body's aggregate (#f E ...), with these bounds.
           (aggregate (subr read-eff (node nodes) node)
             (lambda (d bs)
               (let* ((f (head-of d))
                      (es (cdr (extract d #:kids)))
                      (tuple? (lambda ((e node)) (or (kind? e "V") (and (form? e "for") (pair? (cdr (extract e #:kids))) (kind? (car (cdr (extract e #:kids))) "V")))))
                      (tuples (loop all spin ((l nodes es)) bool (cond ((null? l) #t) ((tuple? (car l)) (all (cdr l))) (else #f))))
                      (none (loop all spin ((l nodes es)) bool (cond ((null? l) #t) ((tuple? (car l)) #f) (else (all (cdr l)))))))
                 (cond (tuples
                        (mk "agg" f 0
                            (append bs (loop each read-eff ((l nodes es)) nodes
                                         (if (null? l) nil
                                             (let* ((e (car l))
                                                    (v (if (kind? e "V") e (car (cdr (extract e #:kids)))))
                                                    (cs (if (kind? e "V") nil (cdr (cdr (extract e #:kids)))))
                                                    (one (mk "elem" "" 0 (list (mk "tuple" "" 0 (terms (extract v #:kids))) (mk "cond" "" 0 (literals cs))))))
                                               (cons one (each (cdr l)))))))))
                       ((and none (string=? f "count"))
                        ;; the set { L : C; ... }
                        (mk "agg" "" 0
                            (append bs (loop each read-eff ((l nodes es)) nodes
                                         (if (null? l) nil
                                             (let* ((e (car l))
                                                    (one (if (form? e "for") (mk "cond" "" 0 (literals (cdr (extract e #:kids)))) (mk "cond" "" 0 (list (literal e))))))
                                               (cons one (each (cdr l)))))))))
                       (else (begin (fail! "an aggregate's elements are (for [term ...] literal ...); for count they may all be literals instead") bad))))))
           ;; One thing of a body.
           (body-item (subr read-eff (node) node)
             (lambda (d)
               (cond ((form? d "for")
                      (if (null? (cdr (extract d #:kids))) (begin (fail! "(for literal condition ...) was expected") bad)
                          (mk "cond" "" 0 (literals (cdr (extract d #:kids))))))
                     ((form? d "not")
                      (if (and (pair? (cdr (extract d #:kids))) (null? (cdr (cdr (extract d #:kids)))))
                          (let ((x (body-item (car (cdr (extract d #:kids))))))
                            (if (kind? x "cond") (begin (fail! "`not` of a (for ...) is not taken") bad) (bump x)))
                          (begin (fail! "(not literal) was expected") bad)))
                     ((or (rel? (head-of d)) (string=? (head-of d) "chain"))
                      (let* ((c (compared d)) (at (special-side (extract c #:sides) #f)))
                        (if (< at 0) (relation d)
                            (aggregate (loop nth spin ((l nodes (extract c #:sides)) (i int at)) node (if (= i 0) (car l) (nth (cdr l) (- i 1))))
                                       (bounds (extract c #:sides) (extract c #:ops) at)))))
                     ((agg-name? (head-of d)) (begin (fail! "an aggregate is compared with something: (>= (count ...) 2)") bad))
                     (else (literal d)))))
           (body (subr read-eff (nodes) nodes)
             (lambda (ds) (if (null? ds) nil (let ((b (body-item (car ds)))) (cons b (body (cdr ds)))))))
           ;; A head's (choose H ...) or (#f (for [t ...] L C ...) ...), with these bounds.
           (chosen (subr read-eff (node nodes) node)
             (lambda (d bs)
               (let ((es (cdr (extract d #:kids))))
                 (if (string=? (head-of d) "choose")
                     (mk "choice" "" 0
                         (append bs (loop each read-eff ((l nodes es)) nodes
                                      (if (null? l) nil
                                          (let* ((e (car l))
                                                 (one (if (form? e "for") (mk "cond" "" 0 (literals (cdr (extract e #:kids)))) (mk "cond" "" 0 (list (literal e))))))
                                            (cons one (each (cdr l))))))))
                     (mk "hagg" (head-of d) 0
                         (append bs (loop each read-eff ((l nodes es)) nodes
                                      (if (null? l) nil
                                          (let ((e (car l)))
                                            (if (and (form? e "for") (pair? (cdr (extract e #:kids))) (kind? (car (cdr (extract e #:kids))) "V") (pair? (cdr (cdr (extract e #:kids)))))
                                                (let* ((ps (cdr (extract e #:kids)))
                                                       (one (mk "helem" "" 0 (list (mk "tuple" "" 0 (terms (extract (car ps) #:kids)))
                                                                                   (literal (car (cdr ps)))
                                                                                   (mk "cond" "" 0 (literals (cdr (cdr ps))))))))
                                                  (cons one (each (cdr l))))
                                                (begin (fail! "a head aggregate's elements are (for [term ...] atom condition ...)") nil)))))))))))
           (head (subr read-eff (node) node)
             (lambda (d)
               (cond ((form? d "or")
                      (mk "disj" "" 0
                          (loop each read-eff ((l nodes (cdr (extract d #:kids)))) nodes
                            (if (null? l) nil
                                (let* ((e (car l))
                                       (one (if (form? e "for") (mk "cond" "" 0 (literals (cdr (extract e #:kids)))) (mk "cond" "" 0 (list (literal e))))))
                                  (cons one (each (cdr l))))))))
                     ((or (string=? (head-of d) "choose") (agg-name? (head-of d))) (chosen d nil))
                     ((or (rel? (head-of d)) (string=? (head-of d) "chain"))
                      (let* ((c (compared d)) (at (special-side (extract c #:sides) #t)))
                        (if (< at 0) (mk "disj" "" 0 (list (mk "cond" "" 0 (list (relation d)))))
                            (chosen (loop nth spin ((l nodes (extract c #:sides)) (i int at)) node (if (= i 0) (car l) (nth (cdr l) (- i 1))))
                                    (bounds (extract c #:sides) (extract c #:ops) at)))))
                     (else (mk "disj" "" 0 (list (mk "cond" "" 0 (list (literal d)))))))))
           ;; name and arity of (show name n), (project name n): a node of this kind, or bad.
           (signature (subr read-eff (string nodes) node)
             (lambda (kind ds)
               (cond ((and (pair? ds) (pair? (cdr ds)) (null? (cdr (cdr ds))) (kind? (car ds) "S") (kind? (car (cdr ds)) "N"))
                      (mk kind (extract (car ds) #:s) (extract (car (cdr ds)) #:n) nil))
                     ((and (pair? ds) (pair? (cdr ds)) (null? (cdr (cdr ds))) (form? (car ds) "-") (kind? (car (cdr ds)) "N")
                           (pair? (cdr (extract (car ds) #:kids))) (kind? (car (cdr (extract (car ds) #:kids))) "S"))
                      (mk kind (extract (car (cdr (extract (car ds) #:kids))) #:s) (extract (car (cdr ds)) #:n) (list (mk "neg" "" 0 nil))))
                     (else (begin (fail! (string-append "name and number of arguments were expected")) bad)))))
           (statement (subr read-eff (node) node)
             (lambda (d)
               (let ((op (head-of d)) (ds (if (kind? d "L") (cdr (extract d #:kids)) nil)))
                 (cond ((string=? op ":-")
                        (if (null? ds) (begin (fail! "(:- head body ...) was expected") bad)
                            (let ((h (head (car ds)))) (mk "rule" "" 0 (list h (mk "body" "" 0 (body (cdr ds))))))))
                       ((string=? op "never") (mk "rule" "" 0 (list (mk "disj" "" 0 nil) (mk "body" "" 0 (body ds)))))
                       ((string=? op "const")
                        (if (and (pair? ds) (pair? (cdr ds)) (kind? (car ds) "S")) (mk "const" (extract (car ds) #:s) 0 (list (term (car (cdr ds)))))
                            (begin (fail! "(const name term) was expected") bad)))
                       ((string=? op "show") (if (null? ds) (mk "shownothing" "" 0 nil) (signature "showsig" ds)))
                       ((string=? op "project") (signature "project" ds))
                       ((string=? op "show-term")
                        (if (null? ds) (begin (fail! "(show-term term body ...) was expected") bad)
                            (let ((t (term (car ds)))) (mk "showterm" "" 0 (list t (mk "body" "" 0 (body (cdr ds))))))))
                       ((string=? op "external")
                        (if (null? ds) (begin (fail! "(external atom body ...) was expected") bad)
                            (let ((a (atom (car ds)))) (mk "external" "" 0 (list a (mk "body" "" 0 (body (cdr ds))))))))
                       ((string=? op "include")
                        (cond ((and (pair? ds) (kind? (car ds) "T")) (mk "include" (extract (car ds) #:s) 0 nil))
                              ((and (pair? ds) (kind? (car ds) "S")) (mk "sysinclude" (extract (car ds) #:s) 0 nil))
                              (else (begin (fail! "(include \"file\") or (include incmode) was expected") bad))))
                       ((string=? op "program")
                        (if (and (pair? ds) (kind? (car ds) "S")) (mk "program" (extract (car ds) #:s) 0 (terms (cdr ds)))
                            (begin (fail! "(program name parameter ...) was expected") bad)))
                       ((or (string=? op "minimize") (string=? op "maximize"))
                        (mk "minimize" "" (if (string=? op "maximize") 1 0)
                            (loop each read-eff ((l nodes ds)) nodes
                              (if (null? l) nil
                                  (let* ((e (car l))
                                         (v (cond ((kind? e "V") e) ((and (form? e "for") (pair? (cdr (extract e #:kids)))) (car (cdr (extract e #:kids)))) (else bad))))
                                    (if (or (not (kind? v "V")) (null? (extract v #:kids)))
                                        (begin (fail! "what costs is (for [weight term ...] body ...)") nil)
                                        (let* ((w (car (extract v #:kids)))
                                               (prio (form? w "@"))
                                               (wt (if prio (if (= (length (extract w #:kids)) 3) (term (car (cdr (extract w #:kids)))) (begin (fail! "(@ weight priority) was expected") bad)) (term w)))
                                               (pt (if (and prio (= (length (extract w #:kids)) 3)) (term (car (cdr (cdr (extract w #:kids))))) (mk "none" "" 0 nil)))
                                               (one (mk "melem" "" 0 (list (mk "weight" "" 0 (list wt pt (mk "tuple" "" 0 (terms (cdr (extract v #:kids))))))
                                                                           (mk "cond" "" 0 (if (kind? e "V") nil (body (cdr (cdr (extract e #:kids))))))))))
                                          (cons one (each (cdr l))))))))))
                       ((or (kind? d "L") (kind? d "S")) (let ((h (head d))) (mk "rule" "" 0 (list h (mk "body" "" 0 nil)))))
                       (else (begin (fail! "a statement was expected") bad)))))))
        (loop each read-eff ((l nodes (let* ((data (data-of text))
                                             ;; (what was wrong with the brackets is the last of the data)
                                             (broken (loop find spin ((d nodes data)) nodes
                                                       (cond ((null? d) nil) ((and (kind? (car d) "error") (not (string=? (extract (car d) #:s) ""))) (list (car d))) (else (find (cdr d)))))))
                                        (if (null? broken) data broken)))
                             (acc nodes nil)) nodes
          (cond ((null? l) (reverse acc))
                ((kind? (car l) "error") (reverse (cons (car l) acc)))
                (else
                 (let* ((at (extract (car l) #:n)) (s (statement (car l))))
                   (if (string=? (get wrong) "")
                       (each (cdr l) (cons (mk (extract s #:k) (extract s #:s) (extract s #:n) (append (extract s #:kids) (list (mk "at" "" at nil)))) acc))
                       (reverse (cons (mk "error" (get wrong) at nil) acc)))))))))))

;;; ------------------------------------------------------------ from clingo's notation to alibi's

(hide (define-type strs (listof string acyclic)))

;; The names that begin a form of the notation: a function or predicate so named is written (call name ...).
(hide (define* reserved? (subr pure (string) bool)
  (lambda (s)
    (or (string=? s "call") (string=? s "each") (string=? s "abs") (string=? s "mod") (string=? s "bitand") (string=? s "bitor")
        (string=? s "bitxor") (string=? s "bitnot") (string=? s "not") (string=? s "chain") (string=? s "for") (string=? s "or")
        (string=? s "choose") (string=? s "never") (string=? s "const") (string=? s "show") (string=? s "show-term")
        (string=? s "external") (string=? s "include") (string=? s "program") (string=? s "project") (string=? s "minimize")
        (string=? s "maximize") (string=? s "count") (string=? s "sum") (string=? s "sum+") (string=? s "min") (string=? s "max")))))

"A node of read-clingo's, written in alibi's notation. `as`: what it is
where it stands: 0 a term, 1 an atom, 2 a literal, 3 a thing of a body, 4
a head, 5 a statement, 6 an element of a body's aggregate, 7 of a head's
choice or disjunction, 8 a weight."
(define* in-alibi (subr spin (node int) string)
  (lambda (x as)
    (let* ((k (extract x #:k)) (s (extract x #:s)) (kids (extract x #:kids))
           ;; each of `l`, written as `as`, a space before it
           (each (lambda ((l nodes) (as int))
                   (apply string-append (loop go spin ((l nodes l)) strs (if (null? l) nil (cons " " (cons (in-alibi (car l) as) (go (cdr l)))))))))
           (not-at (lambda ((l nodes)) (loop go spin ((l nodes l)) nodes (cond ((null? l) nil) ((kind? (car l) "at") (go (cdr l))) (else (cons (car l) (go (cdr l))))))))
           (signed (lambda ((n int) (t string)) (cond ((= n 1) (string-append "(not " t ")")) ((= n 2) (string-append "(not (not " t "))")) (else t))))
           ;; a comparison with `middle` (an aggregate, a choice) between the bounds among `kids`
           (bounded (lambda ((middle string) (kids nodes))
                      (let ((lo (loop find spin ((l nodes kids)) nodes (cond ((null? l) nil) ((kind? (car l) "lo") (list (car l))) (else (find (cdr l))))))
                            (hi (loop find spin ((l nodes kids)) nodes (cond ((null? l) nil) ((kind? (car l) "hi") (list (car l))) (else (find (cdr l)))))))
                        (cond ((and (null? lo) (null? hi)) middle)
                              ((null? hi) (string-append "(" (extract (car lo) #:s) " " (in-alibi (part (car lo) 0) 0) " " middle ")"))
                              ((null? lo) (string-append "(" (extract (car hi) #:s) " " middle " " (in-alibi (part (car hi) 0) 0) ")"))
                              ((string=? (extract (car lo) #:s) (extract (car hi) #:s))
                               (string-append "(" (extract (car lo) #:s) " " (in-alibi (part (car lo) 0) 0) " " middle " " (in-alibi (part (car hi) 0) 0) ")"))
                              (else (string-append "(chain " (in-alibi (part (car lo) 0) 0) " " (extract (car lo) #:s) " " middle " " (extract (car hi) #:s) " "
                                                   (in-alibi (part (car hi) 0) 0) ")"))))))
           (elements (lambda ((kids nodes) (as int))
                       (apply string-append
                              (loop go spin ((l nodes kids)) strs
                                (cond ((null? l) nil)
                                      ((or (kind? (car l) "lo") (kind? (car l) "hi")) (go (cdr l)))
                                      (else (cons " " (cons (in-alibi (car l) as) (go (cdr l)))))))))))
      (cond
        ;; terms
        ((string=? k "num") (int->string (extract x #:n)))
        ((string=? k "str")
         (string-append "\""
                        (apply string-append
                               (loop go spin ((i int (- (string-length s) 1)) (acc strs nil)) strs
                                 (if (< i 0) acc
                                     (let ((c (string-ref s i)))
                                       (go (- i 1) (cons (cond ((char=? c #\") "\\\"") ((char=? c #\\) "\\\\") ((char=? c #\newline) "\\n") (else (substring s i (+ i 1)))) acc))))))
                        "\""))
        ((string=? k "inf") "#inf")
        ((string=? k "sup") "#sup")
        ((string=? k "var") s)
        ((string=? k "anon") "_")
        ((string=? k "fun")
         (cond ((null? kids) (string-append "#:" s))
               ((reserved? s) (string-append "(call " s (each kids 0) ")"))
               (else (string-append "(" s (each kids 0) ")"))))
        ((string=? k "tuple") (string-append "[" (let ((t (each kids 0))) (if (string=? t "") "" (substring t 1 (string-length t)))) "]"))
        ((string=? k "bin")
         (string-append "(" (cond ((string=? s "\\") "mod") ((string=? s "&") "bitand") ((string=? s "?") "bitor") ((string=? s "^") "bitxor") (else s)) (each kids 0) ")"))
        ((string=? k "un") (string-append "(" (cond ((string=? s "~") "bitnot") ((string=? s "|") "abs") (else "-")) (each kids 0) ")"))
        ((string=? k "range") (string-append "(.." (each kids 0) ")"))
        ((string=? k "pool") (string-append "(each" (each kids 0) ")"))
        ((string=? k "ext") (string-append "(@" s (each kids 0) ")"))
        ;; an atom: one list of arguments, or several (a pool)
        ((string=? k "atom")
         (let* ((one (lambda ((args node))
                       (cond ((reserved? s) (string-append "(call " s (each (extract args #:kids) 0) ")"))
                             (else (string-append "(" s (each (extract args #:kids) 0) ")")))))
                (single (loop all spin ((l nodes kids)) bool
                          (cond ((null? l) #t) ((and (pair? (extract (car l) #:kids)) (null? (cdr (extract (car l) #:kids)))) (all (cdr l))) (else #f))))
                (t (cond ((null? (cdr kids)) (one (car kids)))
                         ;; p(a;b;c) is (p (each a b c))
                         ((and single (not (reserved? s)))
                          (string-append "(" s " (each"
                                         (apply string-append (loop go spin ((l nodes kids)) strs
                                                                (if (null? l) nil (cons " " (cons (in-alibi (car (extract (car l) #:kids)) 0) (go (cdr l)))))))
                                         "))"))
                         (else
                       (string-append "(each" (apply string-append (loop go spin ((l nodes kids)) strs (if (null? l) nil (cons " " (cons (one (car l)) (go (cdr l))))))) ")")))))
           (if (= (extract x #:n) 1) (string-append "(- " t ")") t)))
        ;; literals
        ((string=? k "true") "#true")
        ((string=? k "false") "#false")
        ((string=? k "pred") (signed (extract x #:n) (in-alibi (car kids) 1)))
        ((string=? k "rel")
         (let* ((first-op (extract (car (cdr kids)) #:s))
                (same (loop all spin ((l nodes (cdr kids))) bool (cond ((null? l) #t) ((string=? (extract (car l) #:s) first-op) (all (cdr l))) (else #f)))))
           (signed (extract x #:n)
                   (if same
                       (string-append "(" first-op " " (in-alibi (car kids) 0)
                                      (apply string-append (loop go spin ((l nodes (cdr kids))) strs (if (null? l) nil (cons " " (cons (in-alibi (part (car l) 0) 0) (go (cdr l)))))))
                                      ")")
                       (string-append "(chain " (in-alibi (car kids) 0)
                                      (apply string-append (loop go spin ((l nodes (cdr kids))) strs
                                                             (if (null? l) nil (cons " " (cons (extract (car l) #:s) (cons " " (cons (in-alibi (part (car l) 0) 0) (go (cdr l)))))))))
                                      ")")))))
        ;; in a body: an aggregate, or (as 3) a conditional literal; an aggregate's elements (as 6)
        ((string=? k "agg")
         (signed (extract x #:n) (bounded (string-append "(" (if (string=? s "") "count" s) (elements kids 6) ")") kids)))
        ((string=? k "elem")
         (let ((cs (extract (part x 1) #:kids)))
           (if (null? cs) (in-alibi (part x 0) 0) (string-append "(for " (in-alibi (part x 0) 0) (each cs 2) ")"))))
        ((string=? k "cond")
         ;; a literal and its condition: in a body, of a set, of a choice or a disjunction
         (if (and (null? (cdr kids)) (not (= as 3))) (in-alibi (car kids) 2)
             (string-append "(for " (in-alibi (car kids) 2) (each (cdr kids) 2) ")")))
        ;; heads
        ((string=? k "disj")
         (if (and (pair? kids) (null? (cdr kids)) (null? (cdr (extract (car kids) #:kids)))) (in-alibi (car kids) 7)
             (string-append "(or" (each kids 7) ")")))
        ((string=? k "choice") (bounded (string-append "(choose" (elements kids 7) ")") kids))
        ((string=? k "hagg") (bounded (string-append "(" s (elements kids 7) ")") kids))
        ((string=? k "helem") (string-append "(for " (in-alibi (part x 0) 0) " " (in-alibi (part x 1) 2) (each (extract (part x 2) #:kids) 2) ")"))
        ;; a weight: [w t ...], or [(@ w p) t ...]
        ((string=? k "weight")
         (string-append "[" (if (kind? (part x 1) "none") (in-alibi (part x 0) 0) (string-append "(@ " (in-alibi (part x 0) 0) " " (in-alibi (part x 1) 0) ")"))
                        (each (extract (part x 2) #:kids) 0) "]"))
        ((string=? k "melem")
         (let ((cs (extract (part x 1) #:kids)))
           (if (null? cs) (in-alibi (part x 0) 8) (string-append "(for " (in-alibi (part x 0) 8) (each cs 3) ")"))))
        ;; statements
        ((string=? k "rule")
         (let ((h (part x 0)) (b (extract (part x 1) #:kids)))
           (cond ((and (kind? h "disj") (null? (extract h #:kids))) (string-append "(never" (each b 3) ")"))
                 ((null? b) (in-alibi h 4))
                 (else (string-append "(:- " (in-alibi h 4) (each b 3) ")")))))
        ((string=? k "weak") (string-append "(minimize (for " (in-alibi (part x 1) 8) (each (extract (part x 0) #:kids) 3) "))"))
        ((string=? k "minimize") (string-append (if (= (extract x #:n) 1) "(maximize" "(minimize") (each (not-at kids) 8) ")"))
        ((string=? k "const") (string-append "(const " s " " (in-alibi (car kids) 0) ")"))
        ((string=? k "showsig")
         (string-append "(show " (if (kind? (car kids) "neg") (string-append "(- " s ")") s) " " (int->string (extract x #:n)) ")"))
        ((string=? k "shownothing") "(show)")
        ((string=? k "showterm") (string-append "(show-term " (in-alibi (part x 0) 0) (each (extract (part x 1) #:kids) 3) ")"))
        ((string=? k "external") (string-append "(external " (in-alibi (part x 0) 1) (each (extract (part x 1) #:kids) 3) ")"))
        ((string=? k "include")
         ;; (a file of clingo's notation, .lp, is one of alibi's, .alibi, when it too is brought over)
         (string-append "(include \"" (if (and (> (string-length s) 3) (string=? (substring s (- (string-length s) 3) (string-length s)) ".lp"))
                                          (string-append (substring s 0 (- (string-length s) 3)) ".alibi") s)
                        "\")"))
        ((string=? k "sysinclude") (string-append "(include " s ")"))
        ((string=? k "program") (string-append "(program " s (each (not-at kids) 0) ")"))
        ((string=? k "project") (string-append "(project " s " " (int->string (extract x #:n)) ")"))
        (else (string-append "#|" k "?|#"))))))

"A program in clingo's notation, in alibi's: each statement on a line, the
comments (and the empty lines) before it kept in their places. `others`:
names that are constants though this text does not say so (another file
of the program does, or the command line). If the text is not understood:
an empty string, and why."
(define* clingo-as-alibi (subr read-eff (string (listof string acyclic)) (productof (#:text string) (#:wrong string)))
  (lambda (text others)
    (let* ((n (string-length text))
           (ch (lambda ((i int)) (if (< i n) (char->integer (string-ref text i)) 0)))
           ;; the comments, each where it begins and as lines of alibi's; and "" for an empty line
           (notes (loop go spin ((i int 0) (acc (listof (productof (#:at int) (#:text string)) acyclic) nil)) (listof (productof (#:at int) (#:text string)) acyclic)
                    (cond ((>= i n) (reverse acc))
                          ((= (ch i) 34)
                           (go (loop skip spin ((j int (+ i 1))) int (cond ((>= j n) n) ((= (ch j) 92) (skip (+ j 2))) ((= (ch j) 34) (+ j 1)) (else (skip (+ j 1))))) acc))
                          ((and (= (ch i) 37) (= (ch (+ i 1)) 42))
                           (let ((end (loop skip spin ((j int (+ i 2)) (depth int 1)) int
                                        (cond ((>= j n) n)
                                              ((and (= (ch j) 37) (= (ch (+ j 1)) 42)) (skip (+ j 2) (+ depth 1)))
                                              ((and (= (ch j) 42) (= (ch (+ j 1)) 37)) (if (= depth 1) (+ j 2) (skip (+ j 2) (- depth 1))))
                                              (else (skip (+ j 1) depth))))))
                             (go end (cons (product (#:at i) (#:text (string-append "#|" (substring text (+ i 2) (max (+ i 2) (- end 2))) "|#"))) acc))))
                          ((= (ch i) 37)
                           (let ((end (loop skip spin ((j int i)) int (if (or (>= j n) (= (ch j) 10)) j (skip (+ j 1))))))
                             ;; % ... is ; ... (and %% is ;;)
                             (go end (cons (product (#:at i)
                                                    (#:text (string-append
                                                             (apply string-append (loop marks spin ((j int i)) strs (if (= (ch j) 37) (cons ";" (marks (+ j 1))) nil)))
                                                             (substring text (loop past spin ((j int i)) int (if (= (ch j) 37) (past (+ j 1)) j)) end))))
                                           acc))))
                          ;; a line with nothing on it
                          ((and (= (ch i) 10) (= (ch (+ i 1)) 10)) (go (+ i 1) (cons (product (#:at (+ i 1)) (#:text "")) acc)))
                          (else (go (+ i 1) acc)))))
           (parsed (read-clingo text))
           ;; The names given values in the file (constants, parts' parameters): bare in alibi's notation, as
           ;; variables are, so a variable is renamed if it would be one of them (X beside a constant x: x_).
           (given (loop go spin ((l nodes parsed) (acc strs others)) strs
                    (cond ((null? l) acc)
                          ((kind? (car l) "const") (go (cdr l) (cons (extract (car l) #:s) acc)))
                          ((kind? (car l) "program")
                           (go (cdr l) (loop ps spin ((k nodes (extract (car l) #:kids)) (acc strs acc)) strs
                                         (cond ((null? k) acc) ((kind? (car k) "fun") (ps (cdr k) (cons (extract (car k) #:s) acc))) (else (ps (cdr k) acc))))))
                          (else (go (cdr l) acc)))))
           (given? (lambda ((s string)) (loop in spin ((l strs given)) bool (cond ((null? l) #f) ((string=? (car l) s) #t) (else (in (cdr l)))))))
           (statements (letrec ((renamed (subr spin (node) node)
                                  (lambda (x)
                                    (cond ((kind? x "var")
                                           (let ((low (string-downcase (extract x #:s)))) (mk "var" (if (given? low) (string-append low "_") low) 0 nil)))
                                          ((and (kind? x "fun") (null? (extract x #:kids)) (given? (extract x #:s))) (mk "var" (extract x #:s) 0 nil))
                                          (else (mk (extract x #:k) (extract x #:s) (extract x #:n)
                                                    (map-each spin (l nodes (extract x #:kids)) nodes (renamed (car l)))))))))
                         (map-each spin (l nodes parsed) nodes (renamed (car l))))))
      (loop go read-eff ((l nodes statements) (ns (listof (productof (#:at int) (#:text string)) acyclic) notes) (out strs nil)) (productof (#:text string) (#:wrong string))
        (cond ((and (pair? l) (kind? (car l) "error")) (product (#:text "") (#:wrong (extract (car l) #:s))))
              ;; the notes before the next statement (all of them, at the end)
              ((and (pair? ns) (or (null? l)
                                   (< (extract (car ns) #:at)
                                      (loop find spin ((ks nodes (extract (car l) #:kids))) int
                                        (cond ((null? ks) 0) ((kind? (car ks) "at") (extract (car ks) #:n)) (else (find (cdr ks))))))))
               (go l (cdr ns) (cons "\n" (cons (extract (car ns) #:text) out))))
              ((null? l) (product (#:text (apply string-append (reverse out))) (#:wrong "")))
              (else (go (cdr l) ns (cons "\n" (cons (in-alibi (car l) 5) out)))))))))

"The variables of a statement that are in it once, but for those of
`known` (constants' names) and those that begin `_`: each is likely a
constant written without its `#:`, or a slip."
(define* once-only (subr spin (node (listof string acyclic)) (listof string acyclic))
  (lambda (statement known)
    (let* ((all (letrec ((names (subr spin (node (listof string acyclic)) (listof string acyclic))
                           (lambda (x acc)
                             (if (kind? x "var") (cons (extract x #:s) acc)
                                 (loop each spin ((l nodes (extract x #:kids)) (acc (listof string acyclic) acc)) (listof string acyclic)
                                   (if (null? l) acc (each (cdr l) (names (car l) acc))))))))
                  (names statement nil)))
           (count (lambda ((s string)) (loop go spin ((l (listof string acyclic) all) (n int 0)) int (cond ((null? l) n) ((string=? (car l) s) (go (cdr l) (+ n 1))) (else (go (cdr l) n))))))
           (in? (lambda ((s string) (l (listof string acyclic))) (loop go spin ((l (listof string acyclic) l)) bool (cond ((null? l) #f) ((string=? (car l) s) #t) (else (go (cdr l))))))))
      (loop go spin ((l (listof string acyclic) all) (acc (listof string acyclic) nil)) (listof string acyclic)
        (cond ((null? l) acc)
              ((or (> (count (car l)) 1) (in? (car l) known) (in? (car l) acc) (char=? (string-ref (car l) 0) #\_)) (go (cdr l) acc))
              (else (go (cdr l) (cons (car l) acc))))))))
