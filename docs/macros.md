# Macros in Heist's FX-26

Since Fixpt 5983942d, a module file can use the macros it defines
itself; since eed406e0, one with module parameters too. Heist uses a macro where it makes a file shorter: its uses must save more
characters than its definition costs. `tools/macros/` does the rewriting,
and keeps to that rule.

## The macros

| macro | stands for |
| --- | --- |
| `(loop go E ((x T init) …) R body)` | `(letrec ((go (subr E (T …) R) (lambda (x …) body))) (go init …))` |
| `(when c e …)` | `(if c (begin e …) #u)` |
| `(unless c e …)` | `(if c #u (begin e …))` |
| `(match e (pattern body) ...)` (`kit/match.fx`) | a datum against patterns in order: `,x` binds, a literal is itself, `(p . p)` a pair; so `((add ,a ,b) …)`, `((-> . ,cols) …)`. Import `(only match unquote)` |
| `(do-each E (l T list) body)` | `(loop go E ((l T list)) unit (if (null? l) #u (begin body (go (cdr l)))))`: `body` at each place of a list |
| `(map-each E (l T list) R body)` | `(loop go E ((l T list)) R (if (null? l) nil (cons body (go (cdr l)))))`: the list of `body`'s values |
| `(def-prim name min max (a) body)` | `(s7-prim! name min max (lambda ((a s7-values)) body))`, s7st only |

`loop` is a named loop, typed: its variables, each with its type and
first value, then the type of its result. The body calls `go` to loop
again.

**Where a file already uses a macro's name**, the file defines the macro
under another name: `loop` as `iterate`, `when` as `if-so`, `unless` as
`if-not`. Such a use might be a variable, a field or a tag (ratfink's
`rf-loop-at` has a field `loop`). `def-prim` is not called `prim`,
which is a tag of s7st's values. A name in quoted data does not count.

## Where they are defined

- **kit/macros.fx** defines `loop`, `iterate` (`loop` by another name),
  `when` and `unless`, each with its signature written (its contract:
  `loop`'s facts innermost scope first). Every module file imports the
  ones it uses, in a `hide` so that it does not give them on:

  ```scheme
  ;; Macros: kit's (docs/macros.md).
  (hide (define kit-macros (load-module "../kit/macros.fx"))
        (import-with-syntax kit-macros (only loop unless)))
  ```

  (`kit/lists.fx`'s says `"macros.fx"`.) A module file can since Fixpt
  6e8aa8a4; files with module parameters, and kit's own, since 7d5ab26d
  (`docs/requests/fixpt-macro-imports.md`). One macro is still a file's
  own: `ratfink/eval.fx`'s `if-so`, `when` by another name, as `havoc!`
  has a parameter `when`, which, since Fixpt 272aebcf, shadows the macro.
- **s7st and the CFA** are programs whose files share a top level, so
  `s7st/value.fx`, first in both, imports kit's for all of them, as
  `s7-kit-macros` (s7st's names begin `s7-`). They use `iterate`, since
  three of s7st's files have a variable `loop`. A program's
  `import-with-syntax` reads its path from the program's directory since
  Fixpt e5a55c09 (`should-work.md` §13); before, from the current one.

`tools/macros/rewrite.py` counts a file's kit import as defining what it
names, and adds a macro it needs to the import's `only`.

## `match`

`kit/match.fx` (2026-11-30) is Fixpt's typed `match` (its TODO §319: a
syntax type for patterns, `,x` a binder the signature gives to the
clause's body), as it came: until Fixpt 2d2d34d5 compiled `(equal? x
'sym)` as `eq?` it compared a pattern's symbol by `symbol=?` first
(`docs/fx26-surprises.md`, entry 38). It is in a file of its own because
it defines `unquote` as a mark, which an importer must take with it
(entry 37).

**It does not yet meet the rule above.** Its definition is some 1,200
characters. Its first uses, three places in `casing/model.fx` that ask
whether a datum is headed `->` or `col`, are 6 characters shorter in all,
and the import costs 116. It is there because it was offered and to find
out what it costs to run (nothing: a dispatch of thirty clauses takes
0.34 s where the chain of `string=?` takes 0.32 s). Where it would pay
is casing's dispatches on a form's head (95 arms of `(string=? h "…")`,
35 `(nth d N)`), written as `((if ,c ,a ,b) …)`; not done: an arm then
checks its form's length where today `nth` fails or the rest is ignored,
so what a malformed model is told would change, arm by arm.

## Records

`kit/records.fx` copies a record with some fields changed:
`(product-with e (f ...) (g v) ...)`, an explicit-renaming macro with a
contract (a field given that the record lacks is refused where the use is
expanded), and `define-updater`, which defines a record type's updater in
one line. Since Fixpt e5a55c09 a module file can use it (before, it was
refused: `docs/requests/fixpt-macro-imports-2.md`, item 1):

```scheme
(hide (define kit-records (load-module "../kit/records.fx"))
      (import-with-syntax kit-records (only define-updater)))
(define-updater settings-but (instances count limit symmetry check))
```

so that `(settings-but s (count #t))` is `s` but for its `count`. A
procedural macro cost a program about 15 ms once, when it loaded
(`docs/requests/should-work.md` §23), so these are not in `kit/macros.fx`,
which every program loads. Since Fixpt 5926600e it is 4 ms from `.fasl`s
(`docs/fx26-surprises.md`, entry 23), so that reason is gone; they have
not been moved.

`tools/macros/updaters.py [--write] FILE…` finds the `product`s that copy
most of their fields from one variable, and rewrites a type's where its
uses save more than its updater costs, and a file only where it saves at
least 200 characters. On Fixpt 7d5ab26d: `casing/model.fx` (`model-but`,
`scope-but`, `settings-but`, `ctx-but`; 1,847 characters),
`editor/buffer.fx` (`buffer-but`, `search-state-but`, `snapshot-but`,
`undo-entry-but`; 2,019) and `ratfink/main.fx` (`check-options-but`, its 9
option setters; 1,991). On Fixpt e5a55c09, with `define-updater`:
`editor/frame.fx` (`frame-but`, `isearch-but`, `minibuffer-but`,
`window-but`; 346); no other file saves 200.

**Reading fields: `let-fields`** (kit/macros.fx, 2026-11-27, Fixpt's
suggestion). `(let-fields e ((x #:k) ...) body)` is `(let ((p e)) (let
((x (extract p #:k)) ...) body))`: `e` once, each field a name. Its
contract binds the `x`s in `body` only, each `k` a label. Tested by
kit/tests/macros-test.fx (once, in order, its own `p` hygienic).

Used wherever a variable is read by `extract` twice or more in the scope
that binds it: 971 `let-fields`, `extract`s from 5,331 to 2,080, by
`bin/fx26-let-fields` (each around the binding form's body; a chain's
first step a read; never `(car l)` or a call, whose reads may sit behind
a guard). What it learnt: the rewriter must know which macros bind
names (`loop`, `define-frame-command`, …) and leave a group in an
unknown one alone; nested groups must not bind one name, or the inner
captures the outer's reads (the first run broke s7st's `syntax-rules`
and the editor so); and Fixpt's expander refuses some names as a
macro's binder that `let` takes (`fields`, `prompt`, `pure`, …,
`RESERVED`), and a variable of an effect's name (`read`) as an `expr`.
Left alone: one group in ratfink/eval.fx (a field's narrower array type
lost through the binding), and combo/rat.fx (ratfink reads it, and its
reader takes no typed `macro`). Not yet: paths for chains, which wait
on `fixpt-nested-repetition.md`.

## The editor's commands

`editor/frame.fx` defines `define-frame-command` and `frame-lambda`:

```scheme
(define-frame-command (listing-visit (other bool)) (fr f)
  body)
;; is
(define* listing-visit (subr pure (bool) frame-action)
  (lambda (other)
    (lambda ((fr (actor frame)) (f frame))
      body)))
```

and `(frame-lambda (fr f) body)` is `(lambda ((fr (actor frame)) (f
frame)) body)`. `editor/buffer.fx` defines `define-buffer-command` and
`define-buffer-msg`, the same of `(b)` with `(lambda ((b buffer)) body)`
inside, of result `command` and `(msg buffer)`. They are those files', not
kit's, because their templates name the files' types. The files after
them import them from their module parameters, which Fixpt allows since
e5a55c09, in a `hide`:

```scheme
(hide (import-with-syntax m-buffer (only define-buffer-command define-buffer-msg)))
(hide (import-with-syntax m-frame (only define-frame-command frame-lambda)))
```

The pair `(fr f)` is one rib, so `define-frame-command`'s and
`frame-lambda`'s contracts name it with a `letrec-shape` node
(`should-work.md` §1). `tools/macros/commands.py [--write] FILE…` rewrote
58 frame commands and 20 other lambdas in 9 files (5,865 characters), and
57 buffer commands in 6 (3,472). It leaves alone a command with an FX-26
keyword among its names (`frame.fx`'s `save-buffer-to` has a parameter
`self`), and `frame.fx`'s 4 buffer commands: a file whose own macros later
files import can't import from a parameter itself
(`fixpt-macro-imports-2.md`, item 4). The editor's resolver and
highlighter know all four forms, so go-to-definition and the definitions
index still find the commands.

## s7st's `want`

`s7st/prims.fx` defines `want`, a tag check that fails with `s7-wrong`:

```scheme
(want "car" pair p (car a) "a pair" (sum ok (get (extract p car))))
;; is
(tagcase (car a) (pair p (sum ok (get (extract p car)))) (else y (s7-wrong "car" "a pair" y)))
```

It is explicit-renaming, as `syntax-rules` still refuses a tag a use
gives (`should-work.md` §5, rechecked on Fixpt e5a55c09).
`tools/macros/want.py [--write] FILE…` rewrote 106 sites in `prims.fx`,
`table.fx` and `machine.fx`, saving 5,940 characters.

Its cost, on s7st's start-up without its dump (`fixpt run` of the program,
median of interleaved runs): the macro defined and unused, nothing; one
use, about 40 ms; all 106, about 65–80 ms (0.62 → 0.70 s). From the dump,
as `bin/s7st` and the editor run it, nothing (0.05 s either way).

## What is not rewritten, and why

- **A use with an FX-26 keyword alone as one of its parts**, other than
  a loop's name: a loop variable named `region`, or `fields` as a first
  value or as `when`'s test. Fixpt eed406e0 refuses these
  (`docs/requests/bench/macros/keyword-args.fx`), though it takes a
  keyword inside a part's list, and plain code may bind it.
- **A loop whose name is used as other than a call** in its body, such
  as a label.
- **A form with a comment in a part the rewrite drops.**
- **A loop that isn't called at once**, with its variables' first values:
  `(letrec ((go …)) (begin (go 0) …))` stays a `letrec`.

## The tools

```
python3 tools/macros/survey.py                 # what could be rewritten, per file
python3 tools/macros/rewrite.py FILE…          # module files: what it would do
python3 tools/macros/rewrite.py --write FILE…  # … and do it
python3 tools/macros/rewrite.py --write --program $(for f in $(cat s7st/program) main.fx; do echo s7st/$f; done) \
                                                  $(for f in $(cat cfa/program); do echo cfa/$f; done)
python3 tools/macros/prims.py --write …        # s7st's registrations, the same files
```

Saved: 50,891 characters on Fixpt 5983942d (module files without
parameters, s7st and the CFA), and 47,980 more on eed406e0 (43 files
with module parameters, and uses that name a keyword), 98,871 in all.

A file or program that defines some of these macros already has its
remaining uses rewritten with them, and the others' definitions added
after its last `define-syntax` if they pay. A macro's own definition is
never rewritten.

The rewrite keeps every kept part's text as written (comments, strings,
line breaks), shifting the lines of each part as its start moves. After a rewrite:
`bin/heist-compile --force all`, then the tests both ways.
