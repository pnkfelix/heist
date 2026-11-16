# Request to Fixpt: macros, as Heist found them

Status: open. 1(a) done in Fixpt 5983942d (2026-11-11) for module files
without module parameters, and in eed406e0 (2026-11-11) for those with
them; 1(b) refused cleanly, the panic gone; a file of macros alone
imported; item 6's keywords in part (below); item 3's literals, with
a signature written, in f9001a3d (2026-11-16). Drafted
2026-11-09 by Heist, against Fixpt 07b0d743. While
surveying where Heist's FX-26 code could use macros, we wrote macros for
it and probed what the macro system can and cannot do. These are the
problems we hit, most important first. Each has a repro in
`bench/macros/` (run with `fixpt run FILE`, or `fixpt run main.fx` in
the directory), whose header comment gives the output on 07b0d743.
`bench/macros/works.fx` shows what already works.

## 1. A module file cannot use macros at all (blocking)

Heist has 7 subsystems:
- **s7st and cfa** are each one program whose files `fixpt run` reads in
  order. Their files share a top level, so macros already work in them,
  including across files and through `compile-file --program`.
- **The other 5** (editor, combo, ratfink, casing, kit) are module files,
  loaded with `load-module`, most with `module-parameters`. That is 28k
  of Heist's 38k lines of FX-26, not counting tests.

A module file cannot use a macro by any of the three routes we tried:

| route | repro | refusal |
| --- | --- | --- |
| a macro the file defines itself | `module-own/` | `` `twice` is a macro of this file: one is used where its file is imported (`import-with-syntax`), not in its file, for now ``; **works since 5983942d** |
| a macro imported from another file | `module-import/` | `` unbound variable `import-with-syntax` ``; **since 5983942d, a panic** (below) |
| a macro the loading program defines | `module-toplevel/` | `` unbound variable `twice` `` |

The third is expected, since a module file is read against the standard
environment. We list it so that you know we tried it.

What we ask, in order of value to us:
- **(a) A file's own macros, used in the file after they are defined.**
  This alone would make every candidate below usable everywhere.
- **(b) `import-with-syntax` in a module file.** Then shared macros could
  live in kit, which has no module parameters, so it meets
  `import-with-syntax`'s condition already.
- **(c) Later, `import-with-syntax` of a file with module parameters.**
  Most of Heist's files have them.

**On 5983942d** (2026-11-11): (a) works (`module-own/` prints `10`).
`import-with-syntax` in a module file now panics, where it was refused:
`parse.rs:1971:21: index out of bounds: the len is 0 but the index is 0`,
the `items[0]` of `parse_exp`'s empty list. It does so whether or not the
file uses the macro, and whether or not the imported file defines a
value besides. Until (b), a refusal would do. Separately, a program's
`import-with-syntax` of a file that defines only macros is refused with
`this module gives nothing to include`; with one value beside the macro,
it works.

**(a) in a file with module parameters** (`module-params/`). The
commit says why it isn't there yet: a use with an `include` around it is
refused for now (stage 5), and a file's module parameters are
`include`d. But the refusal comes as a disagreement, not as one: ``the
checkers disagree: the Rust checker takes `%shared:input:user.fx`'s
definition, and the one written in FX-26 refuses it: … not an
expression in the FX-26 kernel``. This is now what matters most to us.
Heist rewrote its files without module parameters to use macros
(`docs/macros.md`, 50,891 characters saved), and 43 of its 53 files with
parameters would save 44,625 more.

**On eed406e0** (2026-11-11): (a) works with module parameters too
(`module-params/` prints `10`), and Heist's 43 files now use macros
(`docs/macros.md`). `import-with-syntax` in a module file is refused,
`in a module file: not yet`, the panic gone; a program's
`import-with-syntax` of a file of macros alone works. (b) remains, as
the only thing that would let Heist's files share one set of definitions
instead of each writing its own (about 150 characters per file per
macro).

## 2. `syntax-rules` lacks R7RS's ellipsis tails

- **In a pattern:** `(_ s (k e) ... (else d))` is refused with ``read
  error: `...` follows the part it repeats, last in a list``
  (`ellipsis-pattern-tail.fx`). R7RS 4.3.2 allows `P … Pk`.
- **In a template:** `(cond ((string=? v k) e) ... (else d))` is refused.
  The message, `` `(((string=? v k) e) ... (else d))` is of none of the
  shapes this part may have ``, does not say that the ellipsis's
  position is the problem (`ellipsis-template-tail.fx`).

Together these rule out the commonest shape of all: some clauses, then a
default. We had to move the default first, `(string-case s default (k
e) …)`, and recurse over the clauses.

## 3. Inference: literals, and simple recursion

- **Clauses that differ by a literal are refused as overlapping.**
  `(else d)` and `(k e)` are refused (`literal-overlap.fx`), although
  `else` is a declared literal; R7RS tries clauses in order. We would
  like a literal to tell clauses apart, or clauses tried in order.

  **On f9001a3d** (2026-11-16): a literal is a trailmark,
  `(syntax-rules #:trailmarks (else) …)`, and `(trailmark else)` is told
  apart from `data` in a signature. With `(macro (_ (many expr) (oneof
  ((trailmark else) expr) (expr expr)) ...) expr)` written,
  `literal-overlap.fx` works; inferred, it is refused as the recursion
  below is.
- **A two-clause recursion is inferred as a non-contractive `mu`.** The
  base case `(_ v d)` with the step `(_ v d (k e) c ...)` gets ``a
  `mu`'s variable is used where no pair is around it``
  (`infer-recursive.fx`). The signature `((many expr) expr (expr expr)
  ...)`, written by hand, works (since f9001a3d, `(macro (_ (many expr)
  expr (expr expr) ...) expr)`). The refusal could suggest that
  signature, or at least say which part needs one.

## 4. Field labels in templates, and tagcase clauses passed through

- **Labels must be keywords in a template, and only one refusal says
  so.** `(extract p x)` in a template is refused with a helpful hint (``a
  tag or label in a template is a keyword: `#:x`, not `x` ``).
  `(product (x a) (y b))` gets only `` is of none of the shapes this
  part may have `` (`product-labels.fx`). With `(#:x a)` both work.
- **A macro cannot pass its use's `tagcase` clauses through.**
  `(_ e (tag v body) ...)` → `(tagcase e (tag v body) ...)` is refused:
  `` could be of more than one of this part's shapes ``
  (`tagcase-clauses.fx`). We would like a way to say "a tagcase clause"
  in a signature, for match-like wrappers.

## 5. Procedural transformers: datums are hard to take apart

A transformer's input is a `datum`, and taking one apart takes code of
your own every time (`transformer-datums.fx`, a record with `with-FIELD`
setters, which works once these are written out):
- **`,@x` needs `x` to be a `(listof datum acyclic)`.** A datum that is a
  proper list is refused.
- **There is no standard `map`** (`,apropos map` finds none), so a
  transformer writes its own, over a datum it must narrow.
- **`(symbol->string (car f))` is refused.** `car` of a datum is a datum,
  so each use needs a `typecase` to narrow it.
- **None of these refusals has a position inside the transformer.** Each
  is reported at the transformer's start (3:5). The third, for example,
  says only ``argument 1 is a datum, where a symbol is expected``.

What would help:
- a narrowing test, datum to `(listof datum acyclic)`. `datum-proper-list?`
  exists but does not narrow.
- `,@` accepting a `datum`. Its use already says the operand is a list.
  The refusal comes from the rewrite, not from what `,@` means:
  `parser.fx`'s `quoted` makes `,@e` into `((with #%fx append) e …)`,
  and `append` takes a `(listof datum R)`. `car` and `cdr` take a
  `datum` and trap at run time if it is not a pair, "so that Scheme code
  that takes apart data it has not tested ports as written" (`fx26.md`,
  Datums). `,@` could do the same:
  - in the middle of a list, walk the datum with checked `car` and
    `cdr`, and trap if it is not a proper list;
  - last in a list, `` `(a ,@e) ``, check nothing: R7RS's `append`
    takes any value as its last argument, so this is `(cons a e)`, a
    `datum` already. All three of `transformer-datums.fx`'s `,@`s are
    of this kind.
- positions within the transformer in its refusals.

## 6. Smaller things

- **A macro's use refuses a name that is an FX-26 keyword**, where the
  code it stands for binds it (`keyword-names.fx`). `fields`, a keyword
  for bloblets, names a loop in s7st and a variable in the CFA. As a
  `loop`'s name it is refused with `` `fields` is not a name that may be
  bound ``, though the `letrec` the macro writes accepts it; as a loop
  variable's first value, ``is of none of the shapes this part may
  have``. Heist's rewrite leaves such uses alone; the names `cond`,
  `void`, `self` and `prompt` are used so as well.

  **On eed406e0**, half done: a keyword is taken as the loop's name, and
  anywhere inside a part's list, so all but three of Heist's such uses
  are rewritten. Still refused (`keyword-args.fx`): a keyword as a
  binder within the pattern's list, `fields` as `x` in `((x t i) ...)`
  (`((fields int 3))`; casing binds `region` so), and a keyword alone as
  an expression, as `i` or as `when`'s `c`: `` `fields` is a form's
  name, not an expression `` (the CFA and ratfink pass `fields` so). The
  code each stands for takes both.

- **No `when` or `unless`.** Heist writes `(if c (begin …) #u)` about
  170 times. A standard `when` would be a three-line macro.
- **`sum` can be defined but not called.** `(define sum …)` is accepted,
  but a call `(sum xs)` is read as the `sum` form, and refused with only
  `` `(sum tag expression)` `` (`define-sum.fx`). This isn't about macros,
  but we hit it while writing them. Either refuse the definition, or say
  in the refusal that `sum` is a form.
- **Every macro refusal is called a `read error`.** That's true of when
  it happens, but it sends one looking for a reader problem.

## What already works

`bench/macros/works.fx` shows these working in a program; `` => 6 B
first=5 -=2 ``:
- a typed loop macro, `(loop go EFF ((x T init) …) RESULT body)`, with
  effects such as `(maxeff spin (read @a))` and region-polymorphic types
  passed through;
- `when`;
- `string-case`, with its signature written;
- a family of registrations, one macro whose template uses another.

A procedural `define-record` that defines a type and its setters works
too (`transformer-datums.fx`). So do `compile-file --program` across
files, and keyword literals in patterns. Item 1 is what keeps these out
of most of Heist.
