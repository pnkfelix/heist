# What should work but doesn't: macros and modules

Status: a draft for review by Heist's owner, not yet a request to Fixpt.
Gathered 2026-11-16 by the survey of Heist's FX-26 for modules and macros
(`docs/survey-modules-macros.md`), against Fixpt 05854885. Every repro run
again on 7d5ab26d (2026-11-18): entries 12 and 21 are fixed, marked so
below; 22's sizes moved a little; every other refusal is as quoted. Two
more found since are in `fixpt-macro-imports-2.md`. On e5a55c09, entry 13
is fixed too (its repro alone run again). Every repro run again on
f2b2dc42 (2026-11-19): 12, 13 and 21 stay fixed, and the other 21 are as
quoted, refusals word for word; 22's sizes are 909,039 and 65,109 bytes,
21's `main.fasl` 294,191 either way, and 23's cost about 17 ms (37.1 ms
to 53.9, medians of 10). Every repro run again on a0f2bfa2 (2026-11-26): 5, 14, 15, 16,
17, 19, 20 and 22 are fixed, 1 in part, 2 settled; 7, 8, 9 and 24 say
more; 4, 6, 10, 11 and 18 are as quoted; 12, 13 and 21 stay fixed
(21's `main.fasl` 275,880 bytes either way); each marked below. No
repro needed the 2026-11-23 `utf8` renames.

Each entry has a repro in `bench/should-work/NN-…/`. Run each with
`fixpt eval FILE` in its directory, or with `repro.sh` where there is one.
I ran every repro again from there; the outputs quoted below are from
those runs. Some entries have a workaround, and those are marked.

A note on how hard this was to find: three of the five surveys concluded
that `loop`'s contract can't be written. It can, two ways (entry 2). The
refusal Fixpt gives, "`body` is placed in the scope of other bindings
than its signature says it is", covers several different faults and names
none of them. Its text came up in 9 of these entries.

## Signatures and contracts

### 1. One rib of several sibling binders can't be said directly

**Partly fixed** in Fixpt a0f2bfa2 (TODO §304): one fact naming several
binders, `(bind (a b) in body)`, works (`3-fact-on-labels.fx` prints
`3`). Labelled lists (`1-labelled-list`, `2-labelled-list-inner`) are
refused word for word as below. Two facts binding into one part are now
warned of and will be refused: "`body` is bound into by more than one
fact, the later's levels outside the earlier's: write one, its levels
outermost first, `(bind b a in body)`; two will be refused".

This is the shape of `let`, and of a `lambda` with several parameters.
Heist's macros that need it are the editor's `define-frame-command`
(`(fr f)`), ratfink's `prim-lambda` (`(ctx src args)`), and any `let`-like
macro.
- Each way of writing it is refused:
  - `(bind (a b) in body)`: "a fact names a label, or `(label ...)`, every
    repetition's" (`3-fact-on-labels.fx`);
  - a labelled list `ps @ (bvar bvar)` with `(bind ps in body)`: "the
    signature says a value's binder is here" (`1-labelled-list.fx`);
  - the same with inner labels: "`ps` labels a part that binds nothing"
    (`2-labelled-list-inner.fx`).
- Two facts, `(bind a in body) (bind b in body)`, mean two rings, not
  one rib, and are refused for a `let` (`3b-two-binds.fx`).
- **Workaround:** a `letrec-shape` node that exports both binders
  (`2-workaround.fx`, prints 3).
- **Why it should work:** `(bind (a b) in body)` reads as exactly "one
  rib of a and b". The refusal's wording, "every repetition's", suggests
  that `(a b)` is being read as an ellipsis list.

### 2. Fact order is ring order, undocumented

**Settled** in Fixpt a0f2bfa2 (TODO §304): fact order is now said, later
facts' levels outside earlier ones', and two facts into one part are
warned of, to be refused: write one, outermost first, `(bind go (x ...)
in body)`. Heist's five such signatures (kit's `loop` and `iterate`,
`define-frame-command`, buffer.fx's two) are rewritten so (001711a8).
The swapped orders' refusal now names both scopes: "`body` is placed in
the scope of `go`, and inside that of `(x ...)`, but its signature says
it is in the scope of `(x ...)`, and inside that of `go`".

The facts of a signature are read innermost ring first.
- `loop`'s contract is accepted, with the template unchanged, as
  ```
  (macro (_ go @ bvar desc cs @ ((x @ bvar desc expr) ...) desc body @ expr) expr
    (bind go in cs) (bind (x ...) in body) (bind go in body))
  ```
  (`loop-facts-ok.fx`, which prints 17; it includes an init that names an
  outer `acc`, checking hygiene).
- With the last two facts swapped it is refused
  (`loop-facts-swapped.fx`); so is `4-ring-order.fx` against
  `4-ring-order-ok.fx`.
- It can also be written in Herman's form (`loop-herman.fx`, prints
  10). Two variants that leave something out are refused, so the check
  is real.
- **Asks:**
  - say in fx26.md that the order of the facts is the order of the
    rings;
  - have the refusal say which binding it found that the signature
    doesn't give, or which ring it expected.

### 3. An inferred signature can't be seen unless it's refused

The editor's survey broke macros on purpose to read what Fixpt had
inferred. The s7st survey asked for the same thing.
- **Ask:** a way to print the inferred signature of an accepted macro,
  for example a REPL command or an environment variable, so that it can
  be copied into the source as the macro's contract.

### 4. Labels passed through a macro-defining macro

- `(def-counter three (x y z))` refuses `(x y z)` with "`(x y z)` is of
  none of the shapes this part may have" (`label-many.fx`). There, the
  outer macro's part is `(many (label ...))` and the macro it defines
  passes it to a part `(label ...)`.
- With `(many (data ...))` it works (`label-many-data.fx`, prints 3).
- `(label ...)` accepts `(x y z)` written in a use directly.
- **Workaround:** `data`. Casing's `define-updater` uses it.

### 5. A `tagcase` arm whose tag a use gives

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `2-tag-variable.fx` prints `3 :
int ! pure`.

- `(tagcase e (t x body) (else y 0))`, with `t` a `label` part, is
  refused: "`((t x body) (else y 0))` could be of more than one of this
  part's shapes" (`2-tag-variable.fx`).
- This is what blocks s7st's `want`, 105 uses, as `syntax-rules`.
  **Workaround:** explicit renaming with a contract, which works.
- Related to item 4 of `fixpt-macros-from-heist.md`.

### 6. A labelled part inside a `oneof`

- `(oneof g @ bvar (literal #f))`: "a syntax type: `g` is none (`expr`,
  `bvar`, …)" (`4-oneof-labelled.fx`).
- A label is wanted there so that a fact can name the member.

### 7. One part placed in two different scopes

**Refusal reworded** in Fixpt a0f2bfa2, still refused: `1-two-defs`
"`op` is placed in the scope of `f`, but its signature says it is in the
scope of `g`, and inside that of `f`" (after the two-facts warning);
`1-two-defs-b` "`op` is placed in the scope of `f`, but its signature
says it is in the scope of `f` and `g`".

- `def-two` defines `f` and `g`, each using the operand `op`. The first
  `op` is in `f`'s scope, and the second in both `f`'s and `g`'s.
- Every fact tried is refused: `(bind f in op) (bind g in op)` in either
  order with "`op` is placed in the scope of other bindings…"
  (`1-two-defs.fx`), and `(bind (f g) in op)` as in entry 1
  (`1-two-defs-b.fx`). With one definition, `(bind f in op)` works
  (`1f-defn-scope-said.fx`).
- The part is `(many expr)`, so placing it twice is allowed, but there's
  no way to give each placement its own scope.
- This is s7st's `def-fused` making `f` and `f?` together.
  **Workaround:** one macro for each.

### 8. One list of description binders, bound by both a `poly` and a `plambda`

**Refusal reworded** in Fixpt a0f2bfa2, still refused: "`e` is placed in
the scope of `d`, a description and `n`, and inside that of `(d ...)`, a
description, but its signature says it is in the scope of `(d ...)`, a
description".

- `define-poly` writes `(define n (poly B T) (plambda B E))` from one
  `B`, and every combination of facts is refused: "`e` is placed in the
  scope of other bindings…" (`define-poly.fx`).
- Passing binders to `plambda` alone works (`plambda-through.fx`), and
  so does `poly` alone.
- This is what kit wants, to write its 31 binder lists once (see also
  entry 16).

### 9. Definitions by ellipsis, then one definition that names them all

**Refusal reworded** for 5b in Fixpt a0f2bfa2: "`init` is placed in the
scope of the earlier repetitions' `v`, and inside that of `v`, but its
signature says it is in no scope of the pattern's binders". 5-defn-tail
as below.

- `define-resettable` makes the cells, then a `reset` that sets each
  one. That needs a template tail after `...`: "… is of none of the
  shapes this part may have" (`5-defn-tail.fx`). This is the known
  ellipsis-tail item, 2 in `fixpt-macros-from-heist.md`.
- Nesting the cells in a `begin` of their own puts each init in the
  scope of the cells before it, and no fact found says that:
  "`init` is placed in the scope of other bindings…"
  (`5b-defn-nested.fx`).
- **Workaround:** explicit renaming with a contract
  (`(macro (_ reset @ bvar (v @ bvar desc (many expr)) ...) (defn reset (v ...)))`),
  which works.

### 10. A fact under `...` that names what is outside its repetition

- `(bind go in i) ...`: "a fact under `...` that names what is outside
  its repetition: not yet (TODO §289)" (`loop-contract-inits.fx`).
- **Workaround:** put the fact on the whole list, `(bind go in cs)`, as
  in entry 2. Low priority.

## Where macros can be used

### 11. A file's `module-parameters` can't come from a macro

- Heist's module files repeat their parameter chains:
  - the editor, 132 entries in 12.8K characters;
  - ratfink, the 18-line chain in 8 files;
  - combo, 7 files.
- A macro can't write the header: "the prototype does not know
  `module-parameters`'s binding structure: not yet in a template"
  (`7-driver.fx`).
- Nor can one be used in the header, since a file's macros come after
  it.
- The chains are quadratic because each parameter's `load-moduleof`
  restates every module before it.
- **What would help, most to least:**
  - a module-system way to say "the parameters `frame.fx` takes, then
    its module";
  - `load-moduleof` taking same-named parameters already in scope;
  - `module-parameters` as a place where a macro may be used.

### 12. `import-with-syntax` in a module file (known)

**Fixed** in Fixpt 6e8aa8a4 (2026-11-17); with module parameters, and
cheaply, since 7d5ab26d (`fixpt-macro-imports.md`). Heist's module files
all import kit's `loop`, `iterate`, `when` and `unless` now.

- Item 1(b) of `fixpt-macros-from-heist.md`.
- The surveys measure its cost. Each module file defines its own `loop`,
  `when` and `unless` (12 times in combo, 13 in ratfink). A shared
  `product-with` would cost 2.7 KB in each file that uses it.

### 13. `import-with-syntax` reads its path from the current directory

- `prog/main.fx` does
  `(define kit-macros (load-module "../kit/macros.fx"))
  (import-with-syntax kit-macros)`.
- Run in `prog/`, it works. Run from `13-iws-path/`, as `fixpt run
  prog/main.fx`, the `load-module` line succeeds, and then:
  "prog/main.fx:4:1: cannot read `../kit/macros.fx`: No such file or
  directory".
- `load-module` resolves the path from the file's own directory;
  `import-with-syntax` uses the current one.
- **This is a bug.** It is what stops s7st and the CFA (run from the
  user's directory by `bin/s7st` and `bin/cfa`) from importing kit's
  macros today.

**Fixed** in Fixpt e5a55c09 (2026-11-18, TODO §298): run from
`13-iws-path/`, `prog/main.fx` runs. s7st and the CFA now import kit's
macros.

### 14. `load-module` in `begin-for-syntax`

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `for-syntax-kit.fx` prints `3 :
int ! pure`.

- "`begin-for-syntax`: cannot read `kit-lists-copy.fx`: it was not read"
  (`for-syntax-kit.fx`).
- fx26.md lists `load-module` among the forms that `begin-for-syntax`
  takes. It looks as if the driver reads a program's files before running
  it and doesn't look inside `begin-for-syntax`.
- This is wanted so that a transformer can use kit's list and datum
  helpers.

## Modules

### 15. A hidden `define-type` can't be named by a type before it

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `hide-type-ahead-drv4.fx`
prints `0`.

- `(hide (define-type node (productof … (next nodes))) (define-type nodes …))`:
  "`nodes` is not a type" (`hide-type-ahead-drv4.fx`).
- Unhidden, the same types are declared ahead and accepted
  (`type-ahead.fx`).
- Three surveys hit this: the editor, ratfink, and casing.
  **Workaround:** each hid its values only and left its types exported.
- **Why it should work:** fx26.md says a `hide`'s items see the module's
  other items as those see each other.

### 16. A definition's `poly` binders aren't in scope in its value, in a module file

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `poly-scope-file-drv.fx` prints
`3`.

- At a program's top level, `(define f (poly ((p place) …) T) (lambda …))`
  may use `p` in its body without a `plambda` (`poly-scope-macro.fx`,
  prints 3).
- In a module file the same definition is refused, "`p` is not a region"
  (`poly-scope-file-drv.fx`).
- fx26.md states the rule without limiting it to the top level.
- This is what keeps kit's 31 redundant `plambda`s.

### 17. A module kept in a record field must be typed again to be opened

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `module-from-ref.fx` prints
`7`, with no `the`.

- `(let ((th (get (extract h th)))) (with th …))`, where the field's
  type is a `moduleof`: "the names `th` gives are not known before it is
  checked: give it a type where it is bound" (`module-from-ref.fx`).
- The field's declared type already says them.
- **Workaround:** `(the sig …)`.

### 18. A parameter's type can't name an earlier parameter's types plainly

- `(m-cli (moduleof (val pick (subr pure (names) string))))`, after
  `m-base`: "`names` is not a type" (`param-names-type-driver.fx`).
- **Workaround:** `(select m-base names)`. Heist's own parameters are
  `load-moduleof`s, so this only matters for hand-written module types.

### 19. A comment string among `module-parameters` binders

**Fixed** in Fixpt a0f2bfa2 (TODO §304): the comment is accepted. The
repro then fails on a clash of its own, "`first-name` is defined twice
in this module" (both parameters are `base.fx`); with one parameter
after the comment it gives `"a"`.

- "a binder: expected a list" (`param-comment-driver.fx`).
- Strings are comments among a module's items. A long parameter chain
  would benefit from them too.

### 20. `restrict` and `import` mark types differently

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `rst-marked.fx`, spelt `(type
t)`, is accepted, its output `rst.fx`'s.

- `restrict` keeps a type by its plain name, `(restrict T x t)`
  (`rst.fx`).
- `(type t)`, which `import` requires, is refused with "`restrict` keeps
  names" (`rst-marked.fx`).
- This is minor, but it misled the combo survey into reporting that
  `restrict` can't keep types.

## Costs and bugs that are not refusals

### 21. `compile-file` of several files makes one `.fasl` 12 times larger

**Fixed** in Fixpt 5d4e932e (2026-11-18, TODO §294): `fx26.fx`'s macro
`loop` refused `main.fx`'s `iterate` when both were read in one call.
`main.fasl` is now about 505 KB either way, and Heist compiles `main.fx`
again.

- `fixpt compile-file fx26.fx main.fx` in ratfink writes a 5,990,441-byte
  `main.fasl`; `fixpt compile-file main.fx` alone writes 511,472 bytes
  (`21-batch-fasl/repro.sh`).
- `fx26.fasl` is the same either way.
- With the small `main.fasl`, ratfink without its dump loads in 0.7–0.8
  s and gives the same reports; the big one takes 6.6 s.
- This, and not the 18 parameters, is what is left of
  `fixpt-fasl-run.md`. That file names the wrong cause and should be
  corrected.
- Heist can avoid it by compiling `main.fx` alone and dropping
  `ratfink/no-fasl`.

### 22. `include` of a loaded file copies it into the client's `.fasl`

**Fixed** in Fixpt a0f2bfa2 (TODO §304): `c-include.fasl` 11,327 bytes
and `c-import.fasl` 7,991 (were 909,039 and 65,109).

- A two-line client of `combo/sat.fx`, `(hide (include (load-module
  "sat.fx")))`, compiles to 962,400 bytes. With `import` of the names it
  uses, it compiles to 66,951 (`22-include-fasl/repro.sh`). On 7d5ab26d:
  935,992 and 65,109.
- A shared load is one value, so `include` shouldn't need its code.

### 23. A program that loads any procedural macro pays about 15 ms once

**Measured again** on a0f2bfa2 and on f2b2dc42 side by side (2026-11-26,
interleaved, medians of 10, each build its own copy of the directory and
its own cache): `plain-drv` 31.2 ms and `er-drv` 100.5 ms on a0f2bfa2;
30.6 and 96.9 ms on f2b2dc42. The two Fixpts are alike: about 66–69 ms
this way, not the 17 ms below, on f2b2dc42 too, so the earlier
measurement differed in a way not found out. The gap is the same on
every calling convention (a0f2bfa2): 69.7 ms on `fx-regs-rsjit-
nativecc`, 67.9 on `fx-regs-rsjit-cellcc`, 68.5 on `fx-cells-rsjit-
cellcc`, so it is not native code made cellular (TODO §312 changed only
staging); it looks like phase 1's set-up, as guessed below.

- Remeasured on Fixpt 7d5ab26d, `fixpt run` of a driver that loads one
  module file, median of 20, interleaved:

  | the file holds | time |
  | --- | --- |
  | no macro | 36.3 ms |
  | `twice` by `syntax-rules` | 36.5 ms |
  | `twice` by `er-`, `sc-` or `rsc-macro-transformer` | 51.6–52.2 ms |
  | the same, without its contract | 51.6–52.0 ms |
  | casing's `product-with` (a larger ER transformer) | 54.0 ms |
  | two such files, or two such macros in one | 52.3–52.5 ms |

- So the cost is about 15.5 ms, the same for each of the three kinds,
  with or without a contract, and only slightly larger for a bigger
  transformer. It is paid once a program, not once a file or a macro.
  Each `.fasl` is 700 bytes either way: the macros are not in it.
- It looks like the cost of setting up phase 1, the namespace
  transformers run in, which a program with only `syntax-rules` macros
  never needs. Could it be made only when a transformer first runs, or
  kept in the dump?
- Repros: `23-er-load-cost/` (`er-drv.fx`, `plain-drv.fx`).
- In a large program it is larger, and grows with uses (Fixpt e5a55c09,
  2026-11-18): s7st (a program of 12 files, from `.fasl`s), with an ER
  macro `want` defined in `prims.fx`, starts in 0.63 s with no use of it,
  about 0.67 s with one, 0.69 s with 106 (0.62 s without the macro). The
  `.fasl`s are no larger for it.

### 24. `fixpt check` of a module file without parameters checks it as a program

**Hint added** in Fixpt a0f2bfa2 (TODO §304): the same refusal, exit 1,
then "; both checkers agree" and "; checked as a program, whose globals
a later definition may change: `fixpt check --module kit/strings.fx`
checks it as a module file"; with `--module` it prints the `moduleof`
and exits 0.

- `fixpt check kit/strings.fx` reports "`string-index` is declared a
  (subr pure …) … beyond what is expected, it has (read (globals
  string-index-from))", and exits 1.
- Loaded with `load-module`, the same file is clean.
- No repro directory is needed; the command above is the repro.
