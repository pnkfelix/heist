# FX-26: what seemed as if it should work, and did not; or worked, and was slower

One list, for review (the user's, 2026-11-29). An entry is added when a
feature of FX-26 that looked right for a job

1. **does not work** for it (the checker refuses it, it is missing, or
   its message sends one the wrong way), or
2. **works, and makes the program slower** (or larger) than what it
   replaced.

An entry is not a complaint, and is not always Fixpt's to fix: some are
the language's design, met by surprise; those say so, since the surprise
is worth knowing. Each has what was tried and wanted, what happened (the
checker's words, or the numbers), a reproduction where one is small,
what was done instead, and where it stands. What is large or recurring
enough becomes a request (`docs/requests/`); the entry points to it.

How to add one: `.claude/skills/fx26-features/SKILL.md`, "When it does
not work, or is slower".

## How the list is kept

- **An entry's number is its name, and does not change.** A new entry
  takes the next number and goes in the section of its subject, so the
  numbers in a section are not in order; the table below is. Fixpt's
  sources, tests and `TODO.md` (§304) cite entries 1 to 24 by number, as
  "Heist's should-work note", and so do Heist's own files (`§5`, `§23`).
- **Entries 1 to 24 are a survey's** (2026-11-16, of Heist's FX-26 for
  modules and macros, `docs/survey-modules-macros.md`, against Fixpt
  05854885), once `docs/requests/should-work.md`, which now points here.
  Their repros are where they were, `docs/requests/bench/should-work/NN-…/`
  (Fixpt's `TODO.md` names that path): run each with `fixpt eval FILE`
  in its directory, or with `repro.sh` where there is one. A file an
  entry of those names without a directory is there.
- **Entries from 25 on are met in the course of work** (from
  2026-11-29). Their repros are in `docs/fx26-surprises/`; those of 39
  to 46 are the survey's, in `docs/survey-fx26-features/`.
- **After a new Fixpt, every repro is run again** (HOWTO-BUILD.md,
  "Updating Fixpt"), and each entry marked. So far, of 1 to 24:
  - 7d5ab26d (2026-11-18): 12 and 21 fixed; 22's sizes moved a little;
    every other refusal as quoted. Two more found then are in
    `requests/fixpt-macro-imports-2.md`.
  - e5a55c09: 13 fixed (its repro alone run again).
  - f2b2dc42 (2026-11-19): 12, 13 and 21 stay fixed, the other 21 as
    quoted, refusals word for word; 22's sizes 909,039 and 65,109 bytes,
    21's `main.fasl` 294,191 either way, 23's cost about 17 ms (37.1 ms
    to 53.9, medians of 10).
  - a0f2bfa2 (2026-11-26): 5, 14, 15, 16, 17, 19, 20 and 22 fixed, 1 in
    part, 2 settled; 7, 8, 9 and 24 say more; 4, 6, 10, 11 and 18 as
    quoted; 12, 13 and 21 stay fixed (21's `main.fasl` 275,880 bytes
    either way). No repro needed the 2026-11-23 `utf8` renames.
  - 799d0ed5 (2026-11-30, entries 25 to 36 alone; 37 to 46 were
    found on it, 39 to 46 by the survey of `docs/survey-fx26-features.md`,
    each run again after): 26 fixed, 32 in
    part; 25, 27, 28, 30 and 31 refused word for word, and 10's second
    repro; 1 to 24 not run.
  - 4fbd1a81 (2026-11-30, the table entries and the five of
    `docs/requests/fixpt-style-costs.md` alone): 39 and 40 fixed, 41 in
    part; 23, 35, 38 and 42 as measured before; 47 found on it. Tables
    are `mapping` from here (`eqtable` in the entries below is its name
    when they were written), and the repros are changed to the new
    names. 1 to 22, 24 to 34, 36, 37, 43 to 46 not run.
  - 3d3fb596 (2026-12-01, the five of
    `docs/requests/fixpt-style-costs.md` and 47 alone; Fixpt's answer
    to that report, its `TODO.md` §326): 35 fixed where it was
    isolated, 38 in part, 42 withdrawn (the benchmark's mistake, not
    Fixpt's); 23 and 41 as before; 47's second fault still there. The
    rest not run.
  - 2d2d34d5 (2026-12-02, the same six alone; Fixpt's `TODO.md` §326
    carried on): 38 fixed; 35 as on 3d3fb596, and now also a module
    file calling another file's member; 23, 41 and 47's second fault
    as before. The rest not run.
  - 5926600e (2026-12-02, the same six alone; §326's last): 23 fixed
    from `.fasl`s (4 ms), from source 115 ms; 41 and 47's second fault
    as before. The rest not run.
  - bd090a49 (2026-12-02, 41 and 47 alone; §325's steps 1 and 2): 41
    measured on a busy machine, 0.49 to 0.58 s against 0.30 to 0.34 s
    (Fixpt's own: 0.44 against 0.27), so some 1.6 times, to be measured
    again; 47's first fault still there without F10, its second with.
  - b92fccc7 (2026-12-02, the report's five and 47): 47 fixed, both
    faults, and F10 dropped; 41 measured on a quiet machine, 0.43 s
    against 0.27 s. The rest not run.
  - b7396c3a (2026-12-02, 48, 41 and the report's five): 48 fixed; 41
    as before, 0.45 s against 0.27 s (§325's step 3, `eqv?`'s plan made
    at compile time, does not show on it). The rest not run.
  - ad3fd59d (2026-12-02, 41 and the report's five; §326, 3: `eqv?` by
    its witness): 41 as before, 0.46 s against 0.27 s. The rest not run.
  - c25e269b (2026-12-16; Fixpt's §335 says 30, 43 and 50 fixed, and
    answers 51): **52 is new and stops Heist's build**, and with it
    every repro that imports a macro beside a `()`. 51 run: answered
    (a flat array of `i32`, 0.35 s against the array's 0.39 to 0.44).
    30, 43, 50 and the rest not run.
  - 8c7cc5cc (2026-12-16, 30, 43, 50, 52): all four fixed, and Heist
    builds; 53 and 54 are new, each with a way round. The rest not run.

A note on how hard the macro entries were to find: three of the five
surveys concluded that `loop`'s contract can't be written. It can, two
ways (entry 2). The refusal Fixpt gave, "`body` is placed in the scope
of other bindings than its signature says it is", covered several
different faults and named none of them. Its text came up in 9 of the
survey's entries.

## All of them, by number

| | Entry | Stands |
| --- | --- | --- |
| 1 | One rib of several sibling binders can't be said directly | fixed in part |
| 2 | Fact order is ring order, undocumented | settled |
| 3 | An inferred signature can't be seen unless it's refused | open |
| 4 | Labels passed through a macro-defining macro | open; a way round |
| 5 | A `tagcase` arm whose tag a use gives | fixed |
| 6 | A labelled part inside a `oneof` | open |
| 7 | One part placed in two different scopes | open; a way round |
| 8 | One list of description binders, bound by both a `poly` and a `plambda` | open |
| 9 | Definitions by ellipsis, then one definition that names them all | open; a way round |
| 10 | A fact under `...` that names what is outside its repetition | open; met again |
| 11 | A file's `module-parameters` can't come from a macro | open |
| 12 | `import-with-syntax` in a module file (known) | fixed |
| 13 | `import-with-syntax` reads its path from the current directory | fixed |
| 14 | `load-module` in `begin-for-syntax` | fixed |
| 15 | A hidden `define-type` can't be named by a type before it | fixed |
| 16 | A definition's `poly` binders aren't in scope in its value, in a module file | fixed |
| 17 | A module kept in a record field must be typed again to be opened | fixed |
| 18 | A parameter's type can't name an earlier parameter's types plainly | open; a way round |
| 19 | A comment string among `module-parameters` binders | fixed |
| 20 | `restrict` and `import` mark types differently | fixed |
| 21 | `compile-file` of several files makes one `.fasl` 12 times larger | fixed |
| 22 | `include` of a loaded file copies it into the client's `.fasl` | fixed |
| 23 | A program that loads any procedural macro pays about 15 ms once | fixed from `.fasl`s: 4 ms |
| 24 | `fixpt check` of a module file without parameters checks it as a program | a hint added |
| 25 | A union cannot have an abstract or generative type as a member | by design |
| 26 | A table by identity cannot be keyed by symbols | fixed |
| 27 | A time limit, a race or a parallel branch cannot hold code whose state is in a named region | by design |
| 28 | A variable named `read`, `with`, `sum` or `stage` breaks a `loop`, and the message is of the macro | open |
| 29 | A mis-parenthesized `loop` is reported at the macro's file, of a name the program never wrote | open, not reduced |
| 30 | A module file cannot be loaded at phase 1 if a macro it imports names a standard procedure | fixed |
| 31 | `+` takes two arguments | by design |
| 32 | No procedure writes a datum out, or compares two | fixed in part |
| 33 | The same staged code runs at different speeds, by up to 40%, by where it is placed | a request, low priority |
| 34 | A stage costs some 17 ms, whatever it compiles | open |
| 35 | Staged code calling small procedures of its module pays for each call | fixed where isolated; staged code not measured again |
| 36 | Starting from a heap dump has a floor of 23 ms | open; set aside |
| 37 | A macro imported without the mark its patterns use is taken, and matches nothing | open |
| 38 | `equal?` of two symbols costs several times `symbol=?` | fixed |
| 39 | A table's lookup writes its keys' region, so no table is read in an `attempt` | fixed |
| 40 | A generative type cannot key a table | fixed |
| 41 | A table keyed by a frozen list of ints is six times slower than a hand-written one | fixed in part: 1.6 times |
| 42 | A quoted symbol in a test costs four times a symbol held in a variable | withdrawn: Heist's mistake |
| 43 | A bundle of modules got through a file with parameters fails at its first use | fixed |
| 44 | `if` does not narrow a `(oneof false T)` | by design |
| 45 | `fixpt eval` stops a long experiment at a step limit | by design |
| 46 | `par` of two layouts is no faster than one after the other | open, not isolated |
| 47 | A table by identity that was in a heap dump: a write faults, a key is lost | fixed |
| 48 | A module's small member that reads a field, called from a program, costs the caller its native code | fixed |
| 49 | A module file runs slower loaded from source than from its `.fasl` | open, not isolated |
| 50 | An effect named in a module parameter is not taken by another file's type | fixed |
| 51 | A large table of ints has no home the collector leaves alone that is as fast as an array | fixed |
| 52 | A use of an imported macro whose expansion holds `()` ends the front end | fixed |
| 53 | `session-commit!`, `self`, `send` … are unbound in a module file whose parameter is a module | open, requested |
| 54 | A local variable named `else` takes `cond`'s last clause, and the checkers disagree on it | by design; the disagreement open |

Open, and not by design: 1, 3, 4, 6, 7, 8, 9, 10, 11, 18, 23 (from source), 28, 29, 30, 32 (the
writer), 34, 35 (staged code, not measured again), 36, 37, 41 (what is
left), 46, 49, 53, 54 (the checkers' disagreement).

## Macros: signatures and contracts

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

**Met again** (2026-11-30, the survey, s7st's fused calls,
`machine.fx:346`): a macro defining `f` and `f?` together, "`op` is
placed in the scope of `name`, and inside that of `name?`, but its
signature says it is in the scope of `name`"
(`docs/survey-fx26-features/s7st-cfa/e6-fused.fx`, `e6b`, `e6c`).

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

**Met again** (2026-11-29, kit's `do-each`), the other way about: the
binder outside, the bodies repeated. `(do-each E (l T list) body …)`,
`l` bound in each `body`: `(macro (_ desc (l @ bvar desc expr) body @
expr ...) expr (bind l in body) ...)` gets the same refusal
(`docs/fx26-surprises/macro-binder-over-repeated-body.fx`); without the
`...` after the fact, "a fact binding in a repeated part is each
repetition's: followed by `...`". The workaround above does not reach
it: the bodies are the use's tail, not a list of their own to label.
So `do-each` and `map-each` take one body, and the 13 uses with several
say `(begin …)`. Every binding form with a body of several expressions
(`let`'s shape) meets this, so it is not low priority any more.

## Macros: where they can be used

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

### 30. A module file cannot be loaded at phase 1 if a macro it imports names a standard procedure

- **Tried** (2026-11-29): a procedural macro `(alibi-text "…")` that
  runs alibi's reader on a program's text when the host is compiled,
  the reader loaded by `begin-for-syntax`
  (`fx26-surprises/macro-runs-a-reader.fx`).
- **Happened:** ``in `../../alibi/read.fx`, 31:7: in `../kit/macros.fx`,
  64:56: `null?` is neither a value the file defines nor a standard
  binding: a file's macro names only those, as they are where it is
  imported``. Reduced (`fx26-surprises/phase1-macro/`): a file of macros
  one of whose templates says `(null? e)`, imported by a module file;
  that module file loads at phase 0 (`at-phase-0-uses-procedure.fx`,
  exit 0) and is refused at phase 1 (`at-phase-1-uses-procedure.fx`,
  the message above); with a file of macros that names only forms
  (`begin`), phase 1 loads it (`at-phase-1-uses-forms-file.fx`). The
  macro need not be used, nor imported by name: its being in the file
  is enough.
- **Instead:** nothing: the macro was not written. What it would have
  met next is not known (a transformer may read phase 1's globals and
  no state; alibi's reader writes its region).
- **Stands:** fixed by Fixpt c25e269b (its TODO §335; the repro run 2026-12-16 at 8c7cc5cc). Before: open; looks a fault (the same file is taken at phase 0).
  Entry 14 (`load-module` in `begin-for-syntax`, fixed) is what let it
  be tried. **It has a cost now:** kit's `do-each` and
  `map-each`, added the same day, say `null?`, `cdr` and `cons` in their
  templates, so from now no file that imports `kit/macros.fx` (every
  module file of Heist) can be loaded at phase 1. No Heist program
  loads anything at phase 1 today.

### 37. A macro imported without the mark its patterns use is taken, and matches nothing

- **Tried** (2026-11-30, kit's `match`, Fixpt's own of its TODO §319):
  `(import-with-syntax kit-match (only match))`, as Heist's files import
  every macro, by name.
- **Happened:** nothing is refused. `match`'s patterns say `,x`, and
  `unquote` is a mark the macro's file defines (`(define-syntax unquote
  (trailmark))`); without it imported, `(steps ,a)` is the list `(steps
  (unquote a))` to be matched as written, so no clause matches, at run
  time: `match: no clause matched` (`fx26-surprises/match/only-match.fx`;
  with `(only match unquote)` it gives `"one"`). Where a body uses the
  variable, the message is ``unbound variable `a` ``, which does not
  say why.
- **Instead:** `(only match unquote)`, and kit's file says so at its top.
- **Stands:** open. Fixpt's note says `(only m)` brings `m`'s syntax
  types with it "by no name"; a mark its signature needs could come the
  same way, or its absence be refused.

### 52. A use of an imported macro whose expansion holds `()` ends the front end

- **Tried** (2026-12-16, the pull of Fixpt c25e269b): `bin/heist-compile
  --force all`, which compiled at ad3fd59d.
- **Happened:** `fixpt compile-file: error: cellular word: car or cdr of
  a non-pair` for the editor, combo, ratfink, casing and alibi. Reduced
  (`docs/requests/fixpt-imported-macro-empty-list/`): a macro imported
  from a module file, the identity will do, used in a form that has an
  unquoted `()` after expansion: `(same (lambda () 7))`. kit's `loop`
  with no bindings is so, at twenty places. The macro in the same file
  is fine; `fixpt run` is fine (another front end); `fixpt check` and
  `compile-file` fail, and the place said is always 1:1.
- **Instead:** nothing: no way round in Heist was found, since any
  procedure of no parameters inside a `when` or a `loop` is the case.
  Heist does not build on c25e269b.
- **Stands:** fixed by Fixpt 8c7cc5cc (2026-12-16, its TODO §356), the
  day it was asked (`docs/requests/fixpt-imported-macro-empty-list.md`):
  the repro passes and Heist builds.

### 54. A local variable named `else` takes `cond`'s last clause, and the checkers disagree on it

- **Tried** (2026-12-16, Fixpt 8c7cc5cc; compiled at ad3fd59d):
  `ratfink/eval.fx`'s `if`, whose branches are locals named `then` and
  `else`, with a `cond` ending `(else …)` in their scope.
- **Happened:** ``a `cond` must end with an `else` clause: FX has no
  unspecified value``. Since Fixpt's §341 (step 2, "`else` a binding"),
  where `else` is bound, `(else e)` is a clause whose test is the
  variable: R6RS's reading, and by design. What is not: the two
  checkers differ on it. `fx26-surprises/else-bound/else-bound.fx`:
  `fixpt check --module` has the FX-26 checker take it and the Rust one
  refuse ("; the checkers disagree"); for ratfink's file `compile-file`
  said the reverse, "the Rust checker takes … and the one written in
  FX-26 refuses it". The message does not say that `else` is a variable
  here.
- **Instead:** the local is `otherwise`.
- **Stands:** the reading by design; the disagreement open, no request
  (one rename).

## Macros: what a refusal says

### 28. A variable named `read`, `with`, `sum` or `stage` breaks a `loop`, and the message is of the macro

- **Tried** (three times in alibi, 2026-11-28 and 29): a `loop`
  variable, or a `let` variable used in a `loop`, with one of those
  names.
- **Happened:** ``a use of `loop`: `((l (listof int acyclic) read) (n
  int 0))` is of none of the shapes this part may have``
  (`fx26-surprises/loop-variable-named-read.fx`). Nothing says that
  `read` is the trouble; each time it took a while to see.
- **Instead:** another name.
- **Stands:** open. The words are effect or form names; a message that
  named the word would do.

### 29. A mis-parenthesized `loop` is reported at the macro's file, of a name the program never wrote

- **Tried:** nothing; a parenthesis too many inside a large `define*`
  with `loop`s in it (alibi's `body-code`, 2026-11-29).
- **Happened:** ``in `symbol.fx`, 30:7: in `../kit/macros.fx`, 25:88:
  `body` is neither a value the file defines nor a standard binding: a
  file's macro names only those, as they are where it is imported``, of
  a file that was not being edited, with the other checker saying the
  whole `define*` "is of none of the shapes this part may have". Not
  reduced to a small file.
- **Instead:** counting parentheses by a script
  (`parens.py`, in the session's scratch files) before reading any
  such message.
- **Stands:** open, not reduced.

## Modules

### 53. `session-commit!`, `self`, `send` … are unbound in a module file whose parameter is a module

- **Tried** (2026-12-16, Fixpt 8c7cc5cc; compiled at ad3fd59d):
  `editor/eval.fx`, a module file with two modules for parameters,
  calling `session-commit!`.
- **Happened:** ``in `eval.fx`, 155:15: unbound variable
  `session-commit!` ``. The names Fixpt's §341 (step 3) made standard
  procedures from forms (`send`, `receive`, `self`, `icell-get`,
  `icell-put!`, `mapping-update!`, `session-commit!`) are not found in a
  file whose parameter is a module, qualified or not; with a region for
  a parameter, or none, they are. The Rust checker refuses and the
  FX-26 one takes it
  (`docs/requests/fixpt-standard-name-module-parameter/`).
- **Instead:** `((with #%fx session-commit!) …)`.
- **Stands:** open, requested 2026-12-16:
  `docs/requests/fixpt-standard-name-module-parameter.md`.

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

### 43. A bundle of modules got through a file with parameters fails at its first use

- **Tried** (2026-11-30, the survey, ratfink): one file that makes the
  eight low modules and gives them as `(define all (module (include
  m-core) …))`, each later file taking it as one parameter and writing
  `(hide (include low::all))`, in place of chains of 18 parameters
  (13,246 characters of headers; a way round entry 11).
- **Happened:** one level works, two clients sharing the bundle's state.
  Through a file that has parameters of its own and makes another file
  with the bundle, the module is made and typed, and its first call
  gives `` `high` gives no value `all`, which the path `high::all` takes
  from it alone `` (`docs/survey-fx26-features/ratfink/mods/main2.fx`; run again, the
  same; `mods/v5` likewise).
- **Also, by design perhaps:** a file of no parameters loaded in two
  places is made twice (`mods/v4`: a counter starts again), so a bundle
  must be made once and passed down, which is the case that fails; a
  file cannot `include` a module it defines ("an included module is made
  before its items"); `(import base::m-a)` is refused ("the module,
  named by a variable"), `(hide (include base::m-a))` is not.
- **Stands:** fixed by Fixpt c25e269b (its TODO §335; the repro run 2026-12-16 at 8c7cc5cc). Before: open; looks a fault (typed, then not found).

## Types, and what the library has

### 25. A union cannot have an abstract or generative type as a member

- **Tried** (2026-11-29, alibi's library): "a term or none" as `(oneof
  false term)`, `term` the library's generative type, in place of a sum.
- **Happened:** `a (select m term) cannot be in a 'oneof': its shape at
  run time is not known` (`fx26-surprises/oneof-generative.fx`).
- **Instead:** `(sumof (#:none unit) (#:some term))`.
- **Stands:** the language's rule, documented ("no member (yet)"). It
  bites exactly where one has done the careful thing and made a type
  abstract: the abstract type then cannot use the cheap "or none". A
  generative type over a representation of known shape (an `int`) could
  perhaps keep its shape.

- **Met again** (2026-11-30, the survey): "an activity or none" in the
  editor, `a activity cannot be in a 'oneof'`
  (`docs/survey-fx26-features/editor/e5-core-oneof.fx`); front's connections and
  vault's boxes would meet it too.

### 26. A table by identity cannot be keyed by symbols

**Fixed** in Fixpt 799d0ed5 (TODO §317, 2026-11-29): `(make-eqtable
(identity-of symbol))` makes a table keyed by symbols, by value; so for
`int`, floats, `char`, `bool`, `keyword`, and frozen data by structure
(strings, products, sums, frozen lists). Tried: set and found by `'edge`.
The repro's `(symbol-identity)` is still unbound: the witness is spelt
`(identity-of T)`. alibi's own table of predicates is not yet changed
for it.

- **Tried** (2026-11-29, alibi's predicates): an `eqtable` from a
  predicate's key, a symbol, to its record.
- **Happened:** `make-eqtable` takes a witness that the key's type has
  identity, and there are witnesses only for pairs, refs, arrays and
  cells: no `symbol-identity` (`fx26-surprises/eqtable-symbol.fx`:
  ``unbound variable `symbol-identity` ``). Symbols are interned, and
  `symbol=?` is an identity test, so it looked as if they would serve.
- **Instead:** a table of alibi's own, some twenty lines:
  `symbol-name-hash`, buckets, `symbol=?`.
- **Stands:** by design (the table hashes by address and writes the
  keys' region). A table keyed by symbols, or by integers, is what a
  program wants as often.

### 39. A table's lookup writes its keys' region, so no table is read in an `attempt`

**Fixed** in Fixpt 4fbd1a81 (TODO §324, step 1): a `mapping` has no
keys' region and its lookup is `(read r)`;
`docs/requests/fixpt-tables/1-lookup-in-attempt.fx` gives 36 inside the
`attempt`. The guard moved to where a witness is made (`identity-of`
writes the region of what it compares by identity), and Fixpt found it
was needed, not vacuous as written below. The editor's command table is
not yet changed for it.

- **Tried** (2026-11-30, the survey, the editor): the command table as
  an `eqtable` keyed by name, in place of a list of 43 scanned by
  `string=?` at each key.
- **Happened:** `eqtable-ref` and `eqtable-has?` have `(write kr)`, for
  keys compared by value too, so inside a turn (an `attempt`): `this one
  has (write @k)` (`docs/survey-fx26-features/editor/e2-table-in-turn.fx`; outside a
  turn it runs, `e2b-table-no-turn.fx`).
- **Instead:** nothing; the list stays.
- **Stands:** `docs/requests/fixpt-tables.md`, section 1. The write is
  a device of the types, to keep frozen data from being compared by
  identity; nothing is written. Since `identity-of`, frozen keys are
  compared by structure, so it guards nothing for such a table, and the
  runtime's lookup of one only reads. Tables are out of every
  cancellable body, which in the editor is nearly everywhere.

### 40. A generative type cannot key a table

**Fixed** in Fixpt 4fbd1a81 (TODO §324, step 3): `(define-generative lam
int #:seal … #:unseal … #:identity-via-rep)` is a key, compared as its
`int` (`docs/requests/fixpt-tables/4b-generative-key-via-rep.fx`: 7).
Without the flag, refused as below. Not yet: a representation with a
part by identity, a type of parameters.

- **Tried** (2026-11-30, the survey, the CFA): tables keyed by a
  `(define-generative lam int …)`, so that a lambda's number is not a
  contour's.
- **Happened:** `` `identity-of`: no table compares keys of type `lam`,
  abstract, or of no comparison yet `` (`docs/survey-fx26-features/s7st-cfa/e2-generative.fx`),
  though a `lam` is an `int` inside.
- **Instead:** not done; with generative numbers every table operation
  would unseal its key.
- **Stands:** `docs/requests/fixpt-tables.md`, section 2; kin to entry
  25. It sets two good things against each other: numbers that cannot be
  confused, and tables by value.

### 41. A table keyed by a frozen list of ints is six times slower than a hand-written one

**Fixed in part** in Fixpt 4fbd1a81 (TODO §324, steps 4 and 5): the same
3,000,000 asks, 0.54 s where they took 1.69 s; circuit.fx's own, 0.27 s
as before. So twice, not six times. Fixpt's account: the key's
description compiled once to a plan, entries dense in the order made
(most of the six times was the benchmark asking in the order of making,
which the hand-written arrays are laid out in). What is left is the
call into the runtime; §325 (a probe compiled at the call site) is
filed for it. casing's table is not changed.

**And more** in Fixpt bd090a49 (§325, steps 1 and 2: a 32-bit hash, an
index slot keeping its entry's hash): measured on b92fccc7, 0.43 s
against 0.27 s, so 1.6 times.

- **Tried** (2026-11-30, the survey, casing's `circuit.fx`): its
  hash-consing of gates by `(make-eqtable (identity-of ints))`, in place
  of its own buckets, hash and rehash (25 lines shorter).
- **Happened:** 3,000,000 asks of 500,000 gates: 1.69 s, where
  circuit.fx's own table takes 0.27 s; at 300,000 asks of 100,000,
  0.14 s and 0.08 s (`docs/survey-fx26-features/casing-kit/hashcons-eqtable-big.fx`,
  `hashcons-by-hand-big.fx`; run again, the same).
- **Instead:** not done.
- **Stands:** `docs/requests/fixpt-tables.md`, section 4, and
  `docs/requests/fixpt-style-costs.md`, section 4; not profiled.
  It is not the size: for each operation, an `int` key is 0.08 µs
  (`fx26:table.fx` with a hand hash, 0.5), a product of three ints 0.33
  (a text key, 1.0), a list of three ints 0.56, and casing's own buckets
  0.09. So a structured key costs some six times an `int`, and a
  hand-written table for hash-consing stays ahead. A cache of hashes
  (Fixpt's TODO §317, step 3) would not help keys made anew for each
  lookup.

### 42. A quoted symbol in a test costs four times a symbol held in a variable

- **Tried** (2026-11-30, the survey, combo): its 39 operator names as
  symbols, a dispatch a chain of `(symbol=? op 'and)`.
- **Happened:** 3,000,000 dispatches: 0.55 s. With each symbol in a
  variable, `(symbol=? op s-and)`: 0.12 s; with strings and
  `string=?`, as now: 0.21 s (`docs/survey-fx26-features/combo/b-dispatch-symbol.fx`,
  `-symbol-var.fx`, `-string.fx`; run again, the same). So "strings as
  symbols", written as one naturally would, is slower than the strings.
- **Instead:** a datatype and `tagcase` (0.13 s) is what combo's report
  proposes.
- **Stands:** open (`docs/requests/fixpt-style-costs.md`, section 2). Probably what entry 38 measured too: kit's `match`
  writes `'a` at each test. A quoted symbol looks to be made, or looked
  up, each time it is met.
- **Withdrawn** (2026-12-01; Fixpt's finding, its `TODO.md` §326, and
  confirmed here on 3d3fb596): the benchmark was wrong, not Fixpt. Four
  of its 39 tests were written `(symbol=? op (string->symbol "="))`
  (and `"+"`, `"*"`, `"/"`), so each dispatch that reached them looked a
  string up; the other 35 quotes cost nothing. With those four written
  `'=`, `'+`, `'*` and `'/`, which read: 0.10 s, the same as ints
  (and since Fixpt 2d2d34d5 `(string->symbol "=")` of a literal is
  compiled as the quote, so the first file gives 0.10 s too)
  (`docs/requests/fixpt-style-costs/2-symbol-tests/b-dispatch-symbol-quoted.fx`;
  the first file, unchanged, 0.56 s). A quoted symbol is a constant.
  **So symbols are open to combo's operators** (the survey and the
  skill said not), and entry 38 was `equal?` alone.

### 31. `+` takes two arguments

- **Happened:** `expected 2 argument(s), got 3`
  (`fx26-surprises/three-argument-plus.fx`). A clear message; noted
  because it is met by everyone once.
- **Stands:** by design, presumably.

### 32. No procedure writes a datum out, or compares two

**Fixed in part** in Fixpt 799d0ed5 (TODO §321, §322): `equal?` compares
two data, at any region, cyclic or not (tried on a quoted list and one
built), and `eqv-by?` as a table compares its keys. Still no procedure
that writes a datum out.

- **Tried** (2026-11-29): to print the code alibi gives `stage`, and to
  check that a quasiquote made the same datum as `list` and `cons`.
- **Happened:** no `datum->string`, no `equal?` (`eq?` is identity).
- **Instead:** a twenty-line printer, written twice.
- **Stands:** open; small. A program that makes code wants to see it.

### 44. `if` does not narrow a `(oneof false T)`

- **Tried** (2026-11-30, the survey: s7st, ratfink): `(if m (use m) …)`
  for an `m` that is a value or `#f`.
- **Happened:** `an 'if' test must be a bool`; and `(typecase m (false f
  …) …)` gives `a shape 'typecase' tests is one of int, char, bool, nil,
  pair, …` (`docs/survey-fx26-features/s7st-cfa/e3-oneof.fx`, `ratfink/e3.fx`).
- **Instead:** `(typecase m (bool f …) (else v …))`, or the member's own
  test: `int?`, `string?`, `procedure?`, `product?`.
- **Stands:** by design (an `if` takes a `bool`). Met by everyone who
  writes "or none" this way; the skill says how.

## Effects and regions

### 27. A time limit, a race or a parallel branch cannot hold code whose state is in a named region

- **Tried** (2026-11-29, alibi): `attempt-within` around a solve, to
  stop a search when its time is up; `race` of two solvers was next.
- **Happened:** `an 'attempt''s body may be stopped half way, so it
  must do nothing another could see, and this one has (write @solver)`
  (`fx26-surprises/attempt-global-state.fx`). The same search with its
  state in a `letrena` of its own is stopped as wanted.
- **Instead:** nothing yet: alibi has no time limit.
- **Stands:** by design, and right. The surprise is its reach: a
  program that keeps its state in a region named in its files (`@al`),
  as every Heist program does, can use none of `attempt`, `race`,
  `par`, and changing that is every type in the program. `TODO.md` has
  it for alibi; a new program should take its region as a parameter.

- **Met again, further** (2026-11-30, the survey), three ways:
  - **The clock.** combo's effect has `(io clock)`, for its deadline, and
    an attempt's body may not read it: `this one has (io clock-read)`
    (`docs/survey-fx26-features/combo/c-region/host-clock.fx`). So the region as a
    parameter is not enough for combo, alibi, casing or ratfink: the
    deadline must be a procedure of an effect the host gives
    (`combo/c-region2/`, where a limit and a `race` then both run).
  - **A prompt's tag at a named region.** A command that asks a question
    by capturing the rest of itself, to be resumed at a later turn:
    `this one has (goto @ask)` (`docs/survey-fx26-features/editor/e7-ask.fx`; outside
    an `attempt` it runs, `e7b-ask-no-attempt.fx`). The tag cannot be a
    `letregion`'s: the continuation outlives the turn.
  - **Any I/O**: `(io process-control)` (`front-etc/attempt-io.fx`),
    `(io stdin)` in a `race` (`editor/e1b-race-key.fx`).

## Costs: it works, and is slower or larger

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

**It decided something** on 2026-11-29: alibi's records were not given
kit's `define-updater`, a procedural macro, when the two list macros
were added, since alibi starts in some 50 ms.

**Measured again** on 799d0ed5 (2026-11-30, medians of 20, twice): from
`.fasl`s 35.7 ms and 54.5 ms, so 18.8 ms, as on 7d5ab26d and not the 66
of a0f2bfa2; from source 36.3 and 190.9 ms. In the report to Fixpt on
styles that cost time, `docs/requests/fixpt-style-costs.md`, section 5.

**Fixed, from `.fasl`s,** in Fixpt 5926600e (2026-12-02, TODO §326, 5):
the namespace of phase 1 is made ahead and kept in the front end's
image. From `.fasl`s 38.9 ms and 43.2 ms, so 4.3 ms; from source 39.8
and 155.2 ms, so 115 ms (157 before), which Fixpt has open (the
transformers' session loads the image again, copied). So a procedural
macro no longer decides anything for a program that starts from
`.fasl`s or a dump: alibi's records could take `define-updater`.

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

### 33. The same staged code runs at different speeds, by up to 40%, by where it is placed

- **Tried** (2026-11-29): any change to the code alibi stages.
- **Happened:** identical code staged twelve times in one process:
  eleven copies at 150 ms, one at 210, every run. It made a change that
  cost nothing look 30% slower, and a wrong conclusion was written
  down and withdrawn.
- **Stands:** `docs/requests/fixpt-staged-code-speed.md`, with the
  benchmark; low priority (the user). Until then: a neutral change to
  the generated code, and timing again, before believing either way.

### 34. A stage costs some 17 ms, whatever it compiles

- **Tried** (2026-11-28): compiling each rule's body as it is met.
- **Happened:** 17 ms a stage; a program of small rules was slower
  compiled than interpreted (graph colouring at 200 nodes: 0.035 s
  where the interpreter takes 0.015 s).
- **Instead:** one stage for all of a part's bodies, and only when a
  rule is about to be much work; never in incremental mode.
- **Stands:** open. It makes "compile what is hot" a policy every
  program that stages must write, and guess at.

### 35. Staged code calling small procedures of its module pays for each call

- **Seen** (2026-11-28, 29; profiles of alibi's compiled loops):
  `fixpt_native::direct::callout` at 5 to 9% of a run, and the module's
  one-line procedures (`rt-num?`, `rt-val`, `rt-args`, `rt-fact?`) each
  a few per cent, where the loop's own code is 15%. Not measured
  against the same procedures written into the generated code.
- **Stands:** open, not isolated. Heist's `TODO.md` has the same of
  combo ("Fixpt's calls of small procedures"). Isolated since (below),
  and in `docs/requests/fixpt-style-costs.md`, section 1.

- **Isolated** (2026-11-30, the survey, without `stage`;
  `docs/survey-fx26-features/combo/h-inline/`): 100,000,000 turns of a loop calling
  three one-line procedures (combo's `lit-neg`, `lit-var`,
  `lit-negative?`). In a program, by `define`: 0.44 s. In a module file,
  by `define*`, as `sat.fx` has them: 0.83 s (0.81 s with an unused
  binding added); called from another file, 0.79 s. As macros, in a
  module file: 0.46 s. So it is a module file's procedures that are not
  inlined, not calls as such. Run again: the same.

- **Fixed where isolated** in Fixpt 3d3fb596 (TODO §326, stages 1 and
  2): a module's small member is inlined where another member calls it,
  and behind a re-export at a program's top level, also from a `.fasl`.
  The module file's loop 0.43 s (0.84 s), across files 0.46 s (0.80 s),
  the program's own 0.45 s. Not done there: a module file calling
  another file's member, and members that name other members. **Not
  measured again:** alibi's staged loops, where this entry was first
  seen, nor combo against lockpick.

### 36. Starting from a heap dump has a floor of 23 ms

- **Seen** (2026-11-29): an empty program's dump resumes in 23 ms,
  alibi's in 38; ratso starts in 5. A profile of one resume:
  `remember_moving` 27% (the remembered sets made again from the image
  at each start), `splice_image_from` and `cross_all` 6% each.
- **Stands:** open; said to the user, who set it aside. The remembered
  sets are a function of the image and could be in it.

### 38. `equal?` of two symbols costs several times `symbol=?`

- **Tried** (2026-11-30): Fixpt's `match` as it came, a pattern's
  literal compared by `equal?`, for a dispatch on a form's head such as
  casing's.
- **Happened:** thirty clauses `((opN ,a ,b) …)`, 600,000 dispatches:
  0.88 s, where the chain it would replace (`string=?` on the head's
  name, `nth` for the parts) takes 0.29 s
  (`fx26-surprises/match/dispatch-by-match.fx` and
  `dispatch-by-head-string.fx`, with `match-lib.fx` as it came; three
  runs each, the same to 0.05 s). With the literal's test `symbol=?`
  when both are symbols, and `equal?` otherwise, 0.34 s. So the cost was
  `equal?`, not the clauses' closures.
- **Instead:** kit's `match` tests symbols first.
- **Stands:** open, small (`docs/requests/fixpt-style-costs.md`, section 3). `equal?` is over any data at any region,
  cyclic or not (§321); two symbols, or two of anything identical, could
  be answered before any of that.
- **Fixed in part** in Fixpt 3d3fb596 (TODO §326, 3): two atoms are
  compared at once. The `match` as it came 0.53 s (0.93 s), with
  symbols tested first 0.35 s, the chain of `string=?` 0.31 s. What is
  left is the call out of native code; Fixpt notes that `(equal? x
  'sym)` could be compiled as `eq?`, not done. kit's `match` keeps its
  test of symbols first.
- **Fixed** in Fixpt 2d2d34d5 (TODO §326, 3): `(equal? x 'sym)` is
  compiled as `eq?`, and `equal?` by its operands' types where they
  say enough (`=` of two `int`s, `string=?` of two strings). The
  `match` as it came 0.27 s, faster than the one that tests symbols
  first (0.36 s) and than the chain of `string=?` (0.31 s). So kit's
  `match` no longer needs its test of symbols first; not changed yet.

### 45. `fixpt eval` stops a long experiment at a step limit

- **Happened** (2026-11-30, four of the survey's six): a timing loop, or
  a 20 s `attempt-within`, run by `fixpt eval FILE` ends with `!
  evaluation failed: evaluation step limit exceeded`, once printing an
  empty value first; a top-level loop that calls an imported module's
  procedure does not run as native code at all
  (`docs/survey-fx26-features/combo/g-generative/eval-plain-module.fx`).
- **Instead:** a `main`, and `fixpt run FILE`.
- **Stands:** by design (`fx26.md` says a form has a limit). Here
  because it costs each newcomer a wrong measurement; the skill says so.

### 46. `par` of two layouts is no faster than one after the other

- **Tried** (2026-11-30, the survey, ring): `(par ((a (symmetric g1)) (b
  (symmetric g2))) …)`, two of ring's layouts, which are `spin` alone
  and so accepted as they are.
- **Happened:** the same answers; 10 ms for 10 to 11 ms in sequence, two
  runs each, on a machine of 128 cores
  (`docs/survey-fx26-features/front-etc/par-time.fx`).
- **Stands:** open, not isolated: the work may be too small, or the
  branches may share a thread.

### 47. A table by identity that was in a heap dump: a write faults, a key is lost

- **Happened** (2026-11-30, pulling Fixpt 4fbd1a81): ratfink, started
  from its dump, ended by signal 11 at the first `mapping-set!` on
  `reader.fx`'s global table of places; from source it ran. Reduced
  (`docs/requests/fixpt-mapping-in-dump/1-set-after-resume.fx`, seven
  lines): the table's index was a bytevector, which a dump maps
  read-only.
- **And:** a key set before the dump is not found after the resume, with
  no failure (`2-found-before-missing-after.fx`: run exits 0, resumed
  exits 1). Not known to be new.
- **Instead:** the first patched in Heist's Fixpt (`FIXPT-CHANGES.md`,
  F10: the index a flat array; 3% on the table benchmark). The second
  not: Heist's dumped tables are empty.
- **Stands:** `docs/requests/fixpt-mapping-in-dump.md`.
- **Fixed** in Fixpt b92fccc7 (TODO §329), both: an object whose suffix
  may be written (a bytevector, a string) no longer goes to an image's
  read-only half, and a table's stamp counts a heap's moves, a load of
  an image among them. Both repros exit 0 on Fixpt as it comes; F10 is
  dropped.

### 48. A module's small member that reads a field, called from a program, costs the caller its native code

- **Happened** (2026-12-02, Fixpt b92fccc7; writing `kit/tables.fx`): a
  program importing `table-count`, `(- (get (extract t #:count)) 1)`,
  and calling it: `; not in the native convention yet, so `main` runs as
  cellular code: `main` has no register code`, on standard output, the
  answer right. Reduced to a member that is `(extract t #:count)` alone
  (`docs/requests/fixpt-inlined-member-extract/`); with no `extract`,
  no message; from a `.fasl` the same.
- **Instead:** `table-count` calls a hidden member for the field; a
  member that names another is not inlined.
- **Fixed** in Fixpt b7396c3a (its TODO §331), answering
  `docs/requests/fixpt-inlined-member-extract.md`: the repro writes
  nothing, from source and from a `.fasl`; `fixpt run`'s notes go to
  standard error. kit's hidden member is gone (`htable-count` reads the
  field itself).

### 49. A module file runs slower loaded from source than from its `.fasl`

- **Happened** (2026-12-02, b92fccc7): the table benchmark on
  `kit/tables.fx`
  (`docs/requests/fixpt-style-costs/4-structured-keys/hashcons-kit-table-big.fx`),
  three runs each: 0.28 s with `kit/tables.fasl` there, and with an
  unused member added to the file; 0.36 to 0.37 s with no `.fasl`, and
  0.29 to 0.36 s by variants of the file. So from source it is slower
  and moves with placement; from the `.fasl` it did not move.
- **Stands:** open, not isolated: no profile taken, and it may be what a
  `.fasl` keeps of its small members (§326) that a load from source
  does not. Heist's programs run from `.fasl`s and dumps; it matters
  for measuring: compile a library before timing a program on it.
- **Met again** the same day, as a failure: after edits to kit and
  `bin/heist-compile kit ratfink`, then `bin/heist-compile all` (no
  `--force`), vault (run from source, on front's `.fasl`s) wrote `` `main`
  runs as cellular code: `main` makes a closure of `main/serve@33657` has
  no register code``, each time, and `web::vault` failed; from source
  four `web::` tests timed out. `bin/heist-compile --force all` twice,
  the sources the same: all 417 pass. So what a file's `.fasl` is
  depends on whether the files it loads had current `.fasl`s when it was
  compiled. Not reduced. CLAUDE.md now says `--force`, twice, after a
  change to kit.

### 50. An effect named in a module parameter is not taken by another file's type

- **Tried** (2026-12-02, Fixpt b92fccc7): ratfink's tables of terms as
  kit's `(htable k v rf-st @rf)`, `rf-st` being `core.fx`'s
  `define-effect`, which `term.fx` has through `(module-parameters ((m-core
  (load-moduleof "core.fx") #:unqualified)))`.
- **Happened:** `a (subr e (…) int) is expected here, and this is a (subr
  (maxeff …) (…) int)`: the type's `e` is left a variable. With `(proj
  make-htable … rf-st @rf)`: `` `e` is bound as a Effect, and the
  description given is not one``. Reduced
  (`fx26-surprises/effect-alias-through-parameter/`: `fixpt check
  --module user.fx` is refused; `user-written-out.fx`, the effect
  written out, and `local-alias.fx`, the effect named in the file
  itself, are not). A `subr` takes the same name, and a type defined in
  the same file takes it.
- **Instead:** the effect written out once, in a type of `term.fx`'s own
  (`keyed`).
- **Stands:** fixed by Fixpt c25e269b (its TODO §335; the repro run 2026-12-16 at 8c7cc5cc). Before: open; small.

### 51. A large table of ints has no home the collector leaves alone that is as fast as an array

- **Tried** (2026-12-03, Fixpt ad3fd59d, x86_64; `kit/bdd.fx`'s nodes,
  `docs/bdd.md`): a decision diagram's nodes, millions of triples of
  small ints, read at random in the hot loop.
- **Happened:** written first, without a second thought, as three
  `(arrayof int r)`. That is an array of tagged words, which the
  collector reads and moves as it does any array: of 11 queens' 4.2 s,
  0.26 s is collections (132 M words copied); in an arena (`letrena`)
  nothing is copied, and the 5 minor collections still take 0.24 s, the
  arena's chunks being roots read whole. The homes for raw bytes, which
  the collector need not read, are each slower to reach
  (`docs/fx26-surprises/suffix-ints-slower/run.sh`: 50,000,000 writes
  and reads of an int, less 0.04 s of start; the same at 4 KB and at
  16 MB):
  | | seconds |
  | --- | --- |
  | `(arrayof int r)`, `array-ref` and `array-set!` | 0.34 |
  | a bloblet's suffix as `(arrayof i32 finite)`, `blobref-index` | 0.61 |
  | a bytevector, four `bytevector-u8-ref`s an int (it has no wider read) | 0.88 to 1.05 |
  | a bloblet's suffix, a blobref made at each place: `(blobref-at b i)`, `i` computed | 1.8 |
  A profile of the last has `fixpt_native::direct::callout` 38% and a
  primitive calling `Heap::suffix_ref`: `blobref-at` of an offset that
  is not a literal is a call out of native code. `blobref-index` is in
  line, and finds its owner's header at each read. The diagrams' kernel
  with its nodes in suffixes (`docs/bdd/kernel-suffix.fx`): 11 queens
  3.18 s for 2.50 s with arrays (`blobref-at`: 9.5 s), though it has
  half the memory to go through.
- **Instead:** arrays of ints, and the collector's quarter second.
- **Stands:** open; no request yet. What would serve, any one: an array
  of ints (or of `i32`) the collector knows holds no pointer; a
  bytevector read 32 or 64 bits at a time; `blobref-index` at
  `array-ref`'s cost, and `blobref-at` of a computed offset in line.
- **Fixed** by Fixpt c25e269b (2026-12-16; its TODO §335, 6, and §337,
  1), the first two both given. The same run (`flat.fx`, `bytes32.fx`
  beside the others; seconds with start, at 4 KB and at 16 MB):
  | | 4 KB | 16 MB |
  | --- | --- | --- |
  | `(flatarrayof i32 r)`: `make-flatarray` of `(i32-flat)`, `flatarray-ref`, `-set!` | 0.35 | 0.35 |
  | a bytevector, `bytevector-s32-ref` and `-set!`, `'little` | 0.33 | 0.49 |
  | `(arrayof int r)` | 0.39 | 0.44 |
  | `blobref-index` | 0.66 | 0.67 |
  `kit/bdd.fx` is not moved to flat arrays yet (`TODO.md`).

## Tried, and found neither

For the record, so that they are not tried again as if new: `letrena`
for a procedure's scratch arrays (alibi's `on-cycles`): no difference in
time, 0.153 s and 0.154 s; the gain is the type. `quasiquote` for code:
the same datum, character for character. `(oneof false procedure)` for
"code or none": works, no cost seen. `define-generative`, `sumof`
results, `poly` over a caller's effect, an abort to a prompt from a
callback, two makings of a module: all worked at the first try
(`docs/alibi.md`, "As a library"). Two `syntax-rules` macros with
signatures (kit's `do-each`, `map-each`) in place of 76 loops: the
ground text of every test program the same, and the times (60 queens
0.250 s for 0.250; paths 0.210 for 0.210). Fixpt's typed `match`
(syntax types, `,x` binders; kit's `match.fx`): in a module file, with
quasiquote in the bodies, at the first try; with symbols tested first
(entry 38), a dispatch of thirty clauses as fast as the chain of
`string=?` it replaces (0.34 s and 0.32 s).
An arena (`letrena`) for kit's decision diagrams (2026-12-03,
`docs/bdd.md`): the library with a `(place r)` in its store and
`rmake-array` for every array, at the first try; 11 queens 4.11 s for
4.14 s on the heap. The collector's time moved, and did not go: no major
collection and 0.5 M words copied (from 43 M and 89 M), but 0.24 s in 5
minor collections, the arena's chunks being roots (0.26 s before).
