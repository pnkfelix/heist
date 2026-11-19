# Survey: modules and macros in Heist's FX-26

## Scope and method

- **Question:** where Heist's FX-26 could make better use of the
  first-class module system, and of the macro system (`syntax-rules`,
  and the explicit-renaming and syntactic-closure transformers), with
  explicit contracts.
- **When and against what:** 2026-11-16, against Fixpt 05854885.
- **How:** each subsystem was surveyed on a copy of the tree. Each
  candidate was prototyped and tested there, and nothing here has been
  applied to Heist yet.
- **Tests used for each subsystem:**

  | Subsystem | Tests |
  | --- | --- |
  | editor | key-driven sessions compared byte for byte, `tests/run.sh`, `ui.sh` |
  | ratfink | its FX-26 tests, shakedown's examples, its options, 21 corpus programs |
  | combo | its 31 cases |
  | casing | its 23 cases |
  | s7st, the CFA | their 13 tests each |

- **Measurements:** unless marked *(checked)*, a size or time below is
  from the prototype, not measured again by me.
- **Refusals:** what Fixpt refused, or does badly, is in
  `docs/requests/should-work.md` (24 entries). I ran each of those again
  myself.

**In short:**
- The largest gains are in the modules, not the macros. Most files export
  far more than any client uses, and `hide` on the unused values speeds
  start-up from `.fasl`s by 10–20%.
- The big earlier macro rewrite (`docs/macros.md`) already took most of
  the repetition that `syntax-rules` can reach. What remains is a few
  families worth 1–5 KB each, some of which need explicit renaming.
- The ratfink `.fasl` problem has a simpler cause than we thought
  (M1).

## Modules

### M1. ratfink: compile `main.fx` by itself, and drop `ratfink/no-fasl` *(checked)*

- Compiled in one `compile-file` call with `fx26.fx`, `main.fasl` is 5.99
  MB. Compiled by itself, it is 511 KB.
- With the small one, ratfink without its dump starts in 0.7–0.8 s and
  gives the same FX-26 reports.
- So the 18 parameters were not the cause. This is a Fixpt
  `compile-file` bug (should-work 21), and `fixpt-fasl-run.md` needs
  correcting.
- The fix in Heist is one change in `bin/heist-compile`'s ratfink target.

### M2. `hide` what no client uses: the clearest win

**Done** 2026-11-18 (`tools/hide-unused.py`): 1,393 definitions hidden in
the editor, combo, ratfink and casing (not kit, a library, or s7st and the
CFA, programs). `.fasl`s: editor 7.60 → 6.74 MB, combo 6.72 → 5.78,
ratfink 10.75 → 9.46, casing 2.59 → 2.43. Start-up without a dump,
interleaved medians: editor 965 → 835 ms, combo 418 → 389, ratfink 922 →
863, casing 347 → 330. Ratfink's FX-26 reader now splices `hide`s.

| Subsystem | Exported, used by no later file | `.fasl` | Start-up from `.fasl` |
| --- | --- | --- | --- |
| editor | 714 exported, 305 used (353 hidden) | 7.78 → 6.74 MB | 0.87 → 0.70 s |
| ratfink | 607 values hidden | 11.14 → 9.73 MB (`main` −45%) | 0.64 → 0.57 s |
| combo | `sat.fx` 155 exported, 56 used; simplex 78 of 94 unused; blast 55 of 66; smtlib 60 of 80; elim 45 of 49 | −13% | unchanged (0.35 s) |
| casing | `model.fx` ~189 exported, 10 used | −70 KB | 0.36 → 0.33 s |

- Every file's module type becomes the interface its clients actually
  use. In combo, that also relieves the pressure to keep names distinct
  across files.
- Each subsystem had a tool to generate the change: `hide.py`,
  `hide-unused.py` and `hide_rest.py`.
- **Limit:** types can't be hidden when an earlier type names them
  (should-work 15). Each prototype hid values only. Since those types are
  transparent, little is lost.
- A dump resumes in 0.04 s either way, so the gain shows only without a
  dump: after a change, in dump builds, and in tests run with
  `HEIST_NO_DUMP=1`.

### M3. `restrict` module parameters: only where a file takes many and uses few

- `restrict` narrows a parameter to the names the file uses. Fixpt
  accepts this, including a restricted module passed on to a later
  `load-moduleof`.
- It shrinks `.fasl`s but doesn't speed start-up, and it grows the
  headers:

  | Subsystem | `.fasl` | Start-up | Header |
  | --- | --- | --- | --- |
  | editor | 7.78 → 5.99 MB | 0.88 → 0.90 s | 12.8K → 22K characters |
  | combo | 6.88 → 5.51 MB | unchanged | — |
  | ratfink `main.fx`'s 18 parameters, to the 37 names it uses | `main.fasl` 516 → 168 KB | — | — |
  | casing's `m-sat`, to 12 names of ~150 | −48 KB in each of 3 files | — | — |

- In combo, `main.fx` names nothing of 8 of its 14 parameters, and
  `serve.fx` uses only 3 of its 11. They exist only to type later
  parameters.
- **Recommendation:** restrict only the hubs whose parameters are mostly
  unused: ratfink's `main.fx`, and combo's `main.fx`, `serve.fx` and
  `smt.fx` (590 KB of combo's 1.37 MB gain).
- Doing all of it by hand isn't worth the upkeep. It would be better as
  Fixpt work: `compile-file` writing only the names that are used, or
  `restrict` inferred (should-work 11).
- **The real cost is the chains themselves.** Each `load-moduleof`
  restates every module before it: 132 entries in the editor, the same
  18 lines in 8 ratfink files, and 7 files in combo. Neither a macro nor
  the module system can shorten them today (should-work 11).

### M4. Structure that is wrong today

- **combo/simplex.fx:31–32** loads `fx26:table.fx` unhidden, so `blast.fx`
  and `smtlib.fx` get tables through `m-simplex`. They should load it
  themselves.
- **combo's stateless files** could be loaded directly rather than
  passed as parameters. Only `term.fx` (the term store) and `serve.fx`
  hold state, so `dimacs`, `elim`, `simplex` and `sexp` don't need to be
  parameters. `main.fx` would go from 14 parameters to 8, and `serve.fx`
  from 11 to 7.
  - Use `(hide (define m (load-module …)) (import m …))`, not `include`:
    `include` copies the loaded file's code into the client's `.fasl`.
    *(checked: a 962 KB client against 67 KB; should-work 22.)*

### M5. Shared code that belongs in one place

- **The line protocol: four copies.** Escape, unescape, request parsing
  and answer joining are each written in `s7st/main.fx:81`,
  `cfa/serve.fx:89` and `:343`, `editor/scheme.fx:114` and
  `combo/serve.fx:47`.
  - A pure `wire.fx` prototype round-trips tabs, backslashes, newlines and
    empty fields.
  - `docs/kit.md:22` deliberately leaves "a protocol's escapes" to each
    program. With four copies I would reverse that, or put the file
    beside kit.
- **Array growth: eight copies**, in `combo/sat.fx:57–103`,
  `combo/simplex.fx:87, 93` and `casing/circuit.fx:55, 60`. A
  polymorphic kit `array-grow` was prototyped and works.
- **Missing from kit:** `make-list` and `iota` (casing's `repeat` and
  `range`), and `datum->string` (casing's `shown` and s7st's
  `s7-datum-text`).
- **Written by hand though kit has them:** casing's 8 lookups are kit's
  `find`, `member-string?` is `member?`, and `same-ints?` is `list=?`.
  Combo has small copies of list helpers too.
- **Kit's own exports:** `digit-zeros`, `char-names`, `bit-bound`,
  `digit-chars`, `two-to` and `hex-digits` are exported but unused.
  `hex-digits` duplicates `chars.fx`'s `hex-string`.
- **`say`/`say-err` (4 copies) and the FX-26 reader wrapper (3 copies):**
  sharing them would break kit's rules (no I/O, no parameters). Left as
  they are.

### M6. s7st: one type family for staged code's interface

- `s7-tables`, about 60 procedures, is written out field by field twice
  (`lower.fx:427` and `:439`), and its names a third time.
- One `(define-type (s7-tables-of (value type) (global type) (lams type))
  …)` replaces both. `stage` accepts it, speed is the same, and the file
  goes from 48.7 to 44.8 KB.
- A new runtime operation is then added in two places, not three.

### Not recommended

- **Turning s7st or the CFA into modules.** The editor runs them as
  separate processes, which protects it from Scheme code that never
  ends. The CFA uses 62 of s7st's ~700 names but reaches into the
  expander's internals. Both resume dumps.
- **A module type for combo's theory interface.** There is one theory,
  installed at run time. A prototype works but adds ceremony.
- **`define-generative` for the large records** (combo's solver, the
  editor's frame and buffer, casing's model). That means rewriting
  hundreds of `extract`s, and `hide` gives most of the safety.

## Macros

Every contract below was accepted by Fixpt in a prototype. Where a
contract had to take an unusual form, I say so.

### X1. Explicit contracts on the macros Heist already has

- **`when` and `unless`**, and the alternate names `if-so` and `if-not`:
  `(macro (_ c @ expr e @ expr ...) expr)`. Tested in combo, ratfink,
  casing and s7st, in files with and without parameters.
- **`loop` and `iterate`**, *(checked)*, with the template unchanged:
  ```scheme
  (macro (_ go @ bvar desc cs @ ((x @ bvar desc expr) ...) desc body @ expr) expr
    (bind go in cs) (bind (x ...) in body) (bind go in body))
  ```
  - The facts must be in this order, innermost ring first
    (should-work 2). Three surveys concluded it couldn't be written.
  - The editor applied it to `frame.fx`'s 16 loops, and ratfink applied
    the Herman-form version to all 14 of its definitions. Both gave the
    same output.
  - **Don't** change the template to make the contract easier to state:
    ratfink tried `((letrec … go) i ...)`, and its corpus ran 40% slower.
- **`def-prim`** (s7st): accepted with a contract.
- This doesn't make the code shorter, but each definition is then held
  to the binding structure it claims. It is a mechanical change to about
  60 definitions.

### X2. editor: `define-frame-command` and `define-buffer-command`

**`define-frame-command` done** (2026-11-18, Fixpt e5a55c09), with
`frame-lambda`: 58 commands and 20 lambdas, 5,865 characters
(`docs/macros.md`, "The editor's commands"). `define-buffer-command` and
`define-buffer-msg` done too: 57 commands, 3,472 characters; `frame.fx`'s
4 left (`fixpt-macro-imports-2.md`, item 4).


- They replace 58 frame commands of the form `(subr pure (…) frame-action)
  (lambda (…) (lambda ((fr (actor frame)) (f frame)) …))`, and 49 buffer
  commands of the form `(lambda ((b buffer)) …)`.
- New form: `(define-frame-command (listing-visit (other bool)) (fr f)
  body)`.
- The contract needs a `letrec-shape` node for the pair `(fr f)`
  (should-work 1):
  ```scheme
  (macro (letrec-shape ((pair (p (fr @ bvar f @ bvar) (export fr f))))
           (_ (name @ bvar (x @ bvar desc) ...) ps @ pair body @ expr))
         (defn name)
    (bind ps in body) (bind (x ...) in body) (bind name in body))
  ```
- Applied to the 91 commands in the files where it pays for its ~500
  characters: about 4.1 KB net, and one indentation level less in each.

### X3. s7st: `want`, a tag check that fails with `s7-wrong`

**Done** (2026-11-18, Fixpt e5a55c09): 106 sites, 5,940 characters; start-up
without the dump 0.62 → 0.70 s, from it unchanged (`docs/macros.md`,
"s7st's `want`").


- It replaces `(tagcase (car a) (str s BODY) (else y (s7-wrong
  "string-length" "a string" y)))` with
  `(want "string-length" str s (car a) "a string" BODY)`.
- 105 uses in `prims.fx` and `table.fx`, about 4.7 KB.
- It needs explicit renaming, because `syntax-rules` refuses a tag that
  a use gives (should-work 5). The contract is `(macro (_ expr label x @
  bvar expr expr body @ expr) expr (bind x in body))`.
- Start-up from source goes from 3.62 to 3.72 s. The dump hides that.

### X4. Copying a record with some fields changed: `product-with` and `define-updater`

**Done** (2026-11-18): `kit/records.fx`; `define-updater` in module files
since Fixpt e5a55c09, applied in casing, the editor and ratfink
(`docs/macros.md`, "Records").


- **Where:**
  - casing: 24 sites over 6 records;
  - ratfink: 9 option setters, which copy `(f (extract o f))` 72 times;
  - elsewhere: 65 sites, among them `editor/buffer.fx` (12),
    `cfa/scheme.fx` (6) and `s7st/analyze.fx` (4).
- `syntax-rules` can't compare field names, so `product-with` is an
  explicit-renaming macro with a contract:
  - contract: `(macro (_ e @ expr (data ...) (label v @ expr) ...) expr)`;
  - a field given that the record doesn't have is refused.
- `define-updater` is a `syntax-rules` macro that defines one updater
  per record type, `(settings-but s (count #t))`. Its contract says
  which macro it defines.
- Both work in module files with parameters.
- **What holds it back:** each module file must define it itself (2.7 KB
  each, should-work 12), and a program that loads any procedural macro
  pays about 15 ms once (should-work 23; casing pays it already). Net today: casing 0.5 KB, ratfink's
  `main.fx` 1.1 KB.
- It is worth doing once module files can import macros. s7st and the
  CFA could import it now, but for the path bug (should-work 13).

### X5. Smaller families

| Macro | Where | Saves | Notes |
| --- | --- | --- | --- |
| Registration tables, `commands!`, `keys!`, `buffer-keys!`, `docs!` | editor: 96 + 42 + 67 + 139 calls | ~2.7 KB | Contract `(macro (_ (expr expr) ...) expr)` |
| `def-fused-arith`, `-compare`, `-test` | s7st `machine.fx`, 13 definitions | 1.8 KB | Same speed. Needs `(bind f in op)`, since a `define*`'s value sees its own name |
| `prim-lambda`, `special-lambda` | ratfink: 82 and 23 headers | ~1.1 KB | Contract through a `letrec-shape` node (should-work 1). Worth it in `prims.fx` and `ports.fx` |
| `define-resettable` | the CFA's 20 state cells and `cf-reset!` | small | A reset can no longer miss a cell. Explicit renaming (should-work 9) |
| `def-get` | combo `sat.fx`, 15 getters | 471 characters | Contract `(macro (_ n @ bvar desc desc label) (defn n))` |
| `push!` | combo, 11 × `(set (extract r f) (cons x (get (extract r f))))` | ~300 characters | Not prototyped |
| `key-table` | editor `frame.fx`, 42 entries | 1.4 KB | A procedure would save nearly as much |

### X6. A shared `kit/macros.fx`

- It would hold `loop`, `when`, `unless`, `product-with` and
  `define-updater`.
- It works today for programs that import it with `import-with-syntax`:
  a prototype imported it and used all of them.
- **What blocks it:**
  - in the module files, where nearly all of Heist's code is,
    `import-with-syntax` is refused (should-work 12);
  - in s7st and the CFA, the path bug (should-work 13). They would also
    need the macro to be called `iterate`, as three s7st files bind
    `loop`.

## Not macros, found along the way

- **FX-26's `case` already dispatches on strings**, so no `string-case`
  macro is needed.
  - The casing prototype rewrote 103 clauses in `model.fx` (−1.2 KB).
  - Across Heist there are 689 clauses that compare one variable with
    literals, using `string=?`, `char=?`, `=` or `eq?`. For example,
    `combo/blast.fx` has 39 and `cfa/fx26.fx` 32.
  - Conversion tool: `cond2case.py`, in the casing prototype's `tools/`
    directory.
- **`string-append` takes any number of arguments**, yet is nested 81
  times (casing 58, combo 23).
- **Procedures in place of repeated calls:** casing's `(error
  (string-append "casing: " msg (shown d)))` (about 20 times), and
  ratfink's `(fail! ctx 'error (describe-call src …))` (49 times).

## Suggested order

1. **M1:** a one-line change, which also settles the open `no-fasl`
   question.
2. **M2**, `hide` the values no client uses, in every subsystem:
   generated by tool, behaviour unchanged, faster start-up.
3. **X1**, contracts on the existing macros.
4. **`case` for string dispatch**, then the larger macro families: X2,
   X3, and X5's registration tables.
5. **M3, M4, M5 and M6** where they pay.
6. **X4 and X6** once module files can import macros. Until then they
   cost about as much as they save.

The prototypes, tools and the agents' full reports were under
`/tmp/claude-1000/-home-pnkfelix-Dev-LangPlay-heist/9f538c61-9f68-48bd-a66b-61417861f29b/scratchpad/survey/`. That directory is temporary and won't last beyond this session.
