# A survey of Heist for uses of FX-26's features

**Since** (Fixpt 4fbd1a81, the same day): tables are `mapping`, not
`eqtable`; a lookup can be made in an `attempt`, a generative type can
be a key, and a table can be walked. So what this survey calls blocked
by entries 39 and 40 no longer is (`docs/fx26-surprises.md` has each);
its text and its experiment files are as they were written.

**And since** (Fixpt 3d3fb596, 2026-12-01): what this survey says of
quoted symbols is wrong. Its benchmark called `string->symbol` in four
of its tests; a quoted symbol in a test costs what an int does (entry
42, withdrawn). So combo's operators could be symbols as well as a
datatype. A module file's small procedures are now inlined (entry 35).

2026-11-30, on Fixpt 799d0ed5. Every program but alibi (done by hand the
days before: `docs/alibi.md`, "What of FX-26 it uses") was read against
the catalogue of `.claude/skills/fx26-features/SKILL.md` by six
surveyors (agents), one a part, each told to read only, to count before
claiming, and to try its best candidates in small files. Their reports
are below as they came, but for paths. Their files are in
`docs/survey-fx26-features/PART/`; a file that loads one of Heist's
modules names it by its absolute path on the machine it was run on.

**These are candidates, not decisions, and nothing was changed.** What a
report says "ran" was run by its surveyor with `fixpt eval` or `fixpt
run`, on small models, not on the program. The results that were
surprises were run again afterwards and are entries 39 to 46 of
`docs/fx26-surprises.md`; nothing else here was checked a second time.

## Across the parts

What several surveyors found, each for itself:

- **"None" as `-1`, `""` or a list of none or one**, where `(oneof false
  T)` says it: the editor (146 `-1`, 133 tests against `""`, 15 hooks),
  the CFA (59 `-1`), ratfink, casing (27), vault and front, combo. Small
  and local each; the checker then refuses the forgotten test. A value
  of such a type is not narrowed by `if`: by `int?`, `string?`,
  `procedure?` or `typecase`.
- **Names as strings where the set is closed**: combo's 39 operators (95
  `string=?`), the CFA's labels and primitives, the editor's buffer
  kinds (55 literals), casing's multiplicities, ratfink's operators and
  check kinds, ring's integer codes. As sums, a dispatch that forgets
  one is refused. combo's measured: 0.22 s by strings, 0.13 s by a
  datatype. Not as quoted symbols compared one by one (entry 42).
- **Tables by value** (`(make-eqtable (identity-of T))`): faster and
  shorter for keys of ints or small products (the CFA's 0.32 s to 0.05
  s; combo's text keys 0.55 s to 0.21 s; ratfink's no slower), slower
  for casing's lists of ints at size (entry 41). Three limits: a lookup
  is a write of the keys' region, so not in an `attempt` (entry 39); a
  generative type is no key (entry 40); a table cannot be walked.
- **Errors passed back by hand**, where an abort to a prompt would do:
  s7st's built-ins (some 280 wrappers), combo's SMT-LIB reader (21
  tests, 56 calls), casing (72 `error`s, and one bad command loses the
  others' answers), the editor's JSON and regexp readers, ring's
  conflicts. The tag made in a `letregion` and passed down leaves no
  trace in the type (combo's and the editor's experiments).
- **Time limits**: the editor's turn is cancellable already, so a limit
  on it is one form (ran; the best single candidate of the survey).
  ring's layouts are too, as they are. combo, and so alibi, casing and
  ratfink, need the region as a module parameter *and* the clock out of
  the solver's effect (entry 27, met again): some 300 edits in combo.
  The CFA needs its 86 global cells made a run's own.
- **Integers that mean different things**: generative types for the
  CFA's eleven kinds of number, combo's terms and literals, the editor's
  activities and revisions, front's connections and vault's boxes,
  casing's circuit values. Each ran in a model and refuses the mix-up;
  each is most of its program's signatures. Best done with other work
  on the same files.
- **Code or data built by `list` and `cons`**: `quasiquote` for s7st's
  `lower.fx` (some 50 forms), casing's formulas (36), JSON in front and
  vault (14); a `quasiquote` of ratfink's own over its values (123
  sites, 5,400 characters saved).
- **Speed, measured in models**: a module file's small procedures cost
  twice a program's, and a macro gets it back (combo's `lit-neg`,
  `lit-var`: entry 35, now isolated).

**Faults of Heist's own found on the way** (not FX-26's): kit's
`define-updater` refuses records whose labels are keywords, with a
message that points elsewhere (`kit/records.fx:33`; front, vault and
ring all use keywords); casing accepts `(= (+ 1 2 3) 3)` and ignores
the extra operand, fails with `car or cdr of a non-pair` on `(not)`, and
loses every earlier command's output on any fault; casing's solver has a
deadline it never sets (`combo/sat.fx:1127`); combo's `check-model`
allocates two arrays of every term for each assertion; `docs/macros.md`
counts 95 arms in casing where there are 110; stale comments at
`editor/process.fx:17` and in `docs/combo.md`.

**Where there is little to gain**, by the surveyors' own word: `stage`
anywhere new (nothing else interprets in a hot loop, and a stage is 17
ms); `par` for speed (ring: no gain seen); blueprint; `allof` (no use
found in any part).

## The editor

Editor survey (`editor/*.fx`, 34 files, 11,991 lines). Read-only in the repository; nothing compiled or tested there. Experiments are in `docs/survey-fx26-features/editor/`, all run with `fixpt run FILE` on the vendored binary.

**In short:** the best candidate is a time limit on a turn, which also gives C-g inside a turn; it ran. Two attractive ideas are refused inside a turn (a table lookup, and direct-style minibuffer commands by continuations), and both look like new entries for `docs/fx26-surprises.md`.

The editor has no `define-generative`, no prompt or abort, no `letregion`/`letrena`, and no table of any kind. The grep hits for those names are the lists of form names in `syntax.fx` and `frame.fx`. It has one `define-datatype` (rope), one `stage`, one `attempt`.

#### Candidates, best first

#### 1. A time limit on a turn, and C-g inside one (`attempt-within`)
- **What:** `run-one` runs a turn under `attempt`; make it `attempt-within`. When the time is up, look whether a key waits; if none, run the turn again from its start with twice the time.
- **Where:** `core.fx:222` (the one `attempt`), `main.fx:64-71` (C-g, read only between turns). `eval.fx:26` and `docs/fx26-for-yank.md:344` both list "a form that does not end hangs the editor" as not yet.
- **Why:** a user form that loops, or a regexp that backtracks badly, freezes the editor today. Turns are already cancellable by type, so this is one form.
- **Checked:** ran.
  - `e1-turn-limit.fx`: a turn of exactly `turn-eff` that loops forever gives `stopped: over its time` at 50 ms; a quick one and a failing one behave as before.
  - `e1c-cg-in-turn.fx`: the retry-with-doubling loop with `stdin-ready?` gives `given up at a key, after tries: 6` on an endless turn.
  - `e1b-race-key.fx`: racing the turn against `read-byte` is refused, as expected: "a `race` branch may be stopped half way ... and this one has (io stdin)".
- **Cost and risk:** about 15 lines in `core.fx`, plus `(io stdin-poll)` in the scheduler's effect. The web front end needs its own "is input waiting" procedure. Long idle turns (index, syntax of a big file) need a limit per scheduling class. A retried turn costs at most twice the work. Timing-driven UI tests could move.

#### 2. `(oneof false T)` in place of `-1`, `""` and lists of none or one
- **What:** three sentinels become one union, narrowed by `int?`, `string?` or `procedure?`.
- **Where and count:**
  - Hooks set later, kept as a list of none or one: 15 of the 38 one-line `(ref (listof …) @ed) (new nil)` definitions are set with `(set X (list …))`, e.g. `buffer.fx:151-154` (`paren-matcher`), `buffer.fx:147` (`view-maker`).
  - `-1` for "no position": 146 literal `-1` tokens, 21 docstrings that explain one. `buffer.fx:172` (`#:mark`), `buffer.fx:176` (highlight), `sexp.fx:95-126` (`sexp-end`; `(< e 0)` occurs 22 times).
  - `""` for none: 133 `(string=? x "")` tests. The commonest are `name` 11, `n` 10, `file` 9. `keymap.fx:70` (`binding-name`), `buffer.fx:182` (an outcome's message), `resolve.fx:30` (`atom-symbol`).
- **Why:** forgetting the test becomes a type error. `keys.fx:21`, `terminal.fx:45` and `core.fx:124` already do this.
- **Checked:** ran `e4-hooks-mark.fx` (a hook in a ref as `(oneof false matcher)`, a mark as `(oneof false int)`). The misuse in `e4b-misuse.fx` is refused: "argument 2 is a (oneof false int), where a int is expected".
- **Cost and risk:** large if done whole. Do the 15 hooks first (mechanical, about 45 lines), then the mark and highlight, then `sexp.fx`. Leave `""` where empty text really is the value (the echo area).

#### 3. A buffer's kind as a sum; "a name or a kind" as a union
- **What:** `#:kind string` (`"<fx26>"`, `"<scheme>"`, `"<listing>"`, `"<image>"`, `""`) becomes a `sumof`. `define-buffer-key!`'s first argument becomes `(oneof string kind)`.
- **Where:** `base.fx:84-91` (`file-kind`), `buffer.fx:170`, `keymap.fx:76-85`. 55 such literals in 13 files (`files.fx` 20, `scheme.fx` 8).
- **Why:** a misspelt kind is refused, and a `tagcase` says which kinds it forgot. The angle brackets exist only to keep kinds from colliding with buffer names.
- **Checked:** ran `e3-kind.fx` (lookup by name or kind, told apart by `string?`, kinds compared by `eqv?`). `e3b-kind-misuse.fx`: "this `tagcase` has no arm for image, plain".
- **Cost and risk:** about 60 sites, mechanical. The snapshot carries the kind to views and to user code in `eval.fx`, so check what staged code sees.

#### 4. Generative types for identifiers
- **What:** activity numbers, a buffer's revision, window ids, process ids and CFA request keys are all bare `int`.
- **Where:** `core.fx:45,82-85,257` and `main.fx:36`; `#:revision` is at 75 field sites in 9 files; `process.fx:49`; `cfa.fx:62`.
- **Why:** an activity cannot be passed where a revision or position is wanted. Revisions are only compared and incremented, so sealing costs little.
- **Checked:** ran `e5-core.fx` with `e5-main.fx` (a module with `(define-generative activity int …)`). `e5-misuse.fx`: "argument 1 is a int, where a core..activity is expected".
- **Cost and risk:** "an activity or none" cannot be a `oneof`; it must be a sum. This is surprise 25 met again (`e5-core-oneof.fx`): "a activity cannot be in a `oneof`: its shape at run time is not known". Activity alone is about 20 lines in two files; revision about 75 sites.

#### 5. Parse errors leave by an abort to a prompt
- **What:** the JSON and regexp parsers pass `#:bad` back up by hand at each level; use a prompt tag in a `letregion`.
- **Where:** `json.fx:207-241` and `regexp.fx:68-200`. 10 arms of the shape `(#:bad m (sum #:bad m))`, counted by script (json 3, regexp 7).
- **Why:** the inner readers return a plain value and position, and the nesting flattens.
- **Checked:** ran `e6-parse-abort.fx`, a recursive reader with the tag made inside `letregion`. Its declared type is still `(subr spin (string) result)`, and it runs inside an `attempt`.
- **Cost and risk:** two functions rewritten, about 150 lines. Messages must stay word for word: the tests compare them.

#### 6. Form heads as symbols, dispatched by `case`
- **What:** `resolve.fx` turns every head into a string and walks a `cond` of `string=?`. Keep the symbol as `(oneof false symbol)` and use `case`.
- **Where:** `resolve.fx:30-34` (`atom-symbol`, 27 uses), `resolve.fx:280-360`. 34 `(string=? head "…")` tests and 5 `(member? … string=?)` lists there; 5 more in `syntax.fx`.
- **Why:** no string made per form on every revision of a buffer; shorter. Speed not measured.
- **Checked:** ran `e8-heads.fx` on plain datums. Not tried on the reader's `syn` atoms.
- **Cost and risk:** one file, about 60 lines. Binder names stay strings.

#### 7. kit's list procedures and `do-each`/`map-each` for hand-written loops
- **What and count:** of 237 `loop`/`iterate` forms (counted by `countloops.py`, which parses the files):
  - 17 are exactly `map-each`, 8 exactly `do-each`.
  - 24 are find-first, 25 are filter or remove, 7 are replace-one: `kit/lists.fx` already has `find`, `filter`, `remove`, `filter-map`.
  - `letrec` loops were not counted.
- **Where:** `process.fx:53-73`, `buffer.fx:118-131`, `core.fx:88-105`.
- **Why:** characters saved, within the macro rule (the macros exist already).
- **Checked:** counted only; not rewritten or timed.
- **Cost and risk:** mechanical with `tools/macros/rewrite.py`. Closures in place of loops: not measured.

#### 8. Regexp tests and classes as sums; the matcher as staged code
- **What:** `(#:test string)` and `(#:class (productof (#:name string) …))` hold one of 10 and 4 names; make them sums. Separately, the matcher interprets the tree over the whole buffer, which is the catalogue's case for `stage`.
- **Where:** `regexp.fx:28-40`.
- **Checked:** not run.
- **Cost and risk:** sums are about 40 lines. Staging is large; a stage costs about 17 ms (entry 34), paid at each key of an incremental search. Only for big buffers, and only after measuring.

#### 9. A time limit on `run-command!`
- **What:** it waits in a `pselect` on a host program's output and exit with no limit; add a `sleep-until` alternative.
- **Where:** `process.fx:176-190`; `terminal.fx:52-54` has the same shape with the limit.
- **Why:** a hung `mv` or `cp` freezes the editor.
- **Checked:** not run. About 5 lines; the process must be signalled on timeout.

#### 10. Small enumerations still strings, integers or symbols
- A running process's kind: 5 strings (`process.fx:49,111-118`).
- Scheduling classes 0/1/2 (`core.fx:59-61`): `set-class!` takes any int and indexes an array of 3.
- `take-inputs!` returns `'input`/`'news`/`'none` (`main.fx:55-76`).
- `s7-finished!` takes two strings, one empty (`scheme.fx:299-300`).
- Not run; the same shape as 3. Do them when the files are next touched.

#### 11. The command and key tables as `eqtable`: blocked
- **What:** each key rebuilds a list of 43 commands (`commands` is a procedure, `frame.fx:1002`), appends it to `more-commands` (`frame.fx:1053`), and scans by `string=?`, after up to four more scans in `keymap.fx:70-92`.
- **Checked:** ran `e2b-table-no-turn.fx` (works outside a turn) and `e2-table-in-turn.fx` (refused inside one; see surprises).
- **Instead:** build `commands` once as a value. Not measured.

#### 12. Minibuffer commands written straight down with composable continuations: blocked
- **What:** 23 `read-string`/`read-completing` sites each take a `then` callback (`files.fx:197,399,582`). An `ask` that captures the rest of the command would let them read top to bottom.
- **Checked:** ran `e7b-ask-no-attempt.fx`: query-replace with two questions, resumed in later steps with the frame as it is then, and the first question answered twice, all correct. `e7-ask.fx`, the same inside `attempt`, is refused (see surprises).

#### Surprises (files kept)

- **A table lookup cannot be done in a turn.** `eqtable-ref` and `eqtable-has?` have `(write kr)` even for string keys, where nothing is compared by identity. `e2-table-in-turn.fx`: "an `attempt`'s body may be stopped half way, so it must do nothing another could see, and this one has (write @k)". This rules tables out of the editor wherever a turn reads them, which is nearly everywhere. Not in the 38 entries.
- **Control on a named region is not cancellable.** `e7-ask.fx`: "an `attempt`'s body may be stopped half way ... and this one has (goto @ask)". The tag cannot be made in a `letregion`, since the continuation must outlive the turn. On the way there the checker's hint was accurate: "a `prompt` masks the control on its tag's region only where no free variable of its body names that region but the tag (a continuation resumed under it does)". Not in the 38 entries.
- **`equal?` does not take a sum** ("argument 1 is a kind, where a (mu %1 (oneof int f64 …)) is expected"); `eqv?` does.
- **`fixpt eval FILE` has a step limit.** It ended the endless-turn experiment with "evaluation step limit exceeded" before the time limit fired; `fixpt run` is needed. The brief says `eval`.
- **A program-level procedure that reads a global must say `spin`** ("may reach itself through a global: its type must say `spin`"). Only in experiment files; module files do not hit it.
- **Stale comment:** `process.fx:17-20` says Fixpt cannot wait for a process in a `pselect`; `process.fx:183`, `terminal.fx:52` and `web.fx:374` do.

#### Already uses the language well (do not propose again)

- `core.fx`: messages are closures; a turn's effect `turn-eff` is cancellable and runs under `attempt`; it is `poly` over the actor's state; its region and world effect are module parameters; `dequeue-of!` returns `(oneof false runner)`.
- Sums throughout (242 `tagcase`): `mini-state`, `completion`, `input`, `action`, `search-key`, `json`, `rx`, `file-kind`.
- `key` is `(oneof char symbol)`.
- Typed macros `define-buffer-command`, `define-frame-command`, `frame-lambda`, and `define-updater`.
- The layered module bundles (`lower.fx`, `mid.fx`, `upper.fx`).
- `eval.fx` and `view.fx`: user code and the live layout by `stage`.
- `rope.fx`: a datatype, immutable, so a failed turn changes nothing.
- No use for `allof` found: the editor walks Fixpt's `syn`, one sum, not a sum per sort.

## s7st and the CFA

Survey of s7st and the CFA for uses of FX-26's features. Read only; nothing in the repository was touched, compiled or tested. Experiments are in docs/survey-fx26-features/s7st-cfa (run with `fixpt eval FILE`).

Overall: the CFA has a lot to gain (it is integers, packed keys, strings and hand-reset globals nearly throughout). s7st already uses the language well; its gains are a few specific places.

#### Candidates, best first

##### 1. CFA: `eqtable` by value in place of `fx26:table.fx` with a hand hash and packed integer keys
- **What**: tables keyed by value. `(make-eqtable (identity-of int))`, or a structured key such as `(sumof (#:var (productof (#:v int) (#:c int))) (#:field …) (#:result int))`, replacing `make-table int-hash int-same` and the `(* v 16777216)` packing.
- **Where**: `cfa/engine.fx:44-51` (`int-hash`, `new-int-table`), `cfa/engine.fx:115-119` (`var-key`, `field-key`, `result-key`), `cfa/engine.fx:215` (`pair-key`). 24 tables (22 in engine.fx, `cf-globals` and `cf-labels` keyed by string); 33 `table-ref` and 22 `table-set!` sites in engine/core, 10 more `table-ref` in notes/serve; 8 occurrences of `16777216` (grep counts).
- **Why**: 
  - The packing collides silently once a contour, label or instance number reaches 2^24; a structured key cannot.
  - Four tables hold 0/1 as booleans (11 sites of `(= (table-ref … 0) 1)` or `table-set! … 0/1`); these become `eqtable-has?` or bool values.
  - `int-hash` multiplies a 2^40-size key by 2654435761, which is bignum arithmetic on every lookup.
- **Checked**: ran `e1-keys.fx` and `e1b-keys.fx` (same work, order reversed). 300,000 set+ref pairs over 35,000 keys, 4 and 3 runs:

  | table | time |
  | --- | --- |
  | `fx26:table.fx` with the CFA's `int-hash` and packed key | 320-330 ms |
  | eqtable keyed by the same packed int | 52-55 ms |
  | eqtable keyed by the structured sum, key allocated each time | 100-103 ms |

  The order of the three did not change the numbers. That is a micro-benchmark: the CFA's share of time in tables is not measured.
- **Cost and risk**: medium, mechanical for the int-keyed version (a day); structured keys touch each key maker. `eqtable-ref` writes the key region, which is already inside `cf-eff`. Notes are compared as text by tests; iteration order is not involved (neither table can be walked).

##### 2. s7st: built-ins raise by control, not by returning `(#:ok v)` / `(#:raise e)`
- **What**: a primitive's type becomes `(subr s7-eff (s7-values) s7-value)`, raising through `s7-raise` (already a handler call or an abort to `s7-tag`). `s7-out`, `s7-op` and the separate `s7-fast` entries, whose "cannot say" is the sentinel `#:undef`, then collapse into something like `s7-entry`.
- **Where**: `s7st/value.fx:110-119`, `s7st/machine.fx:86-91` (`s7-prim-apply`), `s7st/machine.fx:174-176` (the fast path's `#:undef` test), `s7st/prims.fx:1350-1372`. In value/prims/table/library/machine/lower: 191 `(sum #:ok`, 65 `(s7-bool `, 24 `(s7-ok-int `, 18 `(sum #:raise`, 6 `(#:raise ` arms, 22 fast entries.
- **Why**: this is the smell "an error passed back up by hand". It removes about 280 wrappers, a sum allocated per primitive call, the second "fast" copy of 22 built-ins, and a sentinel. `s7-eff` already includes `(goto @sk)`, and the `exit` built-in already aborts from inside a primitive (`s7st/machine.fx:528`).
- **Checked**: `e5-prompt.fx` has a procedure of value type that aborts to the run's tag from inside an expression (`(+ 1 (fail 42))` gives the failed outcome 42). Not run on s7st itself. Speed not measured.
- **Cost and risk**: large but scriptable (prims.fx is 1387 lines; `tools/macros/` has rewriters of this kind). `s7-raise` must move before prims.fx (it calls through `s7-call-hook`). A primitive called outside a run's prompt would then fail in FX-26's sense; today all go through `s7-prim-apply`. Conformance and `.out` tests hold it to exact output.

##### 3. CFA: the analysis's state made per run, in a region of the run's own
- **What**: the tables and counters become a value (or module instance, or a region parameter) made by `cf-start!`, not about 86 global `ref`s at `@cf` reset by hand.
- **Where**: `cfa/core.fx:166-174` (`cf-reset!`, 21 sets), `cfa/engine.fx:931-959` (`cf-start!`, about 45 sets). Global refs: core 21, engine 49, scheme 7, fx26 4, serve 5 (grep of `(define … (ref`).
- **Why**: a ref forgotten in a reset leaks one world into the next. With state of its own, a world's analysis can be an `attempt-within` body (a time limit instead of fuel), and two worlds (an FX-26 directory and a Scheme file) need not stop each other, as `cfa/serve.fx:45-46` says they do now.
- **Checked**: ran `e7-attempt.fx`, a stand-in: a worklist and an eqtable store by structured key in a `letregion`. Its type is `(subr (maxeff (read @globals) spin) (int) int)`, the state masked. Under `attempt-within 20` an endless run gave the timeout value; with 2000 ms a finite one gave its answer. Entry 27 says the global-region version is refused.
- **Cost and risk**: large; every `(get cf-…)` changes. The server's slices keep state between calls, so that state must be named (a region parameter), or the server restructured (a process per world: not tried). The CFA's files share a top level with s7st's, so core/engine/notes would have to become module files first.

##### 4. CFA: abstract values as a type, not `4c`, `4s+1`, `4k+2`, `4p+3` and `-1` written inline
- **What**: a generative `val` over `int`, with constructors and one view, `(sumof (#:closure int) (#:site int) (#:kind int) (#:prim int) (#:unknown unit))`, taken apart by `tagcase`. The sorted-list sets stay.
- **Where**: `cfa/engine.fx:18-41`; e.g. `cfa/engine.fx:652` `(list (+ 2 (* 4 k)))`, `cfa/engine.fx:437-441`. Inline encodings: 14 (7 `(+ 1 (* 4`, 5 `(+ 2 (* 4`, 1 `(+ 3 (* 4`, 1 `(list (* 4`); decodings `(quotient … 4)` / `(remainder … 4)`: 24 engine, 4 notes, 4 serve; 34 uses of the four `-val?` predicates; 31 of `cf-unknown`.
- **Why**: testing `site-val?` and then using the number as a closure, or forgetting the quotient, becomes a type error. The encoding lives in one place.
- **Checked**: `e2b.fx` shows generative ids refused when swapped. Not run on the engine. The cost of a view sum per element is not measured.
- **Cost and risk**: medium (about 110 sites, one file mostly). Could be slower if the view allocates in `call-all`/`fields-of`.

##### 5. CFA: generative types for the eleven kinds of number
- **What**: `define-generative` for variable, lambda, call, site, reference, contour, closure, task, kind, label and file number. Closure and task become explicit: today a closure in the empty contour *is* its lambda's number, and task -1 is the top level.
- **Where**: `cfa/engine.fx:392` `push-contour (subr cf-eff (int int int) int)`, `cfa/engine.fx:578` `pass-rest! (int int (listof vals) int)`. 16 signatures in engine/core/notes/serve take two or more ints (grep).
- **Why**: `(push-contour call c cl)` with arguments swapped checks today.
- **Checked**: `e2b.fx`: "argument 2 is a lam, where a contour is expected". But `e2-generative.fx`: a generative type cannot key an eqtable (see surprises), so every table operation would unseal.
- **Cost and risk**: large, every signature in the engine; do it with 3 or not at all.

##### 6. s7st: the run's prompt delivers the outcome; six "lists of one or none" become `(oneof false T)`
- **What**: `s7-tag` typed `(prompt-tag s7-outcome s7-jump …)`, so the handler returns `(sum #:paused t)` etc. directly, instead of setting global `s7-stopped` and returning a dummy `s7-unspecified`. The refs holding a list of one or none become `(oneof false T)`.
- **Where**: `s7st/lower.fx:577-598` (`s7-stopped`, `s7-run-in`, `s7-drive-run`); `s7st/session.fx:22` (`s7-machine`), `:161` (`s7-init-said`); `s7st/machine.fx:49` (`s7-call-hook`), `:444` (`s7-promise-rtd`); `s7st/lower.fx:30` (`#:direct`). Six in all, found by `(set … (list` (8 sites) and reading.
- **Why**: removes a global, a dummy return and a `(pair? st)` test; "none" is a type, not an empty list.
- **Checked**: ran `e5-prompt.fx`: fuel, pause by composable continuation, resume and failure all through a prompt whose result is the outcome (10 entries on fuel 4 took 3 slices, value 55). Ran `e3-oneof.fx`: a ref of `(oneof false T)` for T a sum, a procedure, a product and a string all work.
- **Cost and risk**: small (about 40 lines). `s7-cont`'s `composable` type changes its answer type with the tag.

##### 7. CFA: names as symbols or sums, interned once
- **What**: field labels, site kinds, narrowing classes, primitive names and form heads are strings compared and re-interned as the analysis runs. Make labels and primitives symbols (or numbers fixed when the core is built), site kind a sum, and a primitive's `cf-model` looked up once per primitive.
- **Where**: `cfa/engine.fx:423-432` (`site-field` hashes the label string on every field read), `cfa/engine.fx:400-410` (`prim-val`/`prim-name` walk a list), `cfa/engine.fx:712` (`call-prim` asks the language's model by name on every call), `cfa/core.fx:113` (`#:kind string`, `#:tag ""` for none). `string=?`: 97 in fx26.fx, 110 in scheme.fx, 39 in serve.fx; 94 lines name one of "pair", "car", "cdr", "sum", "record", "unknown" etc. as a literal.
- **Why**: a mistyped `"recrod"` is silently never equal. The per-call string work goes.
- **Checked**: not run. Symbol-keyed eqtables are entry 26, fixed.
- **Cost and risk**: medium; front ends and engine together. Notes print the names, so output must be compared.

##### 8. s7st: `lower.fx`'s code written with `quasiquote`
- **What**: the builders of staged code as templates.
- **Where**: `s7st/lower.fx:284` `(list 'if t a b)`, `:331-332`, `:461-463`. 21 `(list '`, 5 `(cons '`, 24 `(list (s7-rt-op …` (grep).
- **Why**: about 50 forms read as the code they make; this is what alibi's `body-code` did.
- **Checked**: ran `e4-quasi.fx`: three of lower.fx's builders rewritten, with `,@` and nested templates, give the expected data.
- **Cost and risk**: small, mechanical. Generated code must be the same character for character; `s7-datum-text` (`s7st/lower.fx:389`) can print both for comparison.

##### 9. CFA: `-1` and `""` for "none"
- **What**: `(oneof false int)` or a sum for the sentinels.
- **Where**: `cfa/core.fx:50` (`k-var`'s reference -1), `:111` (`#:rest int`), `:164`, `:268` (`cf-lambda-of`), `:33` (`cf-index`). 59 `-1` tokens across the CFA (core 8, engine 18, fx26 13, scheme 15, serve 5).
- **Why**: `(>= rest 0)` forgotten uses -1 as a variable number.
- **Checked**: `(oneof false int)` is the same shape as `(oneof false string)`, which `e3-oneof.fx` and `s7st/value.fx:257` use; not run for int.
- **Cost and risk**: small each; best done with 5.

##### 10. s7st: small enumerations and sentinels
- **What**: `s7-table`'s `#:kind symbol` (eqv, equal, string, string-ci; 20 quoted uses in table/prims/print) as a sum; `#:max -1` for "any" (`s7st/value.fx:110`); `#:file ""`; span start -1; lambda `#:name ""`.
- **Why**: small; a misspelt kind is caught.
- **Checked**: not run.
- **Cost and risk**: small. `s7-prim`'s `#:pure` field appears to be read nowhere now (only built and copied: `s7st/prims.fx:26`, `:575`, `:1333`), a leftover of the interpreter.

##### 11. s7st: derived forms built by a template
- **What**: `expand.fx`'s `s7-derive` builds Scheme data with `(s7-l (list (s7-kw "let") …))`; a template macro over `s7-value`, or the forms written as `syntax-rules` in `prelude.scm`.
- **Where**: `s7st/expand.fx:633-778`; 43 `(s7-l (list`, 43 `(s7-kw "`.
- **Checked**: not run. kit's `match` and `quasiquote` work on `datum`, not `s7-value`, so neither applies as it is.
- **Cost and risk**: medium. Error messages such as "cond: an empty clause" would change if moved to the prelude.

##### 12. s7st: a macro for the fused calls
- **What**: one macro each for the value and the test form of the comparisons.
- **Where**: `s7st/machine.fx:346-436`, 30 procedures of four shapes.
- **Checked**: ran `e6-fused.fx`, `e6b`, `e6c`: a macro defining `f` and `f?` together is refused. This is entry 7, met again. One macro per definition would work by that entry; it saves roughly 1,500 characters, so it only just meets the macro rule.
- **Cost and risk**: small; low value.

#### Surprises (files kept in the scratch directory)
- **A generative type cannot key an eqtable** (`e2-generative.fx`): "`identity-of`: no table compares keys of type `lam`, abstract, or of no comparison yet", though `lam` is `int` inside. Kin to entry 25; it makes candidates 1 and 5 pull against each other. Not in the table of 38.
- **Entry 7 met again** (`e6-fused.fx`): "`op` is placed in the scope of `name`, and inside that of `name?`, but its signature says it is in the scope of `name`". With the fact the warning suggests (`e6b`): "`op` is placed in the scope of `name`, but its signature says it is in the scope of `name`, and inside that of `name?`, and inside that of `name`".
- **Truth does not narrow a `(oneof false T)`** (`e3-oneof.fx`, first tries): `(if s …)` gives "an `if` test must be a bool", and `(typecase s (false f …) …)` gives "a shape `typecase` tests is one of int, char, bool, nil, pair, …". One writes `(typecase s (bool f …) (else o …))` or `procedure?`.
- **An eqtable cannot be walked**: `,apropos eqtable` lists only make, ref, set!, has?, delete! and count. So s7st's namespaces (`s7st/value.fx:375-435`, hand buckets by `symbol-name-hash`) cannot simply become a symbol-keyed eqtable: `s7-ns-entries` needs the keys, and a list would have to be kept beside. Not proposed for that reason.
- **Pleasant**: the eqtable was 6 times faster than `fx26:table.fx` on int keys.

#### Already using the language well (not to be proposed again)
- **s7st**:
  - Values and the core are structural sums throughout.
  - `call/cc` is a composable continuation under one typed prompt; `dynamic-wind`, fuel and `exit` are aborts to it.
  - Tail calls are FX-26's.
  - Staging is batched a hundred forms at a time, against a sealed module with abstract types.
  - `table.fx` uses eqtables by identity.
  - `want` is a procedural macro.
  - `s7-image-data` returns `(oneof false string)`.
- **CFA**:
  - `core` and `cf-model` are datatypes taken apart by `tagcase`.
  - A language is a value (`cf-lang`).
  - It reuses Fixpt's reader and s7st's expander.

#### Looked at, nothing worth doing
- `stage` for the CFA's `eval-core`: a stage costs 17 ms (entry 34) and a whole world is analysed in 0.31 s.
- kit's `match` in `cfa/fx26.fx`: it dispatches on `syn` with spans, not on `datum`.
- s7st as a module with a region parameter: 13 files sharing a top level with the CFA's, and no client wanting two interpreters.
- The three 67-field one-line types in `s7st/lower.fx:427-439`: one procedural macro could generate them, but entry 9 is open and it was not tried.

## combo

Survey of combo (`combo/*.fx`, 16 files, 8,169 lines) for FX-26 features

Experiments are in `docs/survey-fx26-features/combo` (called S below). Each was run with `fixpt eval FILE` or `fixpt run FILE`. Timings are three runs each, the same to 0.02 s, on small models, not on combo itself. Nothing in the repository was compiled or tested.

One slip to know about: a failed `cd` made one experiment write four files (`ids.fx`, `use.fx`, `use-plain.fx`, `misuse.fx`) and an empty directory `g-generative` into the repository's top directory. I moved them to S within a minute; `git status` shows nothing of mine, and no `.fasl` was written there.

#### Candidates, best first

##### 1. Operators as a datatype, with their parameters as fields
- **What**: `term-info`'s `#:op string` and `#:params ints` become one `define-datatype op` of 39 constructors. Seven carry fields: `var` serial, `num` n d, `scale` n d, `bv` value width, `extract` hi lo, `sign_extend` k, `card` lo hi. The dispatches become `tagcase`.
- **Where**: `combo/term.fx:37`, `eval.fx:36-68`, `blast.fx:383-420`.
  - 95 `(string=? op "…")` tests: blast 39, eval 39, bv 8, arith 7.
  - 25 `(term-op? t "…")` tests, some 23 `make-app "…"` sites, 26 `term-param0/1` uses.
  - All counted by grep. The operator names never come from input (`apply-builtin` maps SMT-LIB names to `mk-` procedures), so they are internal.
- **Why it is better**:
  - A dispatch with no arm for an operator is refused when checked. Today it is a run-time `(error "combo: unsupported term …")` in four places.
  - "A rational is two params" and `term-param1` on the wrong operator cannot be written.
  - It is TODO's "operator strings" speed item.
- **Checked**: run.
  - A 39-way dispatch, 3,000,000 times: strings 0.22 s, datatype with `tagcase` 0.13 s, small ints 0.10 s (`S/b-dispatch-*.fx`).
  - With one arm left out: `this 'tagcase' has no arm for op-17` (`S/b-dispatch-datatype-missing-arm.fx`).
  - A datatype with fields, and a sum for the sort, inside a frozen product are a key by value (`S/f-key-with-datatype.fx`).
  - Do not use quoted symbols: see the surprises.
- **Cost and risk**: some 170 sites in 6 files, mechanical. `string-hash op` leaves the hash, but ids are given in order of making, so the search and the output should not change; the fuzz comparison would confirm. `bv.fx:33-34` passes the operator as a value (`app1`, `same-sort-app`), which is fine with constructors.

##### 2. Tables keyed by value in place of text keys, and the term store's own buckets
- **What**: `(make-eqtable (identity-of K))` with K a frozen product of ints, for the five tables keyed by text made with `int->string` and `string-append`. The same for the term store's hash-consing.
- **Where**:
  - `blast.fx:171` ite gates `"c x y"`; `blast.fx:512` divisions `"a b"`; `blast.fx:582` `defined` `"a k"`.
  - `simplex.fx:893` branches `"x:f"`.
  - `smtlib.fx:234,247` a defined function's cache by `ids-key`.
  - `term.fx:43-45,64-74,81-92,102-105`: buckets, chain, `mix`, `mix-ints`, `rehash!`, the stored hash.
  - Five of these look up twice (`table-has?` then `table-ref`): `blast.fx:124,146,172,513`, `smtlib.fx:248`.
- **Why it is better**: no text is built for each gate (TODO's "blaster's string keys"). Some 35 lines of hand-written hashing leave `term.fx`. The keys are typed: `(#:c int) (#:x int) (#:y int)`, not a format.
- **Checked**: run.
  - 400,000 lookups over 200,000 keys: text key 0.55 s, product key 0.21 s, list-of-ints key 0.27 s, empty loop 0.04 s (`S/a2-*.fx`).
  - The term store copied from `term.fx` against one with an eqtable keyed by `(productof (#:op string) (#:params ints) (#:args ints) (#:sort int))`, 300,000 makings: 0.30 s by hand, 0.22 s by table. Same ids (same sum and count), 5 MB more memory (`S/f-store-by-hand.fx`, `S/f-store-eqtable.fx`).
- **Cost and risk**: small, some 60 lines. `eqtable-ref` and `eqtable-has?` have `(write kr)` on the key's region even for a lookup, so `term-op` and other `(read @cb)` accessors keep their types only if lookups stay in `cb-eff` procedures (they do). A table's order is never enumerated in these six, so output should not change.

##### 3. The region and the clock as module parameters, so a solve can be limited or raced
- **What**: every file takes `(module-parameters ((cb region) (world effect) …))`, with `@cb` → `cb`. The deadline becomes a procedure of effect `world`, not a call of `clock` inside `cb-eff`.
- **Where**: `sat.fx:30` (`cb-eff`), `sat.fx:1021-1030` (`now-ns`, `out-of-budget?`), `smt.fx:132`.
- **Count** (grep):
  - 224 `@cb` in 12 files: sat 79, simplex 37, term 24, elim 19, smt 19, smtlib 18, blast 16, sexp 5, dimacs 2, eval 2, main 2, serve 1. Seven are in `define-type`s that mention `@cb` directly, and most others follow from `ivec` and `cb-eff`.
  - 67 `load-moduleof` in 13 files each gain the arguments.
  - Module-level state is only `term.fx:41-46` (five refs) and `serve.fx:95`.
  - Clients: 90 `@cb` in alibi/solve.fx (60), casing (28 in four files), ratfink/core.fx (2).
- **Why it is better**: a host gets `attempt-within` around a solve and `race` of two solvers as one form each, with nothing of the solver in its type.
- **Checked**: run, on a model (`S/c-region/`, `S/c-region2/`).
  - `minisat.fx` (a solver record of refs at `cb`) and `miniterm.fx` (module state at `cb`, taking `(load-moduleof "minisat.fx" cb)`) work at `@cb` as today.
  - Made inside `(letrena r …)` they give `solve-in-own-region : (subr (maxeff (read @globals) spin) (int int) int)`.
  - `attempt-within 50` of it gave 10 for a short search and -2 for an endless one.
  - `(race (own …1) (own …2))` gave the faster solver's answer each way round; a race under a limit gave -2.
- **A finding that changes the plan**: the region alone is not enough. `cb-eff` has `(io clock)`, and an attempt's body may not read the clock: `an 'attempt''s body may be stopped half way, so it must do nothing another could see, and this one has (io clock-read)` (`S/c-region/host-clock.fx`). `S/c-region2/` shows the way round: a second parameter `(world effect)` and a `stop?` procedure of type `(subr (maxeff world (read @globals)) () bool)`. Made with `(io clock-read)` it is the program's deadline as now; made with `pure` it goes in a race.
- **Cost and risk**: large but mechanical, some 300 edits in 12 files plus the clients.
  - Not measured: what making all 13 modules costs inside each attempt (the real files load kit and build the store's arrays).
  - Whatever leaves the arena must be copied out as text or ints (a model is an array at `cb`).
  - combo already has a time limit by polled deadline, so what is gained is the portfolio and the types, not the limit.

##### 4. Parse errors as an abort to the command's prompt
- **What**: `fail!` aborts to a prompt in `smtlib-run!`. Its type is `void`, so the `0` returned after it and the `(bad? s)` tests go.
- **Where**: `smtlib.fx:90-93` (`bad?`, `fail!`), `163-165`, `194-200`, `753-757`. There are 21 `bad?` tests, 56 `fail! s` calls, and 17 `(begin (fail! …) X)` wrappers that exist only to give a value (grep).
- **Why it is better**: "no term is built once one has failed" becomes true by construction, not by 21 tests that each must be remembered. `docs/combo.md` says errors are values because `attempt` cannot run code that writes; a prompt can.
- **Checked**: run, three ways.
  - `S/d-fail-abort-refused.fx`: tag in `@cb`, refused: `a 'prompt' masks the control on its tag's region only where no free variable of its body names that region but the tag`.
  - `S/d-fail-abort.fx`: tag in a region of its own, `@fail`. Works, but `run-command` keeps `(goto @fail)` in its type.
  - `S/d-fail-abort-masked.fx`: tag made in a `letregion` and passed to a parser that is `poly` over that region. Works and is masked: `run-command : (subr st-eff (ints) result)`.
  - In both working versions the store count showed no term was made after the failure.
- **Cost and risk**: one file, some 100 sites. The risk is the byte-for-byte rule. Today some code runs on after a `fail!` (`check-sorts` returns `#f` and the caller may go on; `bind!` fails and returns). Each such place must be checked for an effect that now would not happen, such as a name bound or an output line. combo's error tests cover the common ones.

##### 5. sat.fx's small procedures as macros
- **What**: `lit-neg`, `lit-var`, `lit-negative?`, and `imply!` as typed `syntax-rules` macros.
- **Where**: `sat.fx:38-41`. `imply!` is written twice, at `sat.fx:493` and again as a local lambda at `sat.fx:518-523`, with the comment "Fixpt does not inline it". `sat.fx` has seven hand-inlined `bitwise-xor … 1` and `arithmetic-shift … -1`. Uses: `lit-var` 38 (28 in sat.fx), `lit-neg` 27, `lit-negative?` 7, blast's `neg` 93 (grep).
- **Why it is better**: speed in a module file, and one definition of `imply!`.
- **Checked**: run (`S/h-inline/`), 100,000,000 iterations, each calling the three.

  | Where the loop and procedures are | Time |
  |---|---|
  | Plain program, `define` | 0.44 s |
  | Same, as macros | 0.43 s |
  | Module file, `define*` (as sat.fx) | 0.83 s (0.84 s with an unused binding added) |
  | Loop in another file, calling the module's | 0.79 s |
  | Module file, macros | 0.47 s |

  So the cost is of a module file's procedures, not of calls as such. Not measured on combo.
- **Cost and risk**: small. It breaks `docs/macros.md`'s rule as written, since these save no characters; the reason is speed, so it is the user's decision. A macro is not a value: `(map mk-not …)`-style uses of `neg` would need a procedure kept beside it.

##### 6. Sums for integer codes and for "flag and payload" products
- **What**: a solve's answer as a sum, with why it is unknown inside it. The private codes become sums; the four products with a flag become a sum or `(oneof false T)`.
- **Where**:
  - `sat.fx:47-49`: `sat-sat` 10, `sat-unsat` 20, `sat-unknown` 0. 34 uses in combo and 7 in clients.
  - `smt.fx:42,159`: the reason is a separate ref of text, `"unknown"` or `"timeout"`.
  - Private codes: `check-*` (`sat.fx:941-943`), `search-*` (`sat.fx:1033-1035`), `cmd-*` (`smtlib.fx:555-556`), `run-*` (`smtlib.fx:734-736`), `subsumed` (`elim.fx:305-306`).
  - Flag products: `index` (`smtlib.fx:416`), `normalized` (`elim.fx:374`), `eliminated` (`elim.fx:389`), `junction` (`term.fx:151`).
  - Sorts as ints -1, -2, -3 or a width (`term.fx:23-33`; 67 lines name them).
- **Why it is better**: a client cannot compare an answer with the wrong number or forget "unknown". `eliminated`'s clauses cannot be read when `#:ok` is false.
- **Checked**: a sum for the sort as part of a table's key ran (`S/f-key-with-datatype.fx`). The rest was not run; alibi's `outcome` and `(oneof false rulefn)` are the same forms.
- **Cost and risk**: small for each. The answer's type changes for alibi, casing and ratfink (7 uses). Leave `T`/`F`/`U` (`sat.fx:180-182`) as ints: they are array elements in `propagate!`. The sort as a sum touches the hash and 67 lines for less gain: last of these.

##### 7. Terms and literals as types of their own
- **What**: `define-generative` for a term (and a literal) over `int`, at least at the library's boundary (`smt.fx`, `term.fx`'s constructors).
- **Where**: `term.fx:79` `make-app* : (string ints string ints int) → int` takes parameters, arguments and sort, all ints, and returns an int. `blast.fx:82` `set-lit! (blaster int int)` takes a term and a literal. `smt.fx:76,124` take terms.
- **Why it is better**: a literal given where a term is wanted is refused. Today it indexes the wrong array silently.
- **Checked**: run (`S/g-generative/`).
  - `misuse.fx`: `argument 1 is a ids.fx..lit, where a ids.fx..term is expected`.
  - 20,000,000 calls through a sealed type: 0.13 s, against 0.10 s for the same module procedure over a bare int.
  - The seal and unseal are private to the file, so `term.fx` must export an `id-of` for `blast.fx`'s arrays indexed by term.
- **Cost and risk**: at the boundary alone, some 30 signatures. All through, it is most of 5 files. Entry 25 applies: a generative term cannot be in a `oneof`.

##### 8. `apply-builtin` and `run-command` as tables of handlers
- **What**: a table from name to procedure, built once, in place of chains of `(is "…")`.
- **Where**: `smtlib.fx:307-399` (55 tests, so `concat` costs 55 `string=?` for each application) and `smtlib.fx:558-` (19). Counted with grep and awk.
- **Why it is better**: one lookup; a built-in is a row. The parser is not where the time goes, so this is for shape, not speed.
- **Checked**: not run.
- **Cost and risk**: some 100 lines reshaped; the three groups that share a body (`div`/`mod`, the four relations) need care. Low priority.

##### 9. Scratch arrays in arenas (`letrena`)
- **What**: scratch arrays made in a `letrena` arena, gone when the procedure returns.
- **Where**:
  - `sat.fx:107`: `ivec-sort!`'s `tmp`, at each sort of the learnt clauses.
  - `eval.fx:20-21`: `eval-term`'s `memo` and `done`.
  - `simplex.fx:612-616`: `cube!`'s `fixed`, `lows`, `highs`.
  - `elim.fx:396-402`: only in part, since the stack and clauses outlive the pass.
- **Why it is better**: the type. `ivec-sort!` goes from all of `cb-eff` to `(maxeff spin (read @globals) (read @cb) (write @cb))`.
- **Checked**: run for the sort (`S/e-letrena-sort.fx`: sorts, with that type). alibi found no time either way for the same change. `eval-term` would also need `eval-op` and `eval-bv` to be `poly` over the effect of the `ev` they are given: not run.
- **Seen on the way, not measured**: `check-model` (`smt.fx:163-168`, on by default) calls `smt-value` for each assertion, and each call makes two arrays of `term-count` elements. That is assertions × terms of allocation for each sat answer; one memo shared across the assertions would do.
- **Cost and risk**: small; no change in behaviour.

##### 10. kit's `do-each` and `map-each`: little here
- **What**: kit's `do-each` and `map-each` in place of the list loops of exactly their shapes.
- **Where**: of 211 `loop` forms, 16 are exactly `do-each` and 7 exactly `map-each` (`S/count_loops.py`, which parses the files). Another 18 are "for i from a below n" (`S/count_index_loops.py`), too few to earn a new macro by combo alone.
- **Why it is better**: only the characters saved; nothing else changes.
- **Checked**: counted by the two scripts; no rewrite was run.
- **Cost and risk**: a mechanical rewrite of 23 loops. Worth doing only in passing.

##### 11. `stage`: nothing worth doing
The hot loop is `propagate!` (`sat.fx:513-`), already written over local arrays; nothing in it is interpreted. The one interpreter, `eval.fx`, runs once for each model, and a stage costs 17 ms (entry 34).

##### 12. Effects that say something
- **What**: narrower declared effects where a procedure does less than `cb-eff`.
- **Where**: 503 of 704 `subr` types are `cb-eff` (grep), which includes the clock. `eval.fx:74-75` `list-ref-int` and `signed` are arithmetic.
- **Why it is better**: a type would say which procedures only read or only compute. Candidate 3 forces the clock out of `cb-eff`, and that is the time to narrow the rest.
- **Checked**: not run on its own.
- **Cost and risk**: little alone; not worth a pass of its own.

#### Surprises (files kept in S)

1. **A quoted symbol in a test is slow.** `(symbol=? op 'and)` in a 39-arm chain: 0.58 s, against 0.22 s for `string=?` on strings and 0.12 s for `symbol=?` with each symbol held in a variable (`S/b-dispatch-symbol.fx`, `S/b-dispatch-symbol-var.fx`). So "operator strings as symbols" would have been slower as one would naturally write it. Likely related to entry 38, whose `match` literal is `(the datum 'a)` at each test.
2. **Reading the clock is refused in an attempt's body** (message under candidate 3). This is entry 27 again with a further reach: the region parameter that TODO.md proposes for alibi and `sat.fx` is necessary but not enough while `cb-eff` holds `(io clock)`.
3. **A prompt whose tag shares a region with the state does not mask its `goto`**, nor does a tag in a global region of its own that the parser's type names (message under candidate 4). The masked form needs the tag passed down and the parser `poly` in its region.
4. **A module file's small procedures cost about twice a plain program's** in a tight loop (0.83 s against 0.44 s; macros 0.47 s). This is entry 35's "pays for each call", here isolated and without `stage`.
5. **`fixpt eval` of a top-level loop that calls an imported module's procedure** ends with `! evaluation failed: evaluation step limit exceeded`, printing an empty value. The same loop under `main` with `fixpt run`, or with the procedure defined in the file, runs natively (`S/g-generative/eval-plain-module.fx`).
6. **`eqtable-ref` on a value key has `(write kr)`**: a lookup is a write in its type.
7. **`docs/combo.md` is stale in two places.** "Fixpt calls small procedures rather than inlining them" is true of module files only. Its "Next" speed items are best done as items 1 and 2, not as "small ints".

#### Already used well; not to be proposed again
- `define-datatype` for `theory-answer` (`sat.fx:135`), `sexp` and `sexp-result` (`sexp.fx:20-36`), `entry` (`smtlib.fx:49`), taken apart with `tagcase`.
- Every file is a module file with typed module parameters; the solver, blaster, simplex and session are records of refs, so two solvers in one process already work. `sat.fx` has no module-level state.
- kit's `loop` and `let-fields` throughout; the reader is fed text and does no I/O; the theory is a record of two closures.
- The gates table keyed by a packed int (`blast.fx:123`) is fine as it is.

## ratfink

ratfink survey (22 files, 9,897 lines, 635K chars). Read-only in the repository; nothing compiled, no suites run. Every experiment was run with `fixpt eval` only (never `heist-compile`, `.fasl` or heap dump), in docs/survey-fx26-features/ratfink.

ratfink already uses the language for its hard parts (values, control), so the gains left are in datum handling, the term layer and the module headers. Counts are from s-expression scripts in the scratch directory (`sx.py`, `builders.py`, `acc.py`, `mp.py`, `mp2.py`, `loops.py`) or the greps named.

#### Candidates, best first

#### 1. A quasiquote for `rf-value` forms (macro `rfq`)
- **What**: a typed `syntax-rules` macro with the `unquote` trailmark, so `(L3 (q 'if) (rf-cadr x) (rf-cons (q 'begin) (rf-cddr x)))` becomes `(rfq (if ,(rf-cadr x) (begin . ,(rf-cddr x))))`. FX-26's own `quasiquote` does not apply: the forms are `rf-value` (a sum over slot arrays), not `datum`.
- **Where**: `ratfink/eval.fx:538-560` (named `let`, `let*`, `and`), `ratfink/playback.fx:205`, `:316`, `:472`. 123 maximal builder expressions containing a `(q 'sym)`: eval.fx 53, fx26.fx 26, playback.fx 44 (`builders.py`). There are 325 `(q '` in all.
- **Why**: the rewrite reads as the code it makes. The 123 sites are 20,626 chars now and 15,258 as templates, saving about 5,370 for a macro of 7 lines (about 350 chars) plus a 3-line `v-atom` helper. This is an undercount: fx26.fx's own `F2`-style helpers were not in the builder set.
- **Checked**: ran `e2.fx`. The macro, typed `(macro/addressed ((mu tpl (oneof () atom ((trailmark unquote) expr) (tpl . tpl)))) expr)`, builds `(let ,bindings . ,body)` and `(if ,(v-car body) (begin . ,body) #f)` correctly over a stand-in sum with array pairs.
- **Cost and risk**: mechanical, by a script as for alibi's `body-code`. Holes are evaluated in the nested `rf-cons` argument order, the same as today's `L3`/`rf-cons` nesting, but sites where `fresh-temp` runs inside a builder need checking against the right-to-left rule. A list of values spliced (`(rf-list (map …))`) is written `. ,(rf-list …)`. The file must import `unquote` with the macro (entry 37).

#### 2. Term operators and sorts as sums, not ints and strings
- **What**: `op` (14 codes, `term.fx:31-44`) and `sort` (2, `term.fx:52-53`) become `sumof` of units, taken apart by `tagcase` with no `else`.
- **Where**: `term.fx:46-51` (`op-name` ends `(else "abs")`), `term.fx:627-641` (`apply-op` ends with abs as the catch-all), `term.fx:54` (`sort-name`: anything not Int is "Bool"). `solver-combo.fx:167-182` (`build`) and `:118-128` (`index-atom`) dispatch on the SMT-LIB name string: 16 `string=?` on `(op-name (term-op …))`. Also 29 `(= x op-…)` comparisons (term.fx 26, smt.fx 3), 21 `(op? op-…)`, 32 uses of `sort-int`/`sort-bool`, and `no-term` with op and sort -1 (`term.fx:63`).
- **Why**: a new operator not handled in `build`, `apply-op` or the SMT printer is a refusal, where today it silently becomes `abs`. The string dispatch in solver-combo goes.
- **Checked**: ran `e1.fx` and `e1b.fx`. A `tagcase` over the sum missing one arm is refused: "this `tagcase` has no arm for add". A sum of units inside a product is accepted as a table key (see 4).
- **Cost and risk**: term.fx, smt.fx, solver-combo.fx and one site in machine.fx; perhaps 150 lines touched. Term ids and SMT text do not depend on the codes, except `key-hash`'s `(+ 17 op)`, which only picks buckets. Speed not measured.

#### 3. One bundle module in place of the quadratic parameter chains
- **What**: a file `low.fx` with no parameters makes core, term, value, print, syntax, numbers, reader and machine once and exports `(define all (module (include m-core) …))`. Each later file takes `(low (load-moduleof "low.fx") #:qualified)` and writes `(hide (include low::all))`.
- **Where**: `ratfink/main.fx:13-30` (18 parameters, 2,150 chars), `check.fx:17-31` (1,816), `solver-combo.fx` (1,758). All headers together are 13,246 chars (`mp.py`).
- **Why**: headers go to about 6,470 chars plus a `low.fx` of about 720, saving about 6,000 (`mp2.py`, which rewrites the real headers textually). Adding a low module no longer edits 12 headers. It is a way round entry 11.
- **Checked**: ran `mods/` (`a.fx`, `b.fx`, `base.fx`, `c.fx`, `d.fx`, `main.fx`). Two clients of one bundle share its state: a counter read 2, then 5. Not tested: `define*`, macros or generative types through the `module (include …)`, and `.fasl` size (entry 22's subject).
- **Cost and risk**: headers only, but every file is touched, and the launcher's file list and dumps change. Two limits found, under "Surprises" below. solver-combo's header shrinks least (combo's chain is its own).

#### 4. Tables keyed by value: `(make-eqtable (identity-of T))`
- **What**: (a) the hash-consing table (`term.fx:92-114`, `mk` at `:131`) and the pushed/distributed tables (`term.fx:302-309`, `:431`) keyed by a frozen product of op and arguments, which removes core.fx's hand-written `htable`. (b) the tables by term id or symbol become eqtables of `int` or `symbol`.
- **Where**: `core.fx:334-401` (3,817 chars of buckets, used only by those 3 tables), `term.fx:92-111` and `:303-308` (1,876 chars of hash and equality). For (b): 31 `make-table` sites with `id-hash id-same?` or `symbol-hash symbol=?` (grep; e.g. `term.fx:146`, `machine.fx:489`, `eval.fx:178`).
- **Why**: about 5.7K chars of hashing code go, and equality is the language's.
- **Checked**: ran `e1.fx`. A key `(productof (#:op op) (#:args (listof (sumof (#:t int) (#:i int) (#:b bool)) acyclic)))` holding a bignum finds an equal key built separately (7) and misses a different op (-1); `(identity-of int)` works. Timed `b-eq.fx` against `b-ht.fx` (600,000 inserts, 3 runs each): 0.59-0.61 s and 241 MB for the eqtable, 0.61-0.66 s and 306 MB for buckets. With 1.8 million hits added: 1.74-1.84 s against 1.94-1.97 s. That is inside the 10-25% noise band, so "not slower" is all it shows.
- **Cost and risk**: the key cannot be today's `rf-vals`, because `rf-value` holds arrays and procedures. `mk` would build a list of `(#:t id)`/`(#:i n)`/`(#:b b)` on every call, and my benchmark did not include that conversion. Typing the term's own arguments that way is a larger change. Term ids are unaffected. `table-keys` (2 uses) and `table-delete!` (3) need eqtable counterparts; I did not check which tables they are on.

#### 5. A `match` for `rf-value` forms (`rf-match`)
- **What**: kit's `match` with `tagcase … #:pair` in place of `pair?`, and atoms compared alias-aware as `keyword?` does (`syntax.fx:79`); used for special-form compilers and playback's dispatch.
- **Where**: `eval.fx:474-560` (`if`, `set!`, `let`, `and`), `playback.fx:246-260` (a `cond` on `(eq? h 'define-syntax)` …). 973 accessor-chain expressions (`rf-cadr` and kin) in all; 85 lambdas have 3 or more chains on one parameter, holding 515 chains and 6,178 chars (`acc.py`). 52 special-form definitions, 49 `(eq? h '…)` head tests, 37 `syntax-error "bad …"` shape checks.
- **Why**: shape test and destructuring are one thing. Today `(rf-caddr x)` of a short form yields `unspecified` and compiles on. Characters saved are few, since patterns cost what the accessors did; the gain is the shape checking.
- **Checked**: ran `e2.fx`. `vmatch` (20 lines) over the stand-in sum rewrites `(and p q r)`, `(when p q r)` and `(and)` correctly, with `rfq` in the bodies.
- **Cost and risk**: highest of the top five. ratfink must report malformed forms as shakedown does, and a stricter match changes which malformed programs get which message, so every clause needs a fall-through that keeps today's error. `match` is already a procedure in `syntax.fx:134`, so it needs another name. Do it for new code or one file (playback.fx) first.

#### 6. `(oneof false T)` for sentinel ints and strings
- **What**: "no value" as `#f` in the type, not -1 or "".
- **Where**: `constant-range` (`term.fx:157`, "-1 for none", 12 uses with `(>= … 0)` tests); `index-atom` (`solver-combo.fx:118`, "else -1"); `tid` (-1 for a non-term, 36 uses); `source-location` ("" for none, `reader.fx:36`, 6 uses); `abstraction` (`eval.fx:259`); options `timeout` -1 and `playback` "" (`check.fx:43-49`); arity `max` -1 (`prims.fx:55`). 15 `(string=? x "")` tests in all.
- **Why**: forgetting the test is refused.
- **Checked**: ran `e3.fx`. `(oneof false int)`, `(oneof false val)` (a sum) and `(oneof false macro)` (a product) work, narrowed by `int?`, `sum?`, `product?`. `(if m …)` does not narrow: "a bool is expected here, and this is a maybe-val". The misuse `(+ m 1)` is refused: "argument 1 is a maybe-int, where a int is expected".
- **Cost and risk**: small and local, one function at a time. No output changes.

#### 7. Check kinds and port kinds as sums
- **What**: an obligation's `#:kind symbol` (8 kinds, `machine.fx:62-67`) and a port's `#:kind symbol` (`core.fx:107`) become sums.
- **Where**: 98 call sites pass a quoted kind to `fail!`, `check!` or `record!` (47 are `fail! ctx 'error`); 9 `(eq? kind '…)` tests in check.fx and machine.fx; ports.fx tests 3 kinds and has a dummy kind `'none` (`ports.fx:41`).
- **Why**: a misspelt kind is a check that is silently never reported as its kind; a sum refuses it.
- **Checked**: not run (same mechanism as 2).
- **Cost and risk**: `'error` becomes a named constant at 98 sites, slightly longer. Report text must still print the same words.

**Considered, not worth doing now**
- **None/some sums to `oneof false`**: 84 type sites of `(sumof (#:none unit) (#:some T))` (grep). They are already sums taken apart by `tagcase`; the change buys no safety.
- **A time limit on symbolic evaluation**: 5 corpus programs end in neither checker within 60 s (`docs/ratfink.md`), and `--timeout` bounds only solver checks. All state is at named region `@rf`, combo's at `@cb`, and the evaluator does I/O, so this is entry 27 (by design): a rewrite of every type.
- **`stage`**: the evaluator already compiles forms to closures (`rf-proc`). Nothing measured says where time goes, so no proposal.
- **`do-each` / `map-each`**: none of the 170 `iterate`/`loop` forms has either shape (`loops.py`); ratfink uses kit's `map` (234), `for-each` (72) and `filter` (45).
- **Cast after test**: `rf-int-of` (119), `rf-sym-of` (91) and `rf-str-of` (21) return 0, `'||` or "" for a wrong variant. `tagcase` is the remedy but longer; `rf-match` would remove many of them.

#### Surprises (files kept under `…/survey/ratfink/mods`)
1. **A bundle through a parameterised file fails at first use.** In `mods/main2.fx`, `high.fx` takes `base` as a parameter and makes `c.fx` with it. `m-e` is made and typed, with `high`'s type showing `(val all …)`, but calling `(m-e::four)` gives "`high` gives no value `all`, which the path `high::all` takes from it alone", reported at `main2.fx:4:8`. In `mods/v5` the same shape fails on `base::all`. One level of bundle, with clients that do not make other files, works.
2. **A no-parameter file loaded in two places is made twice.** In `mods/v4`, `high.fx` loads `base.fx` itself and the counter restarts at 1. So a bundle must be made once and passed down, which then meets surprise 1 if bundles nest.
3. **A file cannot re-export a module it makes.** `(include m-a)` in the file that defines `m-a`: "an `include` uses `m-a`, which the module defines: an included module is made before its items". The way round is `(define all (module (include m-a) …))`.
4. **`(import base::m-a)` is refused**: "the module, named by a variable". `(hide (include base::m-a))` works.
5. **`datum` is not a syntax type**: "a syntax type: `datum` is none (…)". The `mu`/`oneof` with `atom` and the trailmark is needed.

None of these is in `docs/fx26-surprises.md`; I wrote nothing there, as instructed.

#### What ratfink already does well (do not propose again)
- **Values**: `rf-value` is one `sumof` of 26 variants (`core.fx:51-77`), with products for terms, closures, records and contexts.
- **Control**: path ends and errors are typed aborts to `rf-tag`; `rf-catch`/`rf-protect` are prompts; `--split` captures the rest of a proof with `call-with-composable-continuation` under its own tag (`machine.fx:556`). No flags or sentinel returns in path control.
- **Effects**: two named effects, `rf-st` (state only, 594 subrs) and `rf-eff` (420), so the types say which code can abort or do I/O.
- **Tables by identity**: `eqtable` with `array-identity` for source locations (`reader.fx:29`) and write watches (`machine.fx:137`).
- **Other**: `poly` for the generic `htable`; kit's `iterate`, `let-fields`, `define-updater`; evaluation by compiling to closures.

## casing and kit

Survey of casing and kit. Nothing in the repository was changed; `git status` is as it was. Experiments are in `docs/survey-fx26-features/casing-kit` (called SCRATCH below). "Ran" means `fixpt eval` or `fixpt run` of a scratch file; `bin/casing` was run on scratch models only.

#### The `match` question

Converting the dispatchers about breaks even in characters. What it buys is arity checking, and casing lacks that today.

- **Counts** (grep over `casing/model.fx`):
  - 110 `(string=? h "…")` arms. `docs/macros.md` says 95.
  - 42 `(nth d N)`. The doc says 35.
  - 23 `(car args)` and 16 `(car (cdr args))`.
  - 7 two-name `or` arms and 4 `member-string? h` arms, which `match` would have to write twice or keep as guards.
- **Characters, measured**: `ival`'s 15 real arms (model.fx:1076-1096, without `sum`), text kept as written over stub helpers, run both ways with the same answers on six forms.
  - Arms: 1,140 characters to 1,021.
  - Helpers: `a1` and `a2` (154) become one `iv` (75).
  - That is 198 saved, about 13 an arm.
  - Extrapolated to all arms (an estimate, not a rewrite): 1,100 to 1,400, against a definition of about 1,200 and an import of 116 already paid.
- **`match` took every head tried at the first attempt**: `if`, `let`, `+`, `*`, `+%`, `neg%`, and `-` twice for two arities.
- **What casing says today for malformed forms** (ran `bin/casing` on `SCRATCH/mal-*.cs`):
  - `(~ r r A)`, `(in A A r)` and `(= (+ 1 2 3) 3)` are accepted, with the extra operands ignored. The last reports "instance found".
  - `(not)` and `(some (<: A))` give `fixpt resume: car or cdr of a non-pair`, with no "casing:" and no form.
  - `(= (+ 1) 2)` gives `casing: too short: ()`, which shows the tail, not the form.
  - Any fault exits 1 and loses the earlier commands' output, because `run-model-with` returns all its strings before any is printed.
- **With `match`**: a wrong count reaches the last clause (ran: "unknown operator, or a wrong number of operands" for `(+ 1)`, `(+ 1 2 3)`, `(if 1 2)`, `(neg)`).
- **A hazard, from reading, not run**: `ival`'s last arm calls `expr`, and `expr` sends any form headed by an integer operator back to `ival` (model.fx:810, 1102). A mis-counted `(+ 1)` would loop unless the last clause checks `(int-op? d)` first. Each converted dispatcher needs one such guard.
- **No test pins a message**: none of the 26 `casing/tests/*.out` files contains "casing: " or "non-pair". The messages can change freely, and malformed models are untested.

#### Candidates, best first

#### 1. Continuations: a model's fault as an abort to a prompt around each command
- **What**: a prompt per command and a `refusal` product (why, the form), in place of `(error (string-append "casing: " …))`.
- **Where**: 52 `(error` and 20 `(arity-error` in model.fx (e.g. :803, :44); the prompt would sit in `run-model-with` (:2144).
- **Why**: one bad command no longer loses the others' answers; the message always carries the form; the result becomes a sum that a web page or host can inspect. It also gives item 3's give-up a way out.
- **Checked**: ran `SCRATCH/refuse.fx`. Four commands, two faulty deep in a recursive translation, gave `("found 5" "refused: one operand is expected, in a list" "refused: not a formula, in an atom" "found 8")`.
- **Cost and risk**: small. One tag, `arity-error` and `nth` re-pointed, `cb-eff` users gain `goto`/`comefrom` on the tag's region. An abort mid-translation leaves a half-built circuit; each command builds its own (`make-ctx`), so that is harmless, but confirm it.

#### 2. Macros: `match` in `expr`, `ival`, `form`, `tc`, `tf`, `add-form`
- **What**: exact-arity patterns and one guarded last clause each.
- **Where**: model.fx:841-872, 1076-1102, 1152-1211, 1590-1643; 110 arms.
- **Why**: extra operands refused, not ignored; no bare `car` crash. Characters are a wash.
- **Checked**: as in the section above (`SCRATCH/ival-by-head.fx`, `ival-by-match.fx`).
- **Cost and risk**: about 110 arms by hand or by script. Operand evaluation order must be kept, since inputs are numbered in order (`mod` evaluates its second operand first). Speed is `docs/macros.md`'s own figure (0.34 s against 0.32 s); not measured again.

#### 3. Structural types and a time limit: results as data, and a three-way solve
- **What**: `run-command` returning an outcome sum and an instance product, not one string; `c-solve!` returning found / none / gave-up.
- **Where**: `casing/draw.fx:5-8` and `with-pictures` (:127) parse casing's own text back ("  name = {a, b->c}", "state N"); `run-command` (model.fx:2055) and `instance-shown` (:1441); `c-solve!` (circuit.fx:198).
- **Why**: draw, `--web` and a host get data. A time limit is nearly free on the solver side: `sat-set-deadline!` exists (combo/sat.fx:1127, used by combo/smt.fx:132) and casing never sets it. Today `c-solve!` is `(= … sat-sat)`, so with a deadline a give-up would print "no instance found".
- **The translation has no limit** and can blow up (up to 1,024 sets per unskolemized quantifier, nested). `attempt-within` cannot hold it: everything writes `@cb`, named in combo/sat.fx (surprises entry 27; not re-run). A step counter in `form` that aborts via item 1 would do.
- **Checked**: the sum's shape ran (`SCRATCH/records-as-sums.fx`, part 4). The deadline wiring was not run (no compiling).
- **Cost and risk**: medium. The printed text must stay byte for byte, as tests compare it; draw.fx is rewritten over data.

#### 4. Sums and unions in the model records
- **What**: multiplicity as a sum; "none" as `(oneof false …)`; `binding` as a sum.
- **Where**:
  - `#:mult string` in `sig-info`, `field-info`, `decl` (model.fx:75, 80, 228), with 25 comparisons such as `(string=? mult "one")`.
  - 27 comparisons against `""` for "none said" (`#:parent`, `#:region`, `#:mult`).
  - `binding` (:733) has a `#:now` flag plus a dummy `(m-none 1 1)` or `(the datum #f)` at 3 construction sites (:737, :879, :887).
- **Why**: a misspelt multiplicity or a forgotten `""` test becomes a checker error; `mult-holds` (:968) loses its silent `else c-true`.
- **Checked**: ran `SCRATCH/records-as-sums.fx`. `(oneof false mult)` with a sum inside, `(oneof false string)` told apart by `string?`/`bool?`, and the binding sum all worked first try.
- **Cost and risk**: medium, about 60 sites. The sig-facts code makes a symbol from the multiplicity's name (:1279, :1307) and would need a name-of-multiplicity.

#### 5. `quasiquote` for formulas made as data
- **Where**: 36 `(the datum (list|cons …` and 56 `(sym "…")`, mostly `declaration-facts` (model.fx:1266-1320), also :188, :2085, :1160.
- **Checked**: ran `SCRATCH/quasi.fx`. Four real sites both ways are `equal?`; 352 characters become 180.
- **Cost and risk**: small and mechanical; alibi did the same by script.

#### 6. kit: drop the 31 `plambda`s
- **Where**: 26 in `kit/lists.fx`, 5 in `kit/strings.fx` (e.g. lists.fx:29).
- **Why**: 1,487 characters of wrapper (parsed and summed).
- **Checked**: ran `SCRATCH/noplambda-lists.fx`, a module file with kit's `map`, `filter` and `delete` without `plambda`, loaded by a client with an effectful callback. The types are the same `poly` and the answers are right.
- **Cost and risk**: trivial text change, but everything loads kit, so `bin/heist-compile all` and the whole suite.

#### 7. casing: use what kit and Fixpt already give
- `string-append` is variadic (`vsubr pure string string`). casing nests 58 calls inside another: 928 characters. combo has 23, ratfink 1, the rest none.
- 31 map-shaped recursions in model.fx; 19 are one-variable `iterate`s that are exactly `map-each` (about 40 characters each).
- 8 find-by-name loops (`lookup` :738, `find-rel` :740, `find-sig`, `find-def`, `scope-of`, `bound-of`, two in `tc`) are kit's `find` with a predicate.
- model.fx loads none of kit's lists.
- **Checked**: counts by parser (`SCRATCH/nested_sa.py`, `loops.py`); not rewritten.
- **Cost and risk**: small.

#### 8. kit: what several programs write for themselves
- **File text**: `file-text` ×4, near-identical (editor/frame.fx:599, front/console.fx:55, ratfink/reader.fx:391, vault/vault.fx:403); 9 `tagcase (read-file` sites in 8 files.
- **Output**: 16 `write-out`/`write-err` wrappers in 11 files (`say` ×6).
- **`words`** ×5 (editor/base.fx:101, front/server.fx:62, front/console.fx:75, ratfink/fx26.fx:401, vault/vault.fx:129): kit's `string-tokenize`, but for space against whitespace.
- **List helpers kit already has**: `member?` ×4 plus casing's `member-string?`/`in-ints?` and combo/smtlib's; `index-of` ×4 (kit's `list-index`); `nth` ×5 (kit's `list-ref`, though ring's and blueprint's give 0 past the end).
- **Adoption gap**: alibi, blueprint, cfa, ring and vault load no `kit/lists.fx`. alibi alone has 15 hand-written membership loops.
- **Datum helpers**: only casing works on raw `datum` (`sym?`, `head`, `items`, `nth`, `len`, `shown`, model.fx:34-57). combo/smtlib.fx:133-141 has the same names over its own sum. `shown` prints a string as `?` and drops a dotted tail; a complete `datum->string` in kit would serve casing and alibi's staged code (entry 32).
- **Generality**: kit's types are as general as tried. Lists are acyclic at any place, so a list in a writable region (casing.fx's `(listof string @a)`) is walked by hand; kit.md already notes the missing `spin` variants.
- **Checked**: greps, tests excluded; not run.

#### 9. Generative type for circuit values
- **Where**: circuit.fx ("a circuit value is an int"), matrix cells, and model.fx, where positions, loop states, tuple indexes, atoms and circuit values are all `int`, and `ints` lists either (e.g. `per-loop` :773, `grounding` :901).
- **Checked**: ran `SCRATCH/lit-module.fx` and `lit-client.fx`. Arrays of `lit` work, and the misuses are refused: "argument 2 is a int, where a lit-module.fx..lit is expected", and `=` on two.
- **Cost and risk**: large (all three files). Run-time cost not measured.

#### 10. Do not do: `eqtable` for circuit.fx's hash-consing
- **What**: `(make-eqtable (identity-of ints))` keyed by the frozen input list, replacing `hashes`/`buckets`/`chain`/`mix`/`hash-ints`/`same-ints?` and the rehash (circuit.fx:64-107, 135-141).
- **Checked**: it works first try and is about 25 lines shorter, but slower. Three runs each, `fixpt run`:

| | eqtable | circuit.fx's own table |
|---|---|---|
| 300,000 asks of 100,000 gates | 0.14 s | 0.08 s |
| 3,000,000 asks of 500,000 gates | 1.75 s | 0.27 s |

- This is a "works, and is slower" case for `docs/fx26-surprises.md`. Files: `SCRATCH/hashcons-eqtable-big.fx`, `hashcons-by-hand-big.fx`.

**Not proposed**: `stage` or memoizing translations (the note's "not yet"). I have no profile of where casing's time goes, so there is no claim.

#### Surprises
- The `eqtable` result above: 6.5 times slower at the larger size, and the gap grows with size.
- `fixpt eval FILE` stops a long top-level expression: "! evaluation failed: evaluation step limit exceeded". The same work under `fixpt run` with a `main` finishes. The brief told surveyors to use `eval`, so timing experiments need `run`.
- Met again, both known:
  - A quoted list is a `datum`, not a `(listof datum acyclic)`: "argument 1 is a datum, where a (listof datum acyclic) is expected".
  - A `define` with a declared `subr spin` type is refused for reading its own globals; `define*` is needed.

#### Already used well (do not propose again)
- **casing**: module parameters for the solver; `define-updater` (four types); `let-fields`; `sumof` none/some results (14); `define-effect ro`; settings as a product with `with-…` setters.
- **kit**: `poly` over place, type, effect and region throughout lists.fx; `(oneof false nat)` for "not found"; typed macros with contracts; `match` in its own file.

## front, vault, blueprint and ring

Survey of front, vault, blueprint and ring for FX-26's features. Nothing in the repository was edited, compiled or tested. Experiments are in `docs/survey-fx26-features/front-etc` (called SCRATCH below); each "ran" means `fixpt eval` or `fixpt check` there, loading the repository's real modules by absolute path where it says so.

Summary: vault and front's hosts have the most to gain (records, sums, unions, ids, one serving loop). ring's numeric code is already well placed (every scratch array is in a `letregion`, every procedure is `spin`), so it gets time limits and `par` for free, with no speed gain measured. blueprint has little to gain.

#### Candidates, best first

#### 1. vault and console: record updaters in place of positional rebuilders (`define-updater`)
- What: replace `box-but` (10 positional arguments, 7 of them `int`), `turned`, `vault-of`, `with-agents`, `run-of` and the hand-written rebuilds with kit's `define-updater`.
- Where: `vault/vault.fx:100` (`box-but`), `:267`, `:283`; `front/console.fx:85` (`run-of`). Counted by `grep -o`: 9 `box-but` calls, 7 `vault-of`, 5 `with-agents`, 6 `run-of`, plus 3 whole-record rebuilds (`server.fx:200`, `:212`, `console.fx:141`): about 30 sites.
- Why: a swapped x/y/z or w/h/d is not caught today, since all are `int`. A typical call goes from about 180 characters to about 55 (`(box-but b (#:x …) (#:y …) (#:z …))`). Adding a field to `box` (as `to`, `rx`, `ry`, `rz` were) stops touching every caller.
- Checked: ran (`vault-types.fx`). **kit's `define-updater` refuses keyword labels as it stands**: `product-with: a field given is not one of the record's`. Its `same?` in `kit/records.fx:33` compares with `symbol?` only; casing's records use plain labels, while front, vault and ring all use `#:` labels. With `same?` also accepting two `keyword?`s that are `equal?` (scratch copy `records-kw.fx`), it works.
- Cost and risk: one line in kit (then `bin/heist-compile all`), about 30 mechanical edits. Programs that load the procedural macro pay about 15 ms once (surprise 23); vault and console are servers, so it does not matter.

#### 2. vault: a page's message parsed once into a sum; "none" as `(oneof false T)`
- What: a `command` sum (`#:add`, `#:move`, `#:delete` …) from `parse : string -> (oneof false command)`, then `apply-command` by `tagcase`. Alongside it: `number` returning `(oneof false int)`, `find` returning `(oneof false box)`, `#:to` as `(oneof false int)`, and "nothing changed" as `#f`.
- Where: `vault/vault.fx:231-358` (`apply-message`: 14 `cond` arms, each re-testing `(string=? kind "…")` and `(ok k)`); `:126` (sentinel -1000000000); `:534` (`(eq? new bs)` to detect no change); `:83` (`find` gives a list of one or none: 13 uses). The same sentinel pattern is in `front/server.fx:59` (-1) and `console.fx:210` (-1); `string->integer` already returns a union that those `typecase`s flatten to a sentinel (7 sites in front and vault, by grep).
- Why: a malformed number cannot be used as a coordinate by mistake. Today `(remainder (num 2) 360)` is safe only because every arm remembers `(ok 2)`. The undo, redo, quit, name and choose commands, now parsed separately by `substring` tests in `main` (`:505-529`), join the same sum, so the protocol in the file's header comment becomes one type.
- Checked: ran (`vault-types.fx`): `m 0 5 six 7 => not a command`, `m 9 1 1 1 => nothing`, `o 0 0 => world at 0 shut`. A product, a list and a sum each sit in a `oneof` with `false` without trouble.
- Cost and risk: a rewrite of about 130 lines of `apply-message` and the message arm of `main`. Tests (`web::vault`, the browser scripts) speak the protocol, so behaviour on bad input must stay "nothing sent".

#### 3. front: one serving loop, polymorphic in the host's state and effect
- What: a `serve` in `front/server.fx`, `(poly ((s type) (e effect)) …)`, taking the host's state, `allow?`, an event handler `(subr e (server s event) (sumof (#:go s) (#:stop int)))` and an idle step. `poll`'s `allow?` becomes `(subr e …)` too.
- Where: the loop `pselect` / `poll` / `each` over events is written out in `front/console.fx:180-192` and `vault/vault.fx:462-473`. The request preamble (GET only, favicon, viewer files, 403 without the token) is word for word in three hosts: `console.fx:198-206`, `vault.fx:479-487`, `editor/web.fx:274-282`. `allow?` is `(subr spin (request) bool)` at `server.fx:159` and `:194`.
- Why: today's `allow?` cannot read any state of the host. All three hosts write `(value-in query-value)` as a local binding (`console.fx:175`, `vault.fx:439`, `web.fx:262`), presumably to keep a global read out of the closure. A host with a table of tokens (vault's "who may see what", in its "not yet" list) is refused.
- Checked: `allow-spin.fx` (the real `poll`, an `allow?` reading a ref in `@host`) is refused: "argument 2 is a (subr (maxeff (read (globals allowed)) (read @host)) (request) bool), where a (subr spin (request) bool) is expected". `serve-poly.fx` (the poly loop over the real server module, a host handler writing `@host` and stdout) passes `fixpt check`; not run against a relay.
- Cost and risk: about 40 lines in server.fx, about 30 removed from each of console and vault. The editor keeps its own loop (it polls from its command loop) and would take only the shared preamble. `bin/heist-compile front editor` and vault after.

#### 4. vault and front: connection ids and box ids as generative types
- What: `conn-id` (front's) and `box-id` (vault's) by `define-generative`, in place of bare `int`.
- Where: `vault/vault.fx:363` (an agent is `(#:conn int) … (#:chosen int)`: a connection and a box side by side); `front/server.fx:51-55` (events carry `#:conn int`); `send!`, `respond!`, `close!` take `int`.
- Why: `(send! s (extract a #:chosen) …)` type-checks today. In vault the same loop handles box ids, connection ids, child indexes (`k ID INDEX`) and versions, all `int`.
- Checked: ran (`ids-misuse.fx`): "argument 1 is a ids..box-id, where a ids..conn-id is expected". A sealed id works as a product field and through `find` (`vault-types.fx`). Seal and unseal are the module's alone, so the module must export `as-box` and `box-number` as procedures. A generative type cannot be a `oneof` member (surprise 25), so "no alias" would be `(oneof false int)` holding a raw number, or a sum.
- Cost and risk: touches every signature in server.fx and its three hosts; do it together with candidates 2 and 3, not alone.

#### 5. JSON as quasiquoted data with one writer in wire.fx
- What: messages built as `` `(obj ("t" "agents") ("you" ,you) ("agents" (arr ,@…))) `` and written by one `json : datum -> string`.
- Where: `vault/vault.fx:154-170` (`world-json`), `:369-378` (`agents-json`), `front/console.fx:117-123`, `:223-226`. `"{\"t\"` literals by grep: 8 in console.fx, 3 in vault.fx, 3 in `editor/web.fx`.
- Why: the hand-written `first`-flag comma loops (2 in vault) and escaped-quote strings go; a missing `json-string` on a string field (an injection into the page's JSON) becomes impossible.
- Checked: ran (`json.fx`, with the real `wire.fx`): the output is character for character what `agents-json` writes, including key order and `é`.
- Cost and risk: a writer of about 20 lines, 14 sites. A datum is untyped: a typed tree (a recursive sum) would catch a mis-shaped message, but was not tried. Time is not measured: `world-json` runs on every change for every page.

#### 6. ring: time limits and `par` over ring as it is (a capability, no change needed)
- What: a host can wrap any ring layout in `attempt-within`, and run independent layouts in `par`, because every ring procedure is `spin` with its arrays in an anonymous `letregion`.
- Where: `ring/pure.fx:629` (`cut` stops itself at 200,000 sets with a counter in a one-element array, tested at `:680` and `:689`); `symmetric` and `in-parts` for callers (casing `--draw`, vault's `render`, the editor).
- Why: `cut`'s cost is the edges to the power `most` (docs/ring.md: 1.0 s at `most` 3 on an 82-edge graph); a host that draws while a user waits can bound it in milliseconds instead of sets.
- Checked: ran against the real `ring/pure.fx` (`par-ring.fx`, `par-time.fx`). `(par ((a (symmetric g1)) (b (symmetric g2))) …)` is accepted and gives the same answer as in sequence. `(attempt-within 5 (length (cut (cube 5) 3)) …)` took the timeout arm. **`par` gave no speed-up**: 10 ms against 10-11 ms, two runs each, on a 128-core machine, for a 4-cube and K(6,2).
- Cost and risk: nothing to change in ring. On a timeout the best cut found so far is lost (it lives in the region), so the counter inside `cut` still earns its place. Do not add `par` inside ring for speed.

#### 7. ring: integer codes as sums, and `else` arms in the item walkers
- What: `#:style 0/1/2`, `#:flow 0/1`, `#:shape 0/1`, `#:side 0..3`, `#:axis 0/1` as tags; blueprint's `#:kind 0/1/2` and trace's tones 1..4 likewise. The seven walkers over `item` get an `else` arm.
- Where: `ring/ring.fx:56-64` (the type), `:316` (`(axis (if (< side 2) 1 0)) (first (or (= side 0) (= side 2)))`), `:1515` (`(= style 2)`); `blueprint/sequence.fx:42-48`, `:158-164`; `blueprint/trace.fx:36-39`. Pass-through arms such as `(#:node k (go (cdr is)))`: 49 in ring.fx by grep, in `all-names` to `wants-of` (`:197-329`).
- Why: `item` is exported, so a caller can write `(sum #:style 7)` and get rows silently. The 49 arms are noise that each new item kind multiplies by seven.
- Checked: `tagcase` with `(else y …)` on a sum passes the checker (`serve-poly.fx`, `vault-types.fx`). Unit-payload tags are the shape of `(#:more unit)` in `http.fx`. The ring change itself was not run.
- Cost and risk: small and mechanical; `casing/draw.fx` uses only the constructors. With `else`, a new item kind no longer forces each walker to be revisited: keep full arms where that check is wanted.

#### 8. front: `start` waits by `pselect`, not a 5 ms loop
- What: wait for the relay's first line with `(pselect ((process-output pid) text …) ((sleep-until deadline) u …))`.
- Where: `front/server.fx:135-145` (a `tries` counter to 1000, `sleep-until` 5 ms each).
- Why: it wakes when the line comes; there is no counter, and the 5 s is a deadline, not 1000 sleeps plus their work.
- Checked: ran (`start-wait.fx`): a child that speaks after 0.2 s gives its line after 203 ms; a silent one gives up after 302 ms of a 300 ms limit. `attempt-within` is not the tool here: `attempt-io.fx` is refused, "an `attempt`'s body may be stopped half way, so it must do nothing another could see, and this one has (io process-control)" (by design, as surprise 27).
- Cost and risk: ten lines; every `--web` launcher starts through it, so run `web::` and `ui-web::` after.

#### 9. ring: a conflict as an abort to the layout's own prompt
- What: steps deep in the layout abort with the conflict's words; only `lay-out` holds the `(sumof (#:ok …) (#:conflict string))`.
- Where: `ring/ring.fx:892`, `:1058-1061`, `:1336`, `:1514`: 8 arms that only re-wrap `(#:conflict what (sum #:conflict what))`, and 11 tests of a string against `""` for "no conflict" (`first-conflict`, `:331`).
- Why: `""` stops meaning "all hold", and the nested `tagcase`s in `lay-rows` flatten.
- Checked: ran (`conflict-abort.fx`): with the tag made inside a `letregion`, the layout's type stays plain `spin` (the `goto` is masked), and it is still accepted as a `par` branch and inside `attempt-within`.
- Cost and risk: modest gain for touching the 340-line `lay-rows`; the SVG tests compare text. Worth doing only with other work there.

#### 10. ring.fx: node tables as arrays in a region, not lists read by `nth`
- What: sizes, rooms, ranks, places as `arrayof int` in a `letregion`, as solve.fx, stress.fx and pure.fx already have.
- Where: `ring/ring.fx:181` (`nth`), `:183` (`set-nth`): 159 uses of `nth` and 10 of `set-nth` by grep, e.g. `:626` inside the row loops of `across`.
- Why: docs/ring.md ("Measured") says it: "The layout keeps its tables as lists … Arrays inside a `letregion`, as the solver has, would be the fix."
- Checked: not run, not measured. The largest graph measured is 48 vertices at 0.24 s, most of it loading, so no gain would show at today's sizes.
- Cost and risk: large (lay-rows and lay-apart are 600 lines) for no measured gain; leave until a large graph is wanted.

#### 11. blueprint: a drawing as a list of typed shapes, written once
- What: `rect`, `line`, `path`, `text` make values of a `shape` sum; `svg-doc` writes them.
- Where: `blueprint/svg.fx:62-110` (7 constructors returning strings); callers join strings (`string-append` lines: 7 in sequence.fx, 6 in trace.fx, 33 in ring.fx).
- Why: the only real gain is a second consumer: vault's "a graph has no arrows and no constraints (ring's layouts are not used)" and blueprint's "no way to click on a diagram's part" both want the shapes, not the text. For SVG alone the strings are fine.
- Checked: not run.
- Cost and risk: every example test compares SVG text, so the writer must reproduce it exactly. Do it only when the second consumer is built.

#### Not worth doing
- **`letrena` for ring's scratch arrays**: they are already in `letregion`, absent from every type; alibi measured no time difference from an arena.
- **Solver state in a named region**: there is none. The only named regions are `@blueprint` (the bytes of `save!`), `@v` and `@a` in vault's `main`.
- **Tables by value** (`eqtable`) for vault's `find` or ring's `index-of` (10 uses): worlds are tens of boxes, and undo relies on the world being a shared list.
- **HTTP parts as sums** (method, opcodes, status): `parse-request` and `parse-frame` already return sums; the opcodes are six named ints used in one `cond` (`server.fx:171-178`).
- **`stage`**: nothing here interprets anything in a hot loop.

#### Surprises
- `kit/records.fx`'s `define-updater` does not take keyword labels, and says "a field given is not one of the record's", which points away from the cause. It is kit's fault, not FX-26's; one line (candidate 1).
- A `define-generative`'s seal and unseal cannot be imported from an inline `(module …)`: "`ids` gives other names than were read from the program before it was checked: its type has no `as-box`". By design, but the message took a moment; wrappers must be exported.
- `par` over two real layouts gave no speed-up (candidate 6). Not isolated: the work may be too small, or tasks may share a thread.
- `fixpt eval` has a step limit: a 20 s `attempt-within` over `cut` ended with "evaluation step limit exceeded", as fx26.md says a form's limit can.
- Nothing was refused that looked as if it should work.

#### Already using the language well
- ring: every numeric loop keeps its scratch in `letregion` arrays and is `spin` alone (solve.fx, stress.fx, pure.fx's `cost`, `renumbering`, `arrange`, `parts`, `cut`, space.fx); results are sums (`solved`, `drawing`, `placing`, `turned`); `graph-chart` and `sequence-chart` bind node names as variables so a mistyped name is refused.
- front: `event`, `parsed-request` and `parsed-frame` are sums; the server is a value with no module state; hosts wait by `pselect` on `process-news`; http.fx and wire.fx are `pure` or `spin` with nothing else.
- All four: module files of no state, kit loaded in `hide`, `loop` throughout.
