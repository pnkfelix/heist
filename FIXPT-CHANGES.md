# Changes Heist made to Fixpt

`fixpt/` is a squashed git subtree of Fixpt (`git@github.com:pnkfelix/fixpt.git`).
Heist edits it in place when the editor port needs something FX-26 lacks.
This file records each change: what was needed, why a library could not
do it, and what it cost. Kayak will need the same changes later
(see `docs/fx26-for-yank.md`, "Who does what").

## Base

- Fixpt `main` at 8c7cc5cc (pulled 2026-12-16, from GitHub; Fixpt's
  `TODO.md` §356: an imported macro's expansion may hold `()`, Heist's
  report of the same day). Heist builds again. Two changes to Heist's
  `.fx`, for what changed at c25e269b: `editor/eval.fx` names
  `session-commit!` as `(with #%fx session-commit!)`
  (`docs/requests/fixpt-standard-name-module-parameter.md`; surprises,
  entry 53), and `ratfink/eval.fx`'s local `else` is `otherwise` (entry
  54). `fixpt/` stays Fixpt's tree. After `fixpt prewarm` and
  `bin/heist-compile --force all` twice, 418 of 418 pass (2 skipped),
  with dumps (14.9 s) and without (59.1 s). Surprises 30, 43, 50 and 52
  run again: fixed. Fixpt's own suite not run. Not run: ratfink against
  shakedown, the benchmarks, and the other repros.
- Before: Fixpt `main` at c25e269b (pulled 2026-12-16, from GitHub; 81 commits:
  kernel words bindable and `#%fx::w`, modules' own macros and frames,
  `placing-in`, flat arrays' raw elements, multi-byte reads of bytes,
  pinned bytevectors, `mmap-file`, mappings in files and stores,
  sockets, data as bytes, a runtime's own barrier and heap pointer in
  registers). **Heist does not build on it:** a use of an imported
  macro whose expansion holds `()` ends the FX-26 front end
  (`docs/requests/fixpt-imported-macro-empty-list.md`;
  `docs/fx26-surprises.md`, entry 52), so `bin/heist-compile --force
  all` fails for the editor, combo, ratfink, casing and alibi, and
  Heist's suite was not run. `fixpt/` stays Fixpt's tree (two guards
  tried in `macros-walk.fx` did not mend it and were taken out).
  Fixpt's own suite not run.
- Before: Fixpt `main` at ad3fd59d (pulled 2026-12-02, from GitHub; Fixpt's
  `TODO.md` §326, 3: `eqv?` runs as its witness says, `eq?`, `=`,
  `string=?`, `utf8=?` or `bytevector=?`, and a table's key comparison
  compares strings a word at a time). Heist's `.fx` needed no change,
  and `fixpt/` stays Fixpt's tree. After `fixpt prewarm` and
  `bin/heist-compile --force all` twice, 417 of 417 pass (2 skipped),
  with dumps (14.0 s) and without (44.5 s). The style-cost benchmarks
  as before, on a machine with a load average of 15 to 20: the table
  keyed by a list of ints 0.46 s (`mapping`), 0.27 s by hand, 0.28 s
  kit's `htable`; dispatch by strings 0.22 s. Fixpt's own suite not
  run. Not run: ratfink against shakedown, and the other repros.
- Before: Fixpt `main` at b7396c3a (pulled 2026-12-02, from GitHub; Fixpt's
  `TODO.md` §331, §325 step 3, raw strings `#r"…"` and `#utf8r"…"`,
  symbols between bars written and read with a string's escapes):
  Heist's `docs/requests/fixpt-inlined-member-extract.md` is answered
  (its runner writes nothing), and `kit/tables.fx`'s hidden `top` is
  removed. `fixpt/` stays Fixpt's tree, with no change of Heist's.
  After `fixpt prewarm` and `bin/heist-compile --force all` twice, 417
  of 417 pass (2 skipped), with dumps (14.0 s) and without (44.1 s),
  before and after removing `top`. The table benchmark: `mapping`
  0.45 s, by hand 0.27 s, kit's `htable` 0.27 s. Fixpt's own suite not
  run, there being no change of Heist's to test. Not run: ratfink
  against shakedown, and the other repros.
- Before: Fixpt `main` at b92fccc7 (pulled 2026-12-02, from GitHub; Fixpt's
  `TODO.md` §329, §330 and §325's designs): both faults of Heist's
  `docs/requests/fixpt-mapping-in-dump.md` fixed there (an image's
  read-only half takes no object whose suffix may be written; a
  table's stamp counts a heap's moves; image version 17). **F10 is
  dropped:** `fixpt/` is Fixpt's tree again, with no change of Heist's.
  Heist's `.fx` needed no change. After `fixpt prewarm` and
  `bin/heist-compile --force all` twice, 416 of 416 pass (2 skipped),
  with dumps (14.0 s) and without (44.4 s); `fixpt-mapping-in-dump/run.sh`
  gives 0 for both; the table benchmark 0.43 s against 0.27 s by hand.
  Fixpt's own suite not run, there being no change of Heist's to test.
  Not run: ratfink against shakedown, and the other repros.
- Before: Fixpt `main` at bd090a49 (pulled 2026-12-02, from GitHub; Fixpt's
  `TODO.md` §325, steps 1 and 2, and §328): a table's hash is 32 bits,
  an index slot a word holding its entry's number and kept hash, lists
  and products of values hashed by loops of their own; image versions
  15 and 16. Heist's `.fx` needed no change. **F10 conflicted** (the
  index's code was written again, still a bytevector) and was made
  again on the new code; without it `fixpt resume` still faults
  (`fixpt-mapping-in-dump/run.sh`: 139; with it 0; its second fault is
  still there). After `fixpt prewarm` and `bin/heist-compile --force
  all` twice, 416 of 416 pass (2 skipped), with dumps (15.2 s) and
  without (50.4 s); Fixpt's own suite with F10, 1385 of 1385 (41
  skipped; a first run failed for a full disk, `No space left on
  device`, and was run again after `fixpt/target/debug` and
  `fixpt/target/tmp` were deleted). The table benchmark, on a machine
  busy with another suite (so not settled): 0.49 to 0.58 s against 0.30
  to 0.34 s by hand; Fixpt measured 0.44 s against 0.27 s. Not run:
  ratfink against shakedown, and the other repros.
- Before: Fixpt `main` at 5926600e (pulled 2026-12-02, from GitHub; Fixpt's
  `TODO.md` §326, its fifth part): a start with a procedural macro
  profiled, and the phase-1 namespace made ahead and kept in the native
  front end's image (81.2 MB to 85.1 MB). Heist needed no change; F10
  applies as it was. After `fixpt prewarm` and `bin/heist-compile
  --force all` twice, 416 of 416 pass (2 skipped), with dumps (13.8 s)
  and without (43.8 s); Fixpt's own suite with F10, 1385 of 1385 (41
  skipped). Run again: `fixpt-style-costs/run.sh` (entry 23 of
  `docs/fx26-surprises.md`: 4.3 ms from `.fasl`s, 18.6 before; 115 ms
  from source, 157 before) and `fixpt-mapping-in-dump/run.sh` (its
  second fault is still there); not run: ratfink against shakedown, and
  the other repros.
- Before: Fixpt `main` at 2d2d34d5 (pulled 2026-12-02, from GitHub; Fixpt's
  `TODO.md` §326 carried on): a module file calling another file's
  small member has it inlined; `(string->symbol "name")` of a literal
  compiled as `'name`; `(equal? x 'sym)` compiled as `eq?`, and `equal?`
  by its operands' types (`=` of `int`s, `string=?` of strings). Heist
  needed no change; F10 applies as it was. After `fixpt prewarm` and
  `bin/heist-compile --force all` twice, 416 of 416 pass (2 skipped),
  with dumps (13.9 s) and without (44.3 s); Fixpt's own suite with F10,
  1384 of 1384 (41 skipped). Run again: `fixpt-style-costs/run.sh`
  (entry 38 of `docs/fx26-surprises.md` fixed) and
  `fixpt-mapping-in-dump/run.sh` (its second fault is still there); not
  run: ratfink against shakedown, and the other repros.
- Before: Fixpt `main` at 3d3fb596 (pulled 2026-12-01, from GitHub; Fixpt's
  `TODO.md` §326 and §327): its answer to Heist's
  `docs/requests/fixpt-style-costs.md` (a module's small members inlined
  where another member calls them and behind a re-export, also from a
  `.fasl`; `equal?` of two atoms answered at once; and the finding that
  the report's quoted-symbol benchmark was wrong, which it was), and
  `flush` for kayak's I-cells (a standard procedure and an effect atom;
  nothing of Heist's uses it). Heist needed no change; F10 applies as it
  was (`eqtable.rs` is unchanged there). After `fixpt prewarm` and
  `bin/heist-compile --force all` twice, 416 of 416 pass (2 skipped),
  with dumps (13.9 s) and without (44.5 s); Fixpt's own suite with F10,
  1377 of 1377 (41 skipped). Run again: `fixpt-style-costs/run.sh`
  (entries 35 and 38 of `docs/fx26-surprises.md` fixed where measured,
  42 withdrawn) and `fixpt-mapping-in-dump/run.sh` (its second fault is
  still there); not run: ratfink against shakedown, and the other
  repros.
- Before: Fixpt `main` at 4fbd1a81 (pulled 2026-11-30, from GitHub; Fixpt's
  `TODO.md` §323 to §325): the table interface made again, in answer to
  Heist's `docs/requests/fixpt-tables.md` (§324). `eqtable` is now
  `(mapping k v r)`, the keys' region gone, made by `(make-mapping
  (identity-of T))`; a lookup is `(read r)`, so allowed in an `attempt`;
  `mapping-lookup` (a sum), `mapping-update!`, `mapping-clear!`, walks
  (`fx26:mappings.fx`: fold, for-each, keys, values) and
  `ordered-mapping`; `#:identity-via-rep` on a generative type makes it
  a key; structured keys hashed by a plan compiled once, entries dense
  in the order made. `pair-identity`, `ref-identity` and
  `array-identity` are gone. **Heist had to change:** s7st, ratfink and
  the CFA's model of FX-26 to the new names (`(identity-of T)` for each
  witness); and since making a witness of keys by identity now writes
  their region, `s7-new-ids` and `s7-new-table` (`s7st/table.fx`) say
  `(write @sc)`. **And Fixpt:** ratfink crashed at every start from its
  dump; F10, below. After `fixpt prewarm` and `bin/heist-compile --force
  all` twice, 416 of 416 pass (2 skipped), with dumps (13.9 s) and
  without (44.5 s); Fixpt's own suite with F10, 1371 of 1371 (41
  skipped). Run again: the repros of `docs/requests/fixpt-tables/`
  (entries 39 and 40 fixed, 41 in part) and of
  `docs/requests/fixpt-style-costs/`; not run: ratfink against
  shakedown, and the repros of entries 1 to 38.
- Before: Fixpt `main` at 799d0ed5 (pulled 2026-11-30, from GitHub; Fixpt's
  `TODO.md` §316 to §322): tables keyed by more than identity
  (`(make-eqtable (identity-of T))`: by value for `int`, floats, `char`,
  `bool`, `symbol`, `keyword`; frozen data by structure), asked for from
  alibi's table of predicates (`docs/fx26-surprises.md`, entry 26);
  `equal?` of data at any region and `eqv-by?` (entry 32, in part);
  syntax types for literals and a `match` whose binders are `,x`
  (§319). Heist needed no change for the pull; `fixpt/` is Fixpt's tree
  exactly. After `fixpt prewarm` and `bin/heist-compile --force all`
  twice (the first reported stale `.fasl`s; no dump stale after), 415 of
  415 pass (2 skipped), with dumps (13.8 s) and without (44.4 s). The
  repros of entries 25 to 36 run again (the list says each); not run:
  ratfink against shakedown, and the repros of entries 1 to 24. Heist
  uses none of the new forms yet.
- Before: Fixpt `main` at 9025322f (2026-11-27), pulled from GitHub: one commit,
  Heist's request of the day answered (`fixpt-tagged-literals.md`):
  `#Ltag"text"` is read as `(literal:tag #utf8"text")`, a use of the name
  `literal:tag`, in FX-26's profile; every writer writes it back as read.
  Heist needed no change for the pull; `fixpt/` is Fixpt's tree exactly.
  After `fixpt prewarm` and `bin/heist-compile --force all` (no dump
  stale after), 264 of 264 pass (2 skipped), with dumps (12.8 s) and
  without (40.5 s). Not run for this pull: ratfink against shakedown, and
  the repros of `should-work.md`. Heist does not use the literals in
  FX-26 yet (no `literal:img` is bound), but the editor now draws them
  in FX-26 buffers as it does in Scheme ones.
- Before: Fixpt `main` at e98d0c82 (2026-11-27), pulled from GitHub: Heist's two
  requests of the day answered, `import` from a module a parameter holds
  (0440cf2e, `fixpt-import-from-member.md`) and a repeated part in a
  repeated part in a macro's signature (802405af, e98d0c82,
  `fixpt-nested-repetition.md`); the write barrier's slow path keeps no
  floating-point register (0004c2ff). Heist needed no change for the
  pull; `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile --force all` (nothing stale or warned), 222 of 225,
  the 3 failing as before. Then the editor made in bundles (88982971's
  lists, `docs/cahoots-on-fx26.md`).
- Before: Fixpt `main` at c9dc9a69 (2026-11-27), pulled from GitHub: a sum's
  label written bare is warned of (ec31a434: `(sumof (ok T) …)`, `(sum
  ok v)`; a future version takes it only as a keyword), the arm64
  remembered set's budget (§276, §314), `made-code/` split by
  architecture, and a file's `;; fixpt-tidy:` opt-out. Heist had to
  change: every label written as a keyword, in every program, kit and
  their test programs, by `bin/fx26-keyword-labels` (14,534 rewrites in
  110 files: `sumof`, `sum`, `tagcase` arms, `productof`, `product`,
  `extract`; not quoted data, macro definitions, macro uses, numeric
  labels, nor `define-datatype` variants); the CFA reads a keyword label
  as its name (`fx-label`), and ratfink's reader, in FX-26 syntax, reads
  `#:n` as the label `n`. `fixpt/` is Fixpt's tree exactly. After `fixpt
  prewarm` and `bin/heist-compile --force all` (nothing stale or warned
  after), the tests but `conformance::`: 222 run, 219 pass, with dumps
  (16.6 s) and without (28.4 s), the 3 failing as before.
- Before: Fixpt `main` at 23af3a07 (2026-11-26), pulled from GitHub: a module
  parameter is marked, `(m T #:qualified)` (not included: its names
  reached as `m::name`, by `with` or `import`) or `(m T #:unqualified)`
  (included, hidden, as every parameter was); one with no mark behaves
  as `#:unqualified` but is warned of, a future version making it
  qualified; the old symbol `qualified` refused. Heist had to change:
  every module parameter marked as it behaved, 350 in 52 files
  (`#:unqualified`; ratfink/solver-combo.fx's five `qualified`,
  `#:qualified`); region, type and effect binders take no mark. The
  repros under `docs/requests/` are left as written. `fixpt/` is Fixpt's
  tree exactly. After `bin/heist-compile --force all` twice (nothing
  stale or warned after), the tests but `conformance::`: 222 run, 219
  pass, with dumps (16.7 s) and without (32.3 s), the same 3 failing as
  before. ratfink on the 35 quixbugs programs of the last sample that
  ended within 60 s: each report the same as on a0f2bfa2, byte for byte
  (`bitcount` run alone: it takes 54 s, and four at a time passed 60).
- Before: Fixpt `main` at a0f2bfa2 (2026-11-26), pulled from GitHub (by way of
  b18bd9b9 the same day; 60 commits since f2b2dc42). Answers to Heist:
  the native-code cache kept per heap (e5acbb77; Heist's F9 dropped,
  `fixpt-native-cache-across-heaps.md`); staged code loads files, each
  load a fresh module (58dd8f0a), and a module of the program's made by
  `include` (cbfcf5b6), gaps 1, 3 and 4 of `fixpt-live-modules.md`; a
  session's steps load files and define syntax (8ebdf0c4, b18bd9b9: gap
  2 for sessions, not `stage`); `should-work.md` entries 5, 14–17, 19,
  20 and 22 fixed, 1 in part, 2 settled (TODO §304). Also: `utf8`, a
  UTF-8 text type, and views `bytes`/`str` (TODO §306, §310); `define*`
  without a type refused (§309); cell-verifier work (§307, §308).
  Heist had to change (001711a8): bytes to text is `bytes->utf8` then
  `utf8->string`, text to bytes `utf8->bytes` of `string->utf8`, in 15
  places; combo's `bytes` type renamed `cb-bytes` (`bytes` is standard
  now); five macro signatures binding `body` in two facts written as one
  (two are warned of, to be refused). `fixpt/` is Fixpt's tree exactly.
  After `fixpt prewarm` and `bin/heist-compile --force all` twice (69 s;
  nothing stale after), the tests but `conformance::` (which needs
  `../inthematrix-rrof`, not on this machine): 222 run, 219 pass, with
  dumps (16.8 s) and without (30.8 s); the 3 failing are
  `ui::column-number`, `ui::dired-rename-fails` and `ui::shell`, which
  failed on f2b2dc42 too. ratfink on shakedown's corpus (80ed588, all of
  quixbugs and every eighth of the rest, 179 programs, `--solver
  combo`, 60 s each, four at a time), on a0f2bfa2 and on f2b2dc42 (a
  worktree of 1b5041fd, built apart): 169 reports the same byte for byte,
  none differing, 10 past 60 s on both. Every should-work repro run again
  (`should-work.md` says each). Not run: ratfink's playback (it needs
  Larceny, another repository's binary).
- Before: Fixpt `main` at f2b2dc42 (2026-11-19), pulled from GitHub: the FX-26
  parse's check that no later form makes a definition's name a macro is
  linear in the program, not its square (1e8b983a); TODO §292 (gensyms'
  printed names) and §301 (scaling tests) written. Heist needed no
  change. Every repro of `docs/requests/should-work.md` run again: the 21
  open entries are as quoted there. `fixpt/` is Fixpt's tree exactly.
  After `fixpt prewarm` and `bin/heist-compile --force all` twice (83 s;
  nothing stale after), all 210 tests pass, with dumps (10.2 s) and
  without (24.0 s); ratfink's corpus 123 of 124, playback 12 of 12, its
  FX-26 tests' reports unchanged, with its dump and without; the
  editor's tests 9 of 9, its UI scenarios 101 of 101, the CFA's 14 of 14.
- Before: Fixpt `main` at e5a55c09 (2026-11-18), pulled from GitHub: our
  `fixpt-macro-imports-2.md` items 1 and 2 fixed (TODO §298, §300: a
  file's `syntax-rules` macro expanding to its procedural one in a module
  file; `rename` of a file's own macro); item 3 in part (TODO §300, steps
  1–3): a module file imports a module parameter's macros in a `hide`,
  `(hide (import-with-syntax m))`, their expansions reaching what the
  parameter's file hides through its "frame"; a top-level instance
  (step 4) deferred. Also `should-work.md` §13 fixed (a program's
  `import-with-syntax` reads from the program's directory), and a
  `.fasl` not as a build left it is now refused rather than read around
  (TODO §299; FIXPT_STALE_FASL=source to read from source). Heist needed
  no change. `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile --force all` (58.9 s, then 16.9 s, nothing stale or
  refused), all 210 tests pass, with dumps (9.9 s) and without (21.8 s);
  ratfink's corpus 123 of 124, playback 12 of 12, its FX-26 tests'
  reports unchanged, with its dump and without; the editor's tests 9 of
  9, its UI scenarios 101 of 101, the CFA's 14 of 14.
- Before: Fixpt `main` at 7d5ab26d (2026-11-18), pulled from GitHub: our
  `fixpt-macro-imports.md` fixed (TODO §298: a parameter chain that
  imports macros compiled in time doubling with each file; a `.fasl`'s
  load recorded by another file's relative path); a `.fasl` names a
  load's load by its route (§294); the old `(macro/addressed (export σ
  (rho …)) defn)` spelling refused (§288), which Heist does not use.
  Heist's 42 module files that kept their own `loop`, `iterate`, `when`
  and `unless` (those with module parameters, and `kit/lists.fx`) now
  import them from `kit/macros.fx`; only s7st keeps its own (`should-work.md`
  §13, still open). `fixpt/` is Fixpt's tree exactly. After `fixpt
  prewarm` and `bin/heist-compile --force all` (17.3 s; from no `.fasl`s,
  45.6 s), all 210 tests pass, with dumps (12.6 s, the machine loaded)
  and without (25.5 s); ratfink's corpus 123 of 124, playback 12 of 12,
  its FX-26 tests' reports unchanged, with its dump and without; its
  start-up without its dump the same with kit's macros as with its own
  (0.76 s, interleaved); the editor's tests 9 of 9, the CFA's 14 of 14.
- Before: Fixpt `main` at 6f7bd739 (2026-11-18), pulled from GitHub:
  `write-file-unflushed` (a file replaced whole and atomically, not
  durably; Kayak's request) and `scripts/timed` (a recurring step's
  expected time, from the machine's history). Heist needed no change.
  `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile --force all` (17.4 s; the first run, 35 s, said
  every `.fasl` stale, as before), all 209 tests pass, with dumps (10.1
  s) and without (24.9 s); ratfink's corpus 123 of 124, playback 12 of
  12, its FX-26 tests' reports unchanged, with its dump and without.
- Before: Fixpt `main` at 272aebcf (2026-11-18), pulled from GitHub: local
  binders shadow macros (TODO §295: a `let`'s, a `lambda`'s or a use's
  binder of a macro's name was refused, and a list a macro's name heads
  is read by its scope); `a::b::c` paths in both front ends (TODO §296,
  step 1). Heist needed no change: its only `::` in FX-26 is in a string
  (`editor/eval.fx`'s doc of `M-:`). `fixpt/` is Fixpt's tree exactly.
  After `fixpt prewarm` and `bin/heist-compile --force all` (17.2 s; the
  first run, 43 s, said every `.fasl` stale, as before), all 209 tests
  pass, with dumps (10.1 s) and without (24.4 s); ratfink's corpus 123 of
  124, playback 12 of 12, its FX-26 tests' reports unchanged, with its
  dump and without; `main.fasl` 505 KB.
- Before: Fixpt `main` at 5d4e932e (2026-11-18), pulled from GitHub: our report
  of a batch `compile-file`'s 6 MB `main.fasl` fixed (TODO §294: a file's
  text read for its maker without expanding it at the session's top
  level, where `fx26.fx`'s macro `loop` refused `main.fx`'s `iterate`);
  `import-with-syntax` in module files; the macros of an instance of a
  file with module parameters; module paths in `with` and `select`;
  FX-26's `gensym`; symbols' names kept in their heap, the symbol table
  weak. Heist dropped `ratfink/no-fasl` and `bin/heist-compile`'s
  `no_fasl`: `main.fasl` is 505 KB, compiled with the others or alone,
  and ratfink without its dump starts in 0.84 s from it (0.99 s from
  source). `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile --force all` (30 s; the first run, 41 s, said every
  `.fasl` stale, as before), all 209 tests pass, with dumps (10.0 s) and
  without (22.6 s); ratfink's corpus 123 of 124, playback 12 of 12, its
  FX-26 tests' reports unchanged, with its dump and without.
- Before: Fixpt `main` at 05854885 (2026-11-16), pulled from GitHub: two
  commits toward caching expansions (TODO §290): recursive syntax types
  as values, not indices into one table, and a procedural macro's
  aliases named per form. Heist needed no change. `fixpt/` is Fixpt's
  tree exactly. After `fixpt prewarm` and `bin/heist-compile --force
  all`, all 209 tests pass, with dumps (9.9 s) and without (22.1 s);
  ratfink's corpus 123 of 124, playback 12 of 12, its FX-26 tests'
  reports unchanged; the macro repros as before.
- Before: Fixpt `main` at f9001a3d (2026-11-16), pulled from GitHub: macros'
  signatures in shapes and facts, `(macro (_ part …) made fact …)`;
  `syntax-rules`' literals are trailmarks, `#:trailmarks (name …)`, and
  R7RS's empty `()` of literals is refused; macros that define macros,
  `begin-for-syntax`, procedural macros' transformers run in a phase-1
  namespace and checked by contracts; `define-generative` names its
  conversions; fresh names per form; the write barrier and nursery
  reworked. Heist dropped the `()` from its 88 `syntax-rules` in FX-26
  (70 in its programs, 18 in the repros; not `s7st/prelude.fx`'s, which
  are Scheme), and in
  `tools/macros/`'s templates; the repros `ellipsis-pattern-tail.fx` and
  `literal-overlap.fx` write `#:trailmarks (else)`, `works.fx` its
  signature as `(macro …)`. `fixpt/` is Fixpt's tree exactly. After
  `fixpt prewarm` and `bin/heist-compile --force all` (16.7 s, from 24),
  all 209 tests pass, with dumps (10.0 s) and without (24.5 s);
  ratfink's corpus 123 of 124, playback 12 of 12, its FX-26 tests'
  reports unchanged. The `.fasl` format's size (`fixpt-fasl-run.md`) is
  untouched, and `ratfink/no-fasl` stays.
- Before: Fixpt `main` at 196dd2a8 (2026-11-14), pulled from GitHub: our
  `fixpt-fasl-run.md` fixed (the reader scanned the text for ASCII once
  a node), and the FX-26 front end's spans in characters. Ratfink run
  without its dump: 6.6 s, from minutes. Its `main.fasl` (6 MB, for
  12.6 kB of source) still loads ten times slower than the source, so
  `bin/heist-compile` now leaves the files in `TARGET/no-fasl` uncompiled
  and removes their `.fasl`s: `ratfink/main.fx` alone. Ratfink without its
  dump, 0.64 s. `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm`
  and `bin/heist-compile --force all`, all 209 tests pass, with dumps
  (9.8 s) and without (21.5 s); ratfink's corpus 123 of 124, playback 12
  of 12, its FX-26 tests' reports unchanged, with its dump and without.
- Before: Fixpt `main` at fcb33f0b (2026-11-13), pulled from GitHub: heap syntax
  (the front ends read, expand and parse syntax in the heap, and hand it
  to each other with no text between); a dump stands alone unless made
  with `--check-sources`; `,disassemble` names modules' members; a
  sleeping task wakes while another spins; caches shared between debug
  and release builds; faster checkers and tests. Heist needed no change;
  `bin/heist-dump`'s comment now says a dump stands alone. `fixpt/` is
  Fixpt's tree exactly. After `fixpt prewarm` and `bin/heist-compile
  --force all`, all 209 tests pass, with dumps (10.0 s) and without (22.6
  s, from 19.6); ratfink's corpus 123 of 124, playback 12 of 12, its
  FX-26 tests' reports unchanged. **Regression:** `fixpt run` of
  ratfink without its dump (`HEIST_NO_DUMP=1`) takes some 6 minutes,
  from 8 s, all in loading `main.fasl`; editor start-up 685 to 891 ms.
  Requested: `docs/requests/fixpt-fasl-run.md`.
- Before: Fixpt `main` at 4e130166 (2026-11-12), pulled from GitHub: a
  session's front end native by default, with no Scheme engine made
  unless lowered code runs; primitives that run code rooted across by
  every machine (a latent soundness bug); procedural macros' transformers
  compiled; globals and symbols in chunked tables, an image's in a
  generation of their own; faster tests and prewarm. Heist needed no
  change. `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile --force all`, all 209 tests pass, with dumps (9.8 s)
  and without (19.6 s, from 20.9); ratfink's corpus 123 of 124 (once, of
  three runs, p006's SMT log differed too, its report the same; alone
  three times, the same), playback 12 of 12, its FX-26 tests' reports
  unchanged.
- Before: Fixpt `main` at dd5a6665 (2026-11-11), pulled from GitHub: `fixpt
  prewarm` also caches the bootstrap program as the native compilers'
  tests compile it. Heist needed no change. `fixpt/` is Fixpt's tree
  exactly. After `fixpt prewarm` and `bin/heist-compile --force all`, all
  209 tests pass, with dumps (9.8 s) and without (20.9 s); ratfink's
  corpus 123 of 124, playback 12 of 12, its FX-26 tests' reports
  unchanged.
- Before: Fixpt `main` at eed406e0 (2026-11-11), pulled from GitHub: our macros
  request's items, answered: a file with module parameters uses its own
  macros (1(a)); `import-with-syntax` in a module file refused, "not
  yet", where it panicked; a program's `import-with-syntax` of a file of
  macros alone works; a macro's use may bind a keyword as the loop's
  name. Also `hide` at a program's top level, and a `load-moduleof` fix
  for Kayak. Heist needed no change to run; it now uses its macros in
  the 43 files with module parameters where they pay, and in uses that
  name a keyword, 47,980 characters saved (`docs/macros.md`). A keyword
  alone as a part of a use is still refused, as a binder in the
  pattern's list or as an expression (`keyword-args.fx`, in the request);
  three loops stay as they were. `fixpt/` is Fixpt's tree exactly. After
  `fixpt prewarm` and `bin/heist-compile --force all`, all 209 tests
  pass, with dumps (9.6 s) and without (20.3 s); ratfink's corpus 123 of
  124, playback 12 of 12, its FX-26 tests' reports unchanged.
- Before: Fixpt `main` at 5983942d (2026-11-11), pulled from GitHub: binding
  shapes (`docs/research/binding-shapes.md`: each form's binding
  structure known before it is checked; `with`'s fallback for names
  defined nowhere retired; `modnames`); hygiene step 3 (a module file
  uses its own macros, our macros request's 1(a)); macro provenance;
  faster shaping and parsing. Heist changed for one rule: **a module's
  names that begin with `%` are not given by `with`**, as they are the
  checkers' own (`k-type-shape`, `Checker::shape_held`). Code staged
  against s7st's `s7-rt` named its abstract types `%value`, `%global`,
  `%lams` and its tables `%tables`: refused, `` `%value` is not a type ``,
  on every machine. Renamed `rt-value`, `rt-global`, `rt-lams`,
  `rt-tables` (`s7st/lower.fx`). The editor's eval session gave `%unit`
  for `(begin form %unit)`: refused, `` `stage-module` gives other names
  than were read from the program before it was checked ``; the code now
  ends in `#u`, and the session gives no `%unit`. `fixpt/` is Fixpt's tree
  exactly. After `fixpt prewarm` and `bin/heist-compile all` (its first
  run says each old `.fasl` stale as it replaces it), all 209 tests pass,
  with dumps (9.6 s) and without (20.1 s, from 16.0); ratfink's corpus
  123 of 124, playback 12 of 12, its FX-26 tests' reports unchanged.
  `import-with-syntax` in a module file now panics (`parse.rs:1971`), where
  it was refused: noted in `docs/requests/fixpt-macros-from-heist.md`.
- Before: Fixpt `main` at 07b0d743 (2026-11-09), pulled from GitHub: procedural
  macros (`er-`, `sc-` and `rsc-macro-transformer`, a prototype, in both
  front ends); an error carries the expression whose check found it; the
  checker's frames made small and held to a budget, with a shadow stack
  for when the stack runs low. Heist needed no change. `fixpt/` is
  Fixpt's tree exactly. After `fixpt prewarm` and `bin/heist-compile
  all`, all 209 tests pass, with dumps (9.3 s) and without (16.0 s);
  ratfink's corpus 123 of 124, playback 12 of 12, its FX-26 tests'
  reports unchanged.
- Before: Fixpt `main` at f6d31209 (2026-11-09), pulled from GitHub: macros in
  FX-26 (`define-syntax`, `syntax-rules` with its signature inferred,
  `import-with-syntax`, `#%toplevel`, keyword constructors, `define-data`);
  each syntax node carries the expansion that made it (51684f66); a wait
  masked away leaves `spin`, and typed cells' waits on a closing region
  too; io kinds that never wait (`clock-read`, `stdin-poll`,
  `process-control`); bounded effect variables `(e effect (within E))`.
  Heist needed: the syntax nodes' new last field in every `tagcase` that
  takes one apart (`atom`, `lst`, `dotted`, `vec`: 41 patterns in
  `editor/resolve.fx`, `editor/syntax.fx` and `cfa/fx26.fx`). The new
  effect rules refused nothing of ours. `fixpt/` is Fixpt's tree exactly.
  After `fixpt prewarm` and `bin/heist-compile all`, all 209 tests pass,
  with dumps (9.3 s) and without (15.5 s); ratfink's corpus 123 of 124,
  playback 12 of 12, its FX-26 tests' reports unchanged.
- Before: Fixpt `main` at 26ee4ad1 (2026-11-07), pulled from GitHub: true unions
  and intersections (`oneof`, which `union` was and is still read as;
  `anyof`; `allof`); `tupleof` and `tuple`, and `tagcase` taking apart by
  position only a tuple's fields; `(listof T)` acyclic by default; no
  variant named by a type form; typed macros (a prototype); the three
  keys of loads and places; a module reshaped once. Heist needed no
  change to run: nothing of ours took a named product apart by position.
  But its 41 `(union …)` types are `(oneof …)` now (ratfink's `union` is
  a variant's name, kept), and the editor's lists of FX-26's words gained
  `oneof`, `anyof`, `allof`, `tupleof`, `restrict`, `tuple` and
  `attempt-within`. `fixpt/` is Fixpt's tree exactly. After `fixpt
  prewarm` and `bin/heist-compile all`, all 186 tests pass, with dumps
  (9.2 s) and without (15.5 s); ratfink's corpus 123 of 124, playback 12
  of 12, its FX-26 tests' reports unchanged.
- Before: Fixpt `main` at ec10e701 (2026-11-03), pulled from GitHub: `+` and `-`
  name the argument that is wrong, as every other call does (82fedd92);
  process programs ask the status before taking the output (19b31f10);
  cellular code in its words' bloblets on arm64. Heist needed: the
  `eval-refused` screen's new wording (M-: now refuses `(+ 1 "x")` as it
  says, no longer taking it for a form of another type), and the status
  asked first wherever output was taken before it (the editor's CFA and
  s7st servers, s7st's `rm`, ratfink's z3), lest the last output be lost.
  `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile all`, all 186 tests pass, with dumps (9.2 s) and
  without (15.9 s); ratfink's corpus 123 of 124, playback 12 of 12, its
  FX-26 tests' reports unchanged.
- Before: Fixpt `main` at dd369934 (2026-11-01), pulled from GitHub, which has
  the fixes of Heist's reports (Upstream, below), `attempt-within`, the
  evaluator's missing standard procedures, and FX-26's native compiler
  on arm64. Heist needed no change to its code but to drop the CFA's
  `the int`; `fixpt/` is Fixpt's tree exactly. After `fixpt prewarm` and
  `bin/heist-compile all`, all 186 tests pass, with dumps (9.1 s) and
  without (15.2 s); ratfink's corpus 123 of 124, playback 12 of 12, its
  FX-26 tests' reports unchanged.
- Before: Fixpt `main` at 63b95ef0 (2026-11-01), pulled from GitHub, which has
  Heist's F8 (staged code native, compiling while native code runs, a
  sealed module staged against) done Fixpt's way, without Heist's
  raw-pointer borrow; and heap types (a stage's, a session's and a
  `.fasl`'s types by rep, not by printed text). Heist's own edits
  dropped; `fixpt/` is Fixpt's tree exactly. Heist needed: `spin` where
  an effect reads `@globals` (b9ed7daf dropped the first definition's
  exemption; 8 written effects, and `list-buffers`, typed `pure` though
  it calls a global), and a `the int` in cfa/fx26.fx (below). After
  `fixpt prewarm` and `bin/heist-compile all`, all 181 tests pass, with
  dumps (8.7 s) and without; ratfink's corpus 123 of 124 as before.
- Before: Fixpt `main` at 71de5b88 (2026-10-31), pulled from GitHub by Heist's
  836648da (squash a3b4fd3a), which has Heist's F7 (`length` counting
  without a vector), and `append` and its kin counting lists the same
  way; Heist's own edit dropped, `fixpt/` Fixpt's tree exactly. After
  `fixpt prewarm` and `bin/heist-compile all`, all 181 tests pass (33.8
  s); ratfink matches shakedown as before (corpus 123 of 124, playback
  12 of 12, its FX-26 test reports unchanged).
- Before: Fixpt `main` at 59114584 (2026-10-31), pulled from GitHub by Heist's
  ef441e76 (squash 3e64f9e3): heap dumps on the FX-26 front end (`fixpt
  dump`, `fixpt resume`, `dump-heap!`; Heist uses none yet), sessions on
  the FX-26 checker, Scheme's `eval`, evidence bounds, and TODO §188's
  splitting of the front end's files. Heist needed no change; `fixpt/`
  is Fixpt's tree exactly. After `fixpt prewarm` and `bin/heist-compile
  all` (19.7 s), `cargo nextest run`: 135 of 183 pass. The rest fail on
  this Mac whatever Fixpt is: the 13 conformance libraries (no
  ~/Dev/LangPlay/inthematrix-rrof here), combo's 32 (macOS's /bin/sh,
  bash 3.2, cannot parse combo/tests/run.sh's `case` in a `$( )`; under
  `zsh --emulate sh` all 32 pass), and ui::shell, ui::dired-rename-fails
  (their screens dash's and GNU mv's) and ui::column-number (not yet
  committed). Start-up and ratfink's shakedown not measured this time.
- Before: Fixpt `main` at 9478dd70 (2026-10-30), pulled from GitHub by Heist's
  7aaab7ef (squash 1ea420c3): `stage` (FX-26's `eval`, step 1), and the
  front end run quiet (no poll in it preempts for the program's tasks).
  Heist needed no change; `fixpt/` is Fixpt's tree exactly. After
  `fixpt prewarm` and `bin/heist-compile all` (19.1 s), all 179 tests
  pass; ratfink matches shakedown as before (corpus 123 of 124, playback
  12 of 12, its FX-26 test reports unchanged); an idle *shell* still
  wakes the editor 8 times in 4 s. Start-up, median of 20: the editor
  0.46 s, and 0.46 s on 09dbb15f measured beside it (the 0.44 s below
  was the machine on a quieter afternoon); s7st 0.74 s; the CFA's server
  1.18 s; combo's server 0.11 s; ratfink 0.22 s, as on 09dbb15f.
- Before: Fixpt `main` at 09dbb15f (2026-10-30), pulled from GitHub by Heist's
  e0c8face (squash d0d61fcb), which has Heist's F5 and F6 (Fixpt
  `DONE.md` §185 and §132); Heist's own edits dropped, `fixpt/` now
  Fixpt's tree exactly. Fixpt's adjustments: the primitives are 525–528,
  after keywords' (522–524), which Fixpt added meanwhile (`#:name`,
  typed-macro groundwork, sums joining at branches); and `process-exit`
  waits until the reader has read all the process wrote, not only for
  the exit. After `fixpt prewarm` and `bin/heist-compile all` (19.0 s),
  all 179 tests pass; ratfink matches shakedown as before (corpus 123 of
  124, playback 12 of 12, its FX-26 test reports unchanged).
  Start-up from `.fasl`s, median of 20 (before: on 70382694 with F5 and
  F6): the editor 0.44 s (the editor as at c7b1c8a6, 0.41 s here, 0.44 s
  before: Fixpt is faster, and the editor's lists, dired and the rest
  since cost some 30 ms to load); s7st 0.74 s (0.74 s); the CFA's server
  1.18 s (1.15 s); combo's server 0.11 s (0.11 s); ratfink 0.22 s (0.22 s).
- Before: Fixpt `main` at 70382694 (2026-10-30), pulled from GitHub by Heist's
  02fa619d (squash 3c34eead). Fifteen commits, none Heist's request:
  a program's and a module's `.fasl` spliced into the heap once, not
  read and copied as a graph, and a definition's stamp digesting its
  type by structure; the native front end's entries called as native
  code, its syntax cached with it, and an FX-26 session's checker made
  once; arenas and reaps holding large objects, and a place's limit
  (TODO §180, §181). Heist needed no change. After `fixpt prewarm` and
  `bin/heist-compile all` (18.6 s), all 135 tests pass; ratfink matches
  shakedown as before (corpus 123 of 124, playback 12 of 12, its FX-26
  test reports unchanged).
  Start-up from `.fasl`s, median of 20 (before: the same measure on
  e4af8997 with kit adopted, 2026-10-29): the editor 0.42 s (0.43 s);
  s7st 0.74 s (0.87 s); the CFA's server 1.15 s (1.35 s); combo's server
  0.11 s (0.14 s); ratfink on a one-proof FX-26 file 0.22 s (0.26 s).
- Before: Fixpt `main` at e4af8997 (2026-10-29), pulled from GitHub by Heist's
  c7837be9 (squash d4be8147). Three of Heist's requests, done:
  a maker's file is known by its first form, the rest not read
  (8202075e; `fixpt-module-type-per-dependent.md` cost 1,
  `fixpt-load-time.md` item 1); substitution leaves alone a type it
  cannot change, so a module type given to a dependent is not copied
  for it (80f8b222, cost 2); and a region binder a call leaves unsolved,
  used only as a pair's region and only allocated and read, is
  `acyclic` (e4af8997, `fixpt-region-default-acyclic.md`, as Heist
  prototyped it). After `fixpt prewarm` and `bin/heist-compile all`
  (19.1 s), all 135 tests pass. Heist has no edits of its own on it.
  ratfink matches shakedown as before (corpus 123 of 124, playback 12
  of 12, its FX-26 test reports unchanged), and the region request's
  repros run.
  Start-up from `.fasl`s, best of 5: an empty program 0.03 s (0.03 s);
  the editor 0.44 s (0.53 s); s7st 0.85 s (0.86 s); the CFA's server
  1.34 s (1.34 s); combo's server 0.13 s (0.28 s); ratfink on a
  one-proof FX-26 file 0.25 s (0.75 s).
- Before: Fixpt `main` at 61a2e792 (2026-10-29), pulled from GitHub by Heist's
  8ce93dbe (squash 79849167): masking keeps `read` and `write` on a region
  only the result's type mentions (Heist's request,
  `docs/requests/fixpt-mask-hides-acyclic-writes.md`), so a procedure that
  writes what it returns says so, and is refused where instantiated at
  `acyclic`; the front end native on every machine that runs native code,
  and its caches mapped, not copied. Heist had to say two reads it made:
  `s7-parse-number` (`s7st/read.fx`) and its caller `s7-bar-symbol?`
  (`s7st/print.fx`) now declare `(read @sc)`, the region of the value
  they build and look at (s7st and the CFA, which shares the files, were
  refused without them). After `fixpt prewarm` and `bin/heist-compile all`
  (14.5 s), all 131 tests pass, and the request's repro is refused, both
  checkers agreeing. Heist has no edits of its own on it. Start-up from
  `.fasl`s, best of 5: an empty program 0.03 s (0.05 s); the editor
  0.53 s (0.56 s); s7st 0.86 s (0.90 s); the CFA's server 1.34 s
  (1.40 s); combo's server 0.28 s (0.30 s); ratfink on a one-proof FX-26
  file 0.75 s (0.73 s). The same within noise, but for the empty program.
- Before: Fixpt `main` at 6505d8bb (2026-10-29), pulled from GitHub by Heist's
  cc42544a (squash 8488d79f): images as tables of sections, a static
  area in the heap that the front end's image is read into first, and a
  write barrier by generation. After `fixpt prewarm` and
  `bin/heist-compile all` (20.9 s, the .fasls an older Fixpt made
  stale), all 131 tests pass. Heist has no edits of its own on it.
  Start-up from `.fasl`s, best of 5, against b2609b6a measured the same
  hour: an empty program 0.05 s (0.05 s); the editor 0.56 s (0.53 s);
  s7st 0.90 s (0.88 s); the CFA's server 1.40 s (1.37 s); combo's server
  0.30 s (0.29 s); ratfink on a one-proof FX-26 file 0.73 s (0.71 s).
  The same, within noise, or a little slower: these commits are for
  collections, and their own measure of start-up (an empty program,
  50.6 ms to 49.1 ms) is below what these runs resolve.
- Before: Fixpt `main` at b2609b6a (2026-10-29), pulled from GitHub by Heist's
  c2d66a71 (squash 769f4412): `fixpt prewarm`, which makes an
  executable's front-end caches before they are wanted (2.6 s and 3.1 s
  cold, after a build); a call-out's field is the call-out itself; a
  foreign call roots its caller's code. `.fasl`s an older Fixpt made are
  stale; after `fixpt prewarm` and `bin/heist-compile all` all 131 tests
  pass. Heist has no edits of its own on it. From clean: the editor
  3.0 s, s7st 5.2 s, the CFA 7.5 s, combo 1.7 s. Start-up from `.fasl`s
  as on 21f4b60e, within noise: an empty program 0.05 s, the editor
  0.53 s, s7st 0.87 s, the CFA's server 1.35 s, combo's server 0.29 s.
- Before: Fixpt `main` at 21f4b60e (2026-10-29), pulled from GitHub by Heist's
  a3658e7d (squash 2b4f03ea): Heist's load-time request in part
  (`docs/requests/fixpt-load-time.md`) -- an executable's image found by
  its trailer alone, images this executable wrote loaded without a CRC or
  `Heap::verify`, mapped and spliced in place, made for a fixed base;
  the CRC eight bytes a step where it is kept; subtyping's trail looked
  up by pair, module types proven below one another remembered; and an
  inferred list printed alike by both checkers
  (`docs/requests/fixpt-checkers-print-list-arguments.md`, Heist's).
  Still open: `parse::takes_modules_at` reads a whole file for its first
  form. `.fasl`s an older Fixpt made are stale; after `bin/heist-compile
  all` all 131 tests pass. Heist has no edits of its own on it. From
  clean: the editor 2.9 s, s7st 5.3 s, the CFA 7.7 s, combo 1.7 s; 23 MB
  in all. Start-up from `.fasl`s, against ec7a02b0: an empty program
  0.05 s (0.18 s); the editor through main.fx 0.55 s (0.79 s); s7st 0.90 s
  (1.07 s); the CFA's server 1.38 s (1.56 s); combo's server 0.29 s
  (0.48 s).
- Before: Fixpt `main` at ec7a02b0 (2026-10-28), pulled from GitHub by Heist's
  d2879d07 (squash f47238d0): the checkers print an imported list type
  alike (`docs/requests/fixpt-checkers-print-lists.md`, Heist's request),
  so `fixpt check editor.fx` no longer says they disagree; built-in module
  files get `.fasl`s; a `.fasl` keeps native code. The `.fasl`s an older
  Fixpt made are said stale and their sources run, but s7st's and the
  CFA's tests compare that warning, so they failed until
  `bin/heist-compile all` (8.5 s). Then all 99 tests pass (5 UI tests on a
  retry). Heist has no edits of its own on it. From clean, compiled
  (`bin/heist-compile all`, which now has a `cfa` target): the editor's 20
  files in 3.0 s (`frame.fx` 0.8 s, the rest 0.01-0.3 s each); s7st's 13
  in 5.5 s (`expand.fx` 1.5 s, `prims.fx` 1.0 s, `machine.fx` 0.6 s); the
  CFA's, after s7st's (the same `.fasl`s, byte for byte), 7.7 s
  (`scheme.fx` 1.0 s, `engine.fx` 0.5 s); 16 MB in all. Start-up, from
  source against from `.fasl`s: the editor loaded through main.fx 3.0 s
  against 0.79 s; s7st to its prompt and out at end of input 3.9 s
  against 1.07 s; the CFA's server likewise 5.1 s against 1.56 s.
- Before: Fixpt `main` at fff9f9e4 (2026-10-28), pulled from GitHub by Heist's
  3922431e (squash 2c45243c): the recursive types a substitution makes
  interned, and a maker's `.fasl` naming its parameters' types again. The
  editor through main.fx starts in 1.96 s from `.fasl`s (2.56 s before),
  5.30 s from source (5.86 s). `.fasl`s an older Fixpt made need no
  cleaning: each is said stale ("another fixpt made it") and its source
  loaded. Still: `fixpt check editor.fx` says the checkers disagree, in
  how they print a list type (TODO.md). Heist has no edits of its own on
  it.
- Before: Fixpt fc9e56fe (2026-10-28), pulled by Heist's
  598ccfe7 (squash 5b0960cc): a program's `.fasl` names types by the
  earlier files' abbreviations, and recursive types print as their minimal
  graph (`docs/requests/fixpt-program-fasl-types.md`, Heist's request).
  `bin/heist-compile all` in 13.3 s (s7st's alone was 444 s); s7st's
  `.fasl`s 4.0 MB, and it starts in 1.08 s against 3.90 s from source.
  Heist has no edits of its own on it.
- Before: Fixpt b26b2efc (2026-10-28), pulled by Heist's
  90390000 (squash 33105471): a module file's `.fasl` names the standard
  types and the closed types it repeats. The editor from `.fasl`s
  (`bin/heist-compile`) starts in 2.56 s against 5.86 s from source, and
  its tests pass with them. A program's `.fasl` still writes its types in
  full, so s7st's are unusable (`docs/requests/fixpt-program-fasl-types.md`).
- Before: Fixpt 8ff01fe3 (2026-10-28), pulled by Heist's
  556d8e43 (squash f1c8eabb): `.fasl` files of module files and programs
  (`fixpt compile-file`; Fixpt `docs/research/fasl.md`, `DONE.md`
  §156-§157), a maker's kept with its parameters as written. Heist's tests
  pass on it. Tried in a copy, not adopted: the editor starts in 5.0 s
  from `.fasl`s against 5.9 s from source; through eldoc.fx 2.65 s against
  4.75 s, as Fixpt measured, but making main.fx from modules read from
  `.fasl`s costs 2 s against 0.5 s from source, with or without main's
  own `.fasl`.
- Before: Fixpt 0c2e4dd5 (2026-10-28), pulled by Heist's
  ea918aa7 (squash 36335552): native code on arm64 only -- a module's
  maker with frames past 4080 bytes, `new`/`make-array` and their region
  forms in line, and compiled code's names, lines and values in `lldb`.
- Before: Fixpt 35bf4c4f (2026-10-28), pulled by Heist's
  48ec00d0 (squash 8beaa5b8): `(module-parameters ())`, a maker of no
  arguments that `load-module` and `load-moduleof` take (Heist's ask,
  given the user in conversation).
- Before: Fixpt 62261413 (2026-10-28), pulled by Heist's
  2dde955f (squash 52e491a8): a module's `define*` used as a value
  (`docs/requests/fixpt-define-star-in-modules.md`, Heist's request; Fixpt
  `DONE.md` §148), `(m T qualified)` module parameters, not included, and
  include made cheaper in the FX-26 checker by interning types and keeping
  the cyclic walk by type (`docs/requests/fixpt-include-cost.md`, Heist's
  request; §149, §151); frozen regions covariant in lifetimes (Kayak's,
  §150).
- Before: Fixpt 6447f9b0 (2026-10-28), pulled by Heist's
  30d080c6 (squash f6f8274a): `module-parameters` of modules and
  expressions as module items (`docs/requests/fixpt-module-file-parameters.md`,
  Heist's request), and strings at a region, `(stringof r)`.
- Before: Fixpt 2d706414 (2026-10-28), pulled by Heist's c8eacb3c
  (squash 2b137803): a module's maker in native code, however many its
  items (`docs/requests/fixpt-native-module-makers.md`, Heist's request;
  Fixpt `DONE.md` §145).
- Before: Fixpt 5731f52e (2026-10-27), pulled by Heist's
  a9d57d8b (squash 358e4450): region and heap `new`/`make-array` in line
  in x86_64 native code (`docs/requests/fixpt-region-alloc-inline.md`,
  Heist's request; branch s7st had pulled it, b7b60d98, by 82b06f73,
  merged since), `load-moduleof` and
  `restrict`, compiled code named to `gdb` and `lldb` with source lines,
  and a syscall's effect with no `(io sys)` required.
- Before: Fixpt 8793b0cb (2026-10-27), pulled by Heist's 550e2fcb
  (squash c2cfe8cf): queries by type and effect and `consumes T`.
- Before that: Fixpt 991ec476 (2026-10-26), pulled by Heist's cea14dba
  (squash 83dbcee8), with F1–F4 upstream.
- Earlier: Fixpt 1e4d4ed6 (2026-10-25), added by Heist's 86eff712.

## Upstream

F5 and F6 below are on Fixpt's `main` too (`DONE.md` §185, §132), as
of 09dbb15f, with the adjustments the Base entry says. F1–F4 below are all on Fixpt's `main`, as Fixpt `DONE.md` §129–§132
(Heist's requests), rebased onto Fixpt's syscalls (8c7111da). The
entries below stay as the record of what Heist asked for and why; Fixpt's
`DONE.md` and `docs/fx26.md` are now the definition. Where upstream
differs from what Heist had:

- F1: `attempt1` is in `check-env.fx`'s `k-built-in-only-table`, which
  replaced the `symbol=?` chain, so the leading-`%` test is gone.
- F3: `%fx26-type-at` is primitive 509, after the syscall primitives
  (506–508).
- F4: `(io process)` is the twelfth I/O kind, code 11, after `(io sys)`.

Reported by Heist and fixed by Fixpt, as of a0f2bfa2:

- **F9, the native-code cache across heaps**
  (`docs/requests/fixpt-native-cache-across-heaps.md`): Fixpt's
  e5acbb77, a table for each heap by its serial, a dead heap's dropped.
  Heist's own fix (F9 below) is dropped; the entry stays as the record.

Reported by Heist and fixed by Fixpt, as of dd369934:

- **A `nat` refused where an `int` is expected, loading a `.fasl`**
  (`docs/requests/fixpt-nat-int-from-fasl.md`): Fixpt's 1d721773, the
  import gives the standard base types and `nat ≤ int` compares names.
  cfa/fx26.fx's `(the int …)` dropped.
- **R4's findings from the editor's `eval`** (`docs/fx26-for-yank.md`,
  R4): Fixpt's d144eeb5 (a session's steps see the module's types; a
  `poly` within an equi-recursive type; a global of a `poly` type read;
  a module's effect as a stage's), 3e026d63 (`attempt-within`, a time
  limit, for a form that does not end), and b6906ca2 with dd369934 (a
  resuming handler works, its control declared; the refusal now says why
  a prompt does not mask). Heist's probes: `docs/requests/bench/eval/`.

Still open in Fixpt's `TODO.md`:

- §131: whether `type-at` stays a primitive or becomes a syscall that a
  module built into Fixpt declares (`define-optional-syscall type-at
  "fx26:type-at/1"`), so that the editor needs no `--syscalls`. A module
  file cannot hold a declaration yet (`fixpt/docs/research/syscalls.md`,
  "What Fixpt does", 4).
- §132, a `pselect` arm for a process (F4, "What it does not do"), is
  done: F6.

## Reading and moving the base

- Our changes: `git diff 550e2fcb HEAD -- fixpt/`. After a pull, use the
  pull's merge commit instead. (Not the `Squashed 'fixpt/' …` commit
  itself: its tree is Fixpt's, not under `fixpt/`.)
- Taking upstream: `git subtree pull --prefix=fixpt ~/Dev/LangPlay/fixpt main --squash`,
  or `git@github.com:pnkfelix/fixpt.git` in place of the local path.
  Upstream rebases its `main` at times; a squashed pull does not care.
- Offering a change upstream: `git subtree split --prefix=fixpt` gives a
  branch of Fixpt's tree with our commits on it.

## Changes

### F1. `attempt`: a failure caught in place, at a cancellable body (language)

- **Needed for:** the editor's turns. A command that does `(car nil)`
  must end with a message in the echo area and leave the editor running.
  This is R2 in `docs/fx26-for-yank.md`, done differently from what R2
  proposed there.
- **What changed:**
  - A new form, `(attempt e on-failure)`, documented in
    `fixpt/docs/fx26.md` under "`attempt`".
  - Runtime: `attempt1` in `processes.fx`. It is `race2` with one
    branch, whose failure handler gives the "lost" outcome to
    `on-failure` instead of failing.
  - Typing: `synth_attempt` (Rust) and `k-attempt-te` (FX-26). These
    share `race`'s cancellability check, now factored out as
    `cancellable` and `k-cancellable`.
  - Parsing: `processes.rs` and `parser-forms.fx`. The head lists in
    `parse.rs`, `syn.rs` and `parser-exps.fx` gained `attempt`, and
    `check-env.fx`'s `k-built-in-only?` gained `attempt1`.
  - The type `%processes:attempt1` in `standard.rs`.
- **Why not a library:** a library can't catch a trap. The machines
  already turn a failure in a monitored group into an abort to the
  scheduler's prompt (`sched::task_failed`), and `attempt` reuses that.
  What needed a typing rule was the body's restriction.
- **Why this shape:** Fixpt's §86/§89 keep `error` as a panic, "caught
  only at a task's boundary … never in place". The checker shows that
  an `attempt`'s body can leave nothing half done (race's rule), so the
  body *is* a task's boundary, and §86 stands. R2's original proposal,
  catching any fault in any dynamic extent, would have reversed it.
- **What it asks of programs:** the code that may fail must not write
  shared state. In the editor, a turn returns its new state, and the
  sends and spawns it wants, as values, and the scheduler commits them
  outside the `attempt`. States are persistent (a rope).
- **Machines covered:** all twelve; both checkers agree. Tests are in
  `programs/attempt` (four ways, ten schedules) and `preempt.rs` (each
  machine).
- **A cost found on the way:** the FX-26 checker's `k-lookup` runs
  `k-built-in-only?` on every name it looks up, and that is a chain of
  `symbol=?` tests. One more name in the chain pushed a test that runs the
  front end under the 20M-step limit (`direct.rs`,
  `native_session_adapters_aborts_and_stack_maps`) over the limit. The
  chain now tests for a leading `%` first, which makes it cheaper than it
  was before F1. (Upstream has since made it a table: see "Upstream".)
- **Found a bug on `fx-ast-eval`**, fixed as F2.
- **Found a hazard in the test harness**, older than F1: the
  scheduler's prompt tag is kept once in the runtime's state (`%sched`
  12 and 13). One test session runs the evaluator written in FX-26 and
  the compilers in turn, and a tag one of them made is no use to the
  other. So `(race 1 2)` compiled and then evaluated in one session fails
  with "a prompt tag is expected", and after a longer program it fails
  with "the wrong number of arguments". The existing directories happen
  to order their programs so that this never shows. `programs/attempt`
  did not, so its evaluator way now has a session of its own
  (`common::with_own_eval`). A real run uses one way, so it is not
  affected.
- **Not done:**
  - A richer failure value (kind, span) than the message string.
  - Heap exhaustion is still a Rust panic.
  - Cancelling a running `attempt` from outside, which would serve C-g.
- **Kayak will need:** the form, the cancellability rule it shares with
  `race`, and a failure in a group aborting to the scheduler's prompt on
  each of its tiers.

### F2. The evaluator's failed task is quiet until the scheduler takes it (bug fix)

- **Needed for:** F1's tests. The bug is older than F1: `race`
  branches and monitored processes fail by the same path.
- **The bug:** on `fx-ast-eval` only, when a monitored task fails,
  `efail` asks the runtime (`TASK_FAILED`, op 38) and aborts to the
  scheduler's prompt. The current task is still the failed one until
  `run-task` takes the failure (op 37), and the evaluator polls before
  every application. If its tick, every 4096 applications, fell in that
  window, `PREEMPT_WANTED` said yes. `preempt` then `suspend`ed to a
  prompt that had just been left, giving "call-with-composable-continuation:
  no prompt for this tag". The native machines check that the prompt is
  on the stack (their `reachable`); the evaluator's ops cannot.
- **What changed:** `fixpt-runtime/src/sched.rs`, `op::TASK_FAILED`:
  the failed task enters `quiet` when a tag is returned, so it is not
  preempted again before the failure is taken. Quiet is per task, and a
  new task starts without it.
- **Found by:** a subagent, from a trace of the `%sched` ops. The
  reproduction is `programs/attempt/evaluator-after-failure.fx`; where
  the ticks fall is why it needed an earlier top-level form and more
  than about 600 failures.
- **Kayak will need:** nothing, unless it grows an evaluator that runs
  a program's scheduler as its own values.

### F3. `type-at`: the checker's type at a place in a program text (primitive)

- **Needed for:** the editor's C-c t, the type of the expression at
  point. This is the first piece of R10's "the elaborated program as
  data", and of the "reader and checker as libraries" asked for in
  `fx26-for-yank.md`.
- **What changed:**
  - **The primitive:** `type-at : (subr (io fs-read) (string int) string)`.
    It checks a program text with the checker written in Rust, keeping
    each expression's type (`record_types`, as the verifier does), up to
    the form the place is in. It gives the innermost expression's span (in
    characters) and type as `"START END TYPE"`, or `"error START END
    MESSAGE"`. Its effect is reading the files the text loads.
  - **The checking:** `crates/fixpt-fx26/src/typeat.rs`.
  - **The runtime:** a hook, `Runtime::type_at`, which `Fx26Session`
    installs, since the checker is above `fixpt-runtime`, and
    `%fx26-type-at` in `prim.rs`.
  - **Its names elsewhere:** `standard.rs` (its type), `lower.rs`,
    `debts.rs` (it cannot fail), and `eval-prims.fx` (the evaluator
    written in FX-26 calls the host's).
  - **Regenerated** (`FIXPT_BLESS=1 cargo test -p fixpt-fx26 --test
    layout`): `standard.fx` and `native-direct-x64-layout.fx`. I first
    edited `standard.fx` by hand. It is generated from `lower.rs`, its
    header says so, and `tests/layout.rs` checks it. The test caught it.
- **Why a primitive:** the checker kept types by node already; what a
  program lacked was a way to ask. Loading the checker written in FX-26
  into a program would compile about 24,000 lines on every start. The
  primitive uses the one the session has.
- **Machines covered:** all twelve, with the same answers
  (`programs/typeat/basic.fx`).
- **Measured:** on the editor's own program (220 KB, seven files), 21 ms
  near its start and 0.44 s near its end.
- **Not done:**
  - **Text past an error.** It stops at the first refusal before the
    place.
  - **Instantiations at a place** (`facts.insts`) and effects. These are
    for R10's flow analysis.
- **Names in what it prints** (added after): the checker keeps a
  `define-type`'s name only for data that mentions no variable
  (`closed_named`), so a `subr`, or a product holding one, printed
  expanded, and the editor's types ran to thousands of characters.
  `type-at` now prints a type, and each named type, with no names at all,
  then puts each named type back where its text appears, longest first.
  - **Printing.** That needed a printing mode with no names,
    `Checker::print_expanded`. In it, closed data keeps its name, and a
    cycle prints by its distance up (`%^2`), so that a recursive type
    reads the same wherever it is printed.
  - **Modules.** A module's types and effects read as `(select m t)` are
    resolved first: the effects through `selected_effect`, the types
    through `select_map`, which then applies a family it finds applied.
  - **Families.** One-parameter families (a module's `(actor s)`) are
    named when applied to a named type that is in the result:
    `(actor frame)`.
  - **Result:** `in-buffer` prints as `(subr pure ((actor frame) command)
    (msg buffer))`, as written.
  - **Cost:** 69 ms near the start of the editor's program and 0.5 s
    near its end. Families applied to every named type, before limiting
    them to those in the result, took 0.4 s more a query.
  - **What it is:** a printing, not a judgement. Two names of one type
    print as the first in order.
- **Kayak will need:** the same primitive, over its own checker.

### F4. Programs run beside this one: `(io process)` and `process-*` (primitive)

- **Needed for:** the editor's M-x compile, M-x grep, M-! and M-x shell:
  running the editor's own tests from inside it and visiting the places
  their output names. This is R7's "the world outside", for programs, in
  `fx26-for-yank.md`.
- **What changed:**
  - **A new I/O kind, `(io process)`**, the eleventh (upstream, the twelfth): `IoKind::Process`
    (`ast.rs`), and in the checker written in FX-26 `k-io-kind-name` and
    `k-io-kind-code` (`check-types.fx`) and `io-any` (`eval-types.fx`).
  - **Six primitives:**
    - `process-start : (subr (maxeff (io process) (read r)) ((listof string r) string) (sumof (started int) (failed io-error)))`,
      a program and its arguments, and a directory (`""` means this one's);
    - `process-output : (subr (io process) (int) string)`, what it wrote since last asked;
    - `process-status : (subr (io process) (int) (sumof (running unit) (exited int) (signalled int) (unknown unit)))`;
    - `process-write : (subr (io process) (int string) (sumof (done unit) (failed io-error)))`;
    - `process-close-input : (subr (io process) (int) unit)`;
    - `process-signal : (subr (io process) (int int) unit)`, a signal to its group.
  - **The runtime:** a table of processes in `World` (`world.rs`). Each
    process's standard output and error are one pipe, which a thread of
    its own reads into a buffer, so that asking never waits. Its output
    is decoded as UTF-8: a character cut by a read waits for its rest,
    and a byte that is not UTF-8 becomes U+FFFD.
  - **Status:** a process is `running` until it has exited and its
    output has all been read, so one more `process-output` after
    `exited` gives the rest.
  - **Sessions:** each process starts in a session of its own (`setsid`,
    `tty::new_session`). With no controlling terminal, a shell cannot
    take the editor's terminal for job control. At first I used only a
    process group of its own, and `sh -i` was stopped trying (SIGTTOU).
    The session's group is what `process-signal` signals, so C-c C-c
    reaches what a shell runs.
  - **The unsafe code** (`setsid` between fork and exec, `kill`) is in
    `tty.rs`, which was already the crate's one place that calls the
    system.
  - **Names elsewhere:** `docs/fx26.md`, `prim.rs`, `standard.rs`, `lower.rs`, `debts.rs`
    (they cannot fail), and `eval-prims.fx`.
  - **Regenerated:** `standard.fx` and `native-direct-x64-layout.fx`.
- **Why a primitive:** nothing in FX-26 could start a program.
- **What it does not do:** a program cannot wait for a process. There is
  no `pselect` arm for one, as there is for `(read-byte)`. The editor
  polls every 50 ms while a process runs, and every 500 ms otherwise.
  An arm would need:
  - a waker list per process in the scheduler (`sched.rs`), as there is
    for the standard input;
  - the reader threads to wake `wait_stdin`'s `poll` (a pipe it also
    polls);
  - the arm's syntax in both parsers.
  - **Also not done:** a pseudo-terminal for the program, so programs
    see no terminal (`sh -i` says so, and runs without job control);
    environment variables; separate standard output and error.
- **Machines covered:** all twelve, and both checkers agree.
  `programs/process/basic.fx` writes to a shell's input, reads its
  output and status, and starts a program that does not exist.
- **Also fixed: column limits.** The tidy test (`fixpt-tidy`,
  `fx_size.rs`) found lines over 100 columns that F1 and F3 had added,
  in `check-processes.fx`, `parser-forms.fx` and their tests. I had run
  only `fixpt-fx26`'s tests after them, not the whole workspace. They
  are now wrapped, and the whole workspace's tests pass.
- **Kayak will need:** the I/O kind, and the same six primitives over
  its own runtime.

### F5. What a path is: `file-info` and `read-symlink` (primitive)

- **Needed for:** the editor's dired listings, which told a directory
  from a file by trying to list each name, and could show no size, time
  or permissions; and s7st's `file-exists?`, which read the whole file,
  and was false for a directory.
- **What changed:** two primitives, as SRFI 170 names them:
  - `file-info : (subr (io fs-read) (string) (sumof (info (productof (kind (sumof (file unit) (directory unit) (symlink unit) (other unit))) (size int) (modified int) (mode int))) (failed io-error)))`,
    what the path itself is (`lstat`: a link not followed), its size in
    bytes, when last modified (seconds since the epoch), its permission
    bits;
  - `read-symlink : (subr (io fs-read) (string) (sumof (target string) (failed io-error)))`.
  - **The runtime:** `prim.rs` (at the end of its table: 522 and 523),
    `world.rs` (`file_info`, `read_symlink`); Rust's `std::fs`.
  - **Names elsewhere:** `standard.rs`, `lower.rs`, `debts.rs`,
    `eval-prims.fx`, `docs/fx26.md`'s table. **Regenerated:**
    `standard.fx`, `native-direct-x64-layout.fx`.
- **Cut, 2026-10-30:** F5 first had five more, which changed files:
  `delete-file`, `delete-directory`, `rename-file`, `create-directory`,
  `copy-file`. The user pointed out that running the system's programs
  could do those, as Yank's dired does (`rm -r`, `mv`, `cp -R`, `mkdir
  -p`); what was missing was a way to wait for one without stopping the
  other tasks, which F6 added. So they went, and the editor and s7st run
  the programs. What a path *is* stayed a primitive: it is asked often (a
  listing asks it of every name), and its answer is data, not text to
  parse.
- **Why a primitive:** nothing in FX-26 could ask what a path is but by
  running `ls` and parsing what it writes, which differs between systems
  and cannot hold every name. A syscall (`docs/fx26.md`, "Syscalls")
  would not do: its types are plain (no product or sum to give the
  answer or an `io-error`), and only a runtime's own code may declare one.
- **Machines covered:** one of each kind: `fixpt-cli/tests/io.rs`'s
  `files_inspected`, of `tests/programs/io/fs.fx` (a file, a directory, a
  link and its target, a missing path); both checkers agree on it.
- **Kayak will need:** the two primitives over its own runtime.

### F6. A task waits for a process: `pselect` arms for its output, its end, and any process's news (language, primitive)

- **Needed for:** the editor's processes (M-x compile, grep, shell, s7st
  and the CFA's servers), which it polled every 50 ms while one ran; and
  running a command and waiting for it without stopping the other tasks.
  Fixpt's `TODO.md` §132, Heist's own request after F4.
- **What changed:**
  - **Two `pselect` arms:** `((process-output p) text body …)`, ready
    once process `p` has output to take, `text` what `process-output`
    gives; `((process-exit p) how body …)`, ready once it has ended and
    all its output has been taken, so that an arm for the output sees all
    of it before the end, `how` what `process-exit` gives;
    `((process-news) p body …)`, ready once any process has output to
    take or has ended unseen, `p` its number: for a set of processes
    known only as the program runs, which no arm of a fixed `pselect`
    can name (and a `race` of arms cannot: its branches may do no I/O).
    An end is seen once `process-status` says it or `process-exit`
    gives it, and is then no news. Both parsers
    (`processes.rs`, `parser-forms.fx`), and both checkers' types for the
    events, `(event (io process))` (`standard.rs`, `check-env.fx`).
  - **A primitive:** `process-exit : (subr (io process) (int) (sumof
    (exited int) (signalled int) (unknown unit)))`, how a process ended,
    waiting until it has (as `read-byte` waits, no task running
    meanwhile); its output need not have been taken. In an arm, at once.
  - **Primitives too:** `process-news : (subr (io process) () int)`,
    the first process with news, -1 if none.
  - **Used by:** the editor's main loop, which waits for a key or a
    process's news, not polling every 50 ms; its listings' `rm`, `mv`,
    `cp` and `mkdir` (`run-command!`); s7st's `delete-file`.
  - **The scheduler** (`sched.rs`): events 46–48 (output ready, a waker
    given, taken back), 49–51 (ended) and 52–54 (any news); three lists
    of wakers in its state; `timers_wait` sleeps on the processes too, and runs the
    wakers of those that are ready.
  - **The runtime** (`world.rs`, `tty.rs`): a wake pipe, made with the
    first process, neither end blocking; each process's reader thread
    writes a byte to it after each read and at the end, and a thread of
    its own waits for its exit without reaping it (`waitid`, `WNOWAIT`)
    and writes one too. The scheduler `poll`s the pipe beside the
    standard input, with the earliest deadline, then empties it; who is
    ready it asks the processes, not the pipe.
  - **The library** (`processes.fx`): `process-output-event`,
    `process-exit-event`.
  - **Names elsewhere:** `lower.rs`, `debts.rs`, `eval-prims.fx`,
    `docs/fx26.md` (`pselect`, the table), `TODO.md` §132.
  - **Regenerated:** `standard.fx`, `native-direct-x64-layout.fx`
    (`process-news` is primitive 524, `process-exit` 525, after F5's).
- **Why not a library:** a task can wait only for what the scheduler can
  be woken by; nothing woke it for a process.
- **Machines covered:** one of each kind, `fixpt-cli/tests/io.rs`:
  `a_process_waited_for` (`process-wait.fx`: output, then the end, a
  deadline beside; `process-exit` alone) and
  `a_task_waits_for_a_process_while_another_runs` (`process-tasks.fx`),
  `news_of_any_process` (`process-news.fx`).
  Both checkers agree on both. A second's wait for a process costs 0.01 s
  of CPU: it sleeps. Also run: `fixpt-runtime`, `fixpt-tidy`, all of
  `fixpt-cli`, and `fixpt-fx26`'s `processes`, `checker`, `evaluator`,
  `compiler` and `layout`. Not Fixpt's whole suite.
- **Found, not ours:** `fixpt-fx26`'s `processes` tests fail on this
  128-core machine with "no native slots left" (`fixpt-native`,
  `NATIVE_SLOTS`), with or without F6: run with the default 128 test
  threads, their sessions together take more slots than there are. With
  `--test-threads=1` all 34 pass.
- **Not done:** a process's standard error apart from its output; an arm
  for its input being writable.
- **Kayak will need:** the two arms, and an event for each in its
  scheduler.

### F7. `length` counts without a vector (bug fix: speed)

- **Needed for:** s7st, which asks a list's length at every call it makes
  of a closure (`s7-apply`); and anything else counting lists.
- **What changed:** `length` in `prim.rs` (FX-26's `list-length`) made a
  `Vec` of the list's elements to take its length: a `malloc`, its
  growth and a `free` each time. It now counts with `Heap::list_len`, as
  `reverse` already did, which refuses a cyclic or improper list as the
  vector did.
- **Measured:** s7st's R7RS `lazy` test 8% faster (a `delay-force` step
  1.53 to 1.40 µs); Heist's whole suite 38.3 to 34.9 s.
- **Machines covered:** all, as it is the runtime's primitive;
  `fixpt-runtime`'s and `fixpt-tidy`'s tests, and Heist's suite.
- **Kayak will need:** nothing new.

### F8. Staged code made native, as a program's is; and checked against a sealed module (bug fix: speed)

- **Needed for:** s7st compiled, not interpreted: each top-level form of
  Scheme lowered to FX-26 and `stage`d (s7st/lower.fx). On the default
  machine (`fx-regs-rsjit-nativecc`) staged code ran as cellular words:
  a loop 23× slower than the same loop in the program (1.5 s against
  55 ms for 10⁷ steps), and calls between it and the program's native
  code went through the foreign convention, not in tail position, so a
  Scheme loop through s7st's runtime overflowed the stack.
- **What changed:**
  - `stage.rs`: the procedure a staged word makes is compiled natively by
    the session's native compiler, as the program's own procedures are,
    through `Runtime::stage_native` (new, `runtime.rs`), which
    `stage::settings` sets from the session (`session.rs`, where the
    convention is native and the compiler is Rust's). What the compiler
    declines stays cellular.
  - `fixpt-native/src/direct.rs`: a compile while native code runs (a
    `stage` is always one: `main` is native code), which `with_machine`
    refused (`native code called from code native code called`), now
    borrows the running machine (`RUNNING_MACHINE`,
    `with_machine_compiling`), for `compile_closure` only; and the
    machine's call-out table is made with room for 2¹⁶ entries, so that
    a compile's pushes never move it under the running code, which
    reads it by address (`Runner::table`). Unsafe, argued at the borrow:
    the run is suspended in a call-out and uses only its runner's copies
    of the machine's addresses until it returns; a compile changes
    neither those nor the table's place. A proper design is Fixpt's to
    make (`docs/requests/`).
  - `check-test-facts.fx` (`k-note-staged`, `k-rebind-opened`): the
    module type a `stage` is checked against, when the module is a
    variable's whose type seals it (`(the (moduleof (abs t type) …)
    …)`), had its abstract types named for the variable, `m..t`, which
    the checker of the standard environment alone cannot read (`` `m..t`
    is not a type ``); they are bound again under their own names.
- **Why not a library:** the code staged code compiles to, and how the
  type it is checked against prints, are Fixpt's.
- **Measured:** the 10⁷-step loop staged: 1.5 s to 64 ms (the program's
  own: 55 ms); a tail call between staged and program code: a stack
  overflow to constant space. With s7st lowered, sealed (a form staged in
  8 ms, not 49) and its forms staged a hundred at a time: Heist's suite
  32.6 s to about 12 s; R7RS's `lazy` 33 s to 5.4 s.
- **Machines covered:** the native-convention machines whose compiler is
  Rust's (the default, `fx-regs-rsjit-nativecc`, and
  `fx-cells-rsinterp-nativecc`); `fx-regs-fxjit-nativecc` (whose native
  compiler is FX-26's) keeps cellular staged code. The checker's change,
  every machine whose front end is FX-26's. Fixpt's suite, and Heist's.
- **Kayak will need:** staged code compiled as a program's code is, and
  callable from it in tail position.

### F9. The native code of cellular words kept for one heap only (bug fix)

Dropped on pulling a0f2bfa2: Fixpt's e5acbb77 fixes it its own way
("Upstream", above).

- **Needed for:** the editor's build. `bin/heist-compile editor` (one
  `fixpt compile-file` of every file) panicked at the 24th file, claude.fx,
  each time: `index out of bounds: the len is 42 but the index is 84`, in
  `Heap::weak_get`. Each file compiled alone was fine.
- **What changed:** `crates/fixpt-native/src/direct.rs`. `NATIVE_OF_WORD`,
  the thread-local cache of the native code `adapt` made for each cellular
  closure's word, holds weak references by number, and so is good only in
  the heap they were made in; `compile-file` makes a heap for each file,
  and the cache outlived them. It now records the serial of its heap
  (`Heap::serial`, which exists for this) and starts empty in another;
  the entries dropped are not released, their numbers being the old
  heap's.
- **Why not a library:** the cache is Fixpt's runtime.
- **Machines covered:** those whose native code `direct.rs` makes (the
  default, `fx-regs-rsjit-nativecc`).
- **Kayak will need:** nothing of this; a cache of a heap's objects kept
  outside it should be the heap's own, or say which heap it is of.
- **Fixpt's suite** with it: 1308 passed, 15 failed. The same 15 fail
  without it (checked 2026-11-26, f2b2dc42 on this machine): 11 of
  `remembered_set` (a minor collection scans past its card budget),
  `checker every_program_meant_to_run_checks` (`made-code/allocated.fx`'s
  `pack-code` has `(read @heap)` beyond its declared effect),
  `made_code a_bloblet_made_by_the_routine`, `jit_lines
  lldb_shows_the_frames_values` (lldb's `fixpt_debug_show` ambiguous) and
  `direct crossings_too_deep_for_the_rust_stack_overflow`. Not looked
  into further. Upstream's request: `docs/requests/fixpt-native-cache-across-heaps.md`.

### F10. A mapping's index is a flat array, so that a table from a heap dump can be written (bug fix)

**Dropped** at Fixpt b92fccc7 (2026-12-02), which mends the image's rule
instead (its `TODO.md` §329). Kept here for the record.

- **Needed for:** ratfink started from its heap dump, on Fixpt 4fbd1a81.
  `ratfink/reader.fx` keeps a global table by identity; the first
  `mapping-set!` after `fixpt resume` was a segmentation fault (6 of
  Heist's 416 tests, signal 11; from source all passed).
- **What changed:** `crates/fixpt-runtime/src/eqtable.rs`, `make_index`
  and the index's four accessors. The index was a bytevector
  (`heap.alloc(ObjType::Bytevector, …)`, read and written by
  `raw_word`); an image made static puts a bytevector in the half that
  `resume` maps read-only (`image_split_static`: a kind no reference is
  written in is immutable). It is now a flat array of `FLAT_U64`
  (`make_flat_array`, `flat_bits`, `set_flat_bits`), a settable kind
  whose suffix is not traced; its words are laid out as before. Made
  again on Fixpt bd090a49, whose index slots are a word each: the same
  change, to `make_index`, `slots`, `slot`, `set_slot` and `reindex`'s
  clearing.
- **Why not a library:** the table is Fixpt's runtime.
- **Machines covered:** all; the runtime is one.
- **Cost:** Heist's table benchmark
  (`docs/requests/fixpt-style-costs/4-structured-keys/hashcons-eqtable-big.fx`),
  five runs each: 0.52 s without, 0.53 to 0.55 s with (each access now
  reads the array's element size first).
- **Kayak will need:** nothing of this.
- **Fixpt's suite** with it: 1371 passed, 41 skipped.
- **Upstream:** `docs/requests/fixpt-mapping-in-dump.md`, with a second
  fault of the same tables that is not patched (a key set before a dump
  is not found after the resume).

Each entry takes this form:

### Fn. Title (library | primitive | language)

- **Needed for:** the editor feature, and the `fx26-for-yank.md` requirement.
- **What changed:** files, forms, primitives, types.
- **Why not a library:**
- **Machines covered:** which of Fixpt's machines and checkers have it.
- **Kayak will need:**
