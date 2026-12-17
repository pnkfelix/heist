# Heist: what is to be done

Each item says where its design is. When one is done, it goes, and the
commit that did it says so.

## The CFA (`cfa/`, `docs/cfa.md`)

1. **Types and regions: what is left.** Done: a `plambda`'s binders and a
   module file's flow from each `proj` (cfa/fx26.fx), and a call's note
   says its callees' declared effects with their binders said by what
   reaches them. Left:
   - Instantiations the checker infers (no `proj`) are not seen.
   - Effect abbreviations (`cmd-eff`) are said by name, not expanded.
   - A binder's values are those of the empty contour.
2. **Yank's lessons, not yet taken** (`docs/cfa.md`, "Next"). Measured
   first (2026-10-28), so as to take only those that pay:
   - **Warm continuation after an edit: not needed yet.** The server
     analyses the editor's world (20 files, 8,800 notes) in 0.31 s, cold,
     after each edit. Joining strings pairwise and escaping by characters
     took it from 1.7 s, and 4.4 s after an edit.
   - **Precision.**
     - FX-26 is precise already: 83 of 8,800 notes hold unknown, and depth
       1 changes no note (notes merge contours).
     - Scheme is less so. On s7st's `prelude.scm`, 90 of 453 notes hold
       unknown, down from 160:
       - `apply` calls with its list's elements;
       - rest parameters are lists;
       - built-ins that call what they are given say how (`m-calls`):
         `call/cc`, `dynamic-wind`, `call-with-values`,
         `with-exception-handler`, the prelude's `filter`, `fold`,
         `member` and `assoc` with a procedure, hash tables' walkers, and
         ports' `call-with-…`;
       - records' procedures are lambdas over a record site.
       - narrowing by tests (2026-10-28), as yank's first steps: a
         branch knows what a builtin predicate (`pair?`, `procedure?`, …;
         `integer?` only in the then-branch), a record's predicate, a
         truth test (`#t` and `#f` are kinds of their own), or `not` of
         one said of a local variable no `set!` assigns. Notes holding
         several values 129 to 114.
       - the rest of yank's narrowing: after an `if` one of whose
         branches cannot return (`error`, `raise`, `exit`), the forms
         after it; comparisons with constants (`eq?`, `eqv?`, `equal?`,
         `memq`, `memv`, `member`; `case`), quoted symbols kinds of their
         own (`'add`, widened to `symbol` past 8 in a cell); fields
         nothing stores to (`(car x)`, a record's field: accessors and
         modifiers are fields read and written); the program's own
         one-parameter predicates, read as formulas; `and` and `or`; a
         `let`'s variable bound to another (`case`'s key) narrowing it too.
         Notes holding several values 114 to 111.
       What is left is mostly the prelude's own library procedures, whose
       callers are outside it. A set holding unknown dropping its data
       (yank's collapse) is there, but off (`bin/cfa --collapse`): it only
       dropped sites here (kinds cost nothing and say what is known), and
       even so made 27 more notes hold unknown on the editor, for no time
       saved -- yank needed it where worlds did not finish. Next:
       `make-parameter` and promises (the prelude makes them as closures
       over pairs). Beyond yank's narrowing still: correlated values
       (`(cdr x)` a list because `(pair? x)`), and `or` narrowing its
       `then` (to the union of its tests). FX-26 narrows by `tagcase` and
       `typecase` already.
   - Notes by contour (what a call or variable is in each context), not
     merged, before small procedures per call site can show anything.
3. **Scheme worlds of libraries** (2026-10-28, done in part). A Scheme
   file's world is it and the libraries it imports, all the way down,
   found where s7st finds them, in `-L` directories, under the
   directories of the files' own libraries, and in their own directory.
   On yank's `cfa.sld` (1906 lambdas with its libraries), it settles in
   1.5-2.6 s. Notes holding unknown went from 2828 of 5065 (alone) to
   1093 of 4357, after modelling:
   - R6RS and SRFI 69 hash tables as sites;
   - the `c[ad]+r` family as fields;
   - vectors and lists converted, element to element;
   - `make-parameter` and `parameterize` as a cell;
   - `call/cc`'s continuation as a lambda storing into the call's result;
   - R6RS fixnums and Larceny's sizes as first order;
   - built-ins `s7-builtin-result` did not know, by what they give.
   `bin/cfa --progress` says where unknown came from: escapes by
   primitive, names defined nowhere, and the first cells to hold
   unknown. Left:
   - the next seeds (`census` walks Larceny's heap: rightly unknown;
     `lambda->core`'s records);
   - libraries share one namespace, so names the libraries keep to
     themselves can collide.
   - Lists a site a position (yank's spine, 32; 2026-10-28): `list`, rest
     arguments, and `map`'s results (a list of each call's own, built
     position by position); `apply` gives a list's elements by position.
     The prelude's notes holding unknown 75 to 41; yank's cfa.sld 1093 to
     1081, but 2.6 s to 8.2 s (a spine of 8: the same notes, 7.0 s --
     the cost is `map`'s results flowing, not the sites). Not yet: a
     function's results apart by position (they are per task: at depth
     0, `map`'s positions hold the same).
   - Small procedures' call sites as contexts, and sites split by
     contour (2026-10-28, yank's): a named, non-recursive procedure of
     at most 40 nodes is called in a contour of its call site even at
     depth 0, and a lambda made in one runs where it was made; a site in
     a recursive procedure is split by the contour allocating it, at most
     8 a site. Yank's cfa.sld: notes holding unknown 1081 to 1052, but
     8.2 s to 19.7 s (yank measured +15%: here 1877 contours, the
     closures made in small procedures copied for each); splitting every
     site, not only recursive procedures', was 48 s for the same notes.
     To measure: what of the cost is the closures made in small ones.
   - What each context sees (2026-10-28): notes stay the union, and
     `bin/cfa --contexts`, the server's `contexts` query and the
     editor's C-c d say, at a variable or call whose contexts see
     different things, each: `in line 7: inc ; in line 8: dbl`.
4. **Worlds across languages.** s7st's builtins are FX-26 code
   (`s7st/prims.fx`): a Scheme world could link to them, rather than take
   them as primitives.

## combo (`combo/`, `docs/combo.md`)

lockpick, ported to FX-26 (2026-10-28): the same searches, and on 800 fuzz
scripts byte for byte lockpick's answers. Left:
- **Speed:** 1.0x lockpick on QF_LRA, 1.2x on QF_LIA, 1.5x on QF_BV; it
  starts in 0.29 s against lockpick's 0.05 s. The blaster's string keys,
  the term store's operator strings, Fixpt's calls of small procedures.
- lockpick's unit tests (`test/*-test.scm`) as tests of the library.
- An editor client of `--serve`, if one is wanted.
- **Enumerating many answers is three times ratso's** (found through
  alibi, 2026-11-28: all 724 answers of 10 queens, 0.87 s against
  0.26 s; `docs/alibi.md`, "Measured", "Solving"). Each answer adds a
  clause over every atom that is not a fact (some 100 literals), and the
  profile is combo's propagation over those: `propagate!` 36% and
  `unfalse-pos` 11% of the run. ratso (on batsat) carries the same
  clauses faster. To look at: how a long clause's watches are moved
  (`unfalse-pos`), and whether alibi could say less (a clause over the
  atoms chosen, not over all).

## alibi (`alibi/`, `docs/alibi.md`)

ratso, ported to FX-26 (2026-11-28), its programs written as
s-expressions: on ratso's 100 programs and sixteen more, ratso's answers. Left (the note's "Not yet" has each):
- **The grounder:** rules' bodies and heads are code (aggregates,
  conditional literals and choices too). Left: an aggregate's made-up atoms and
  elements found without writing their names; rounds from what is new
  for rules with aggregates.
- A condition in a disjunction's head, external functions (`@`-terms),
  all optimal answers: clingo has them; ratso has none of the three
  either (`docs/alibi-gaps/`: sixty constructs tried in both).
- As a library (`control.fx`, ratso's `Control`): parts made ground
  together in one call.
- **The modules' state in a region given them** (`module-parameters ((r
  region))`, alibi's five files and combo's `sat.fx`): then a solve can
  be the body of `attempt-within` (a search stopped when its time is
  up), a branch of `race` (two solvers, the first to answer) or of
  `par`. Today the checker refuses it, rightly: the state is a global
  region's (the note's "As a library").
- The tree as a sum for each sort (term, literal, statement), and its
  traversals as `allof` procedures (the note's "What of FX-26 it uses").

## casing (`casing/`, `docs/casing.md`)

- **Traces of any length** (`(steps all)`, Alloy's `1.. steps`), for
  models whose facts are a first state's and a step's: planned in
  `docs/casing-exhaustive.md` (2026-12-03), four phases, none begun.

## kit's decision diagrams (`kit/bdd.fx`, `docs/bdd.md`)

Begun 2026-12-03: BDDs with complement edges, quantifiers, a relation's
image, exact counting; measured on the N queens. Left:
- a first user: casing's reachable states as a fixed point
  (`docs/casing-exhaustive.md`), and `cache-share` measured again on it
  (it is tuned on a benchmark that makes little use of the cache);
- zero-suppressed diagrams; collecting nodes; reordering; a renaming
  more general than `bdd-shift`; walking the satisfying assignments;
- the 1.3 to 1.45 times between the library and the kernel written
  straight, not found (an arena for the arrays: tried, no gain);
- `stage` for evaluating a finished diagram: 1.4 times so far, not shown
  to be more than placement (`docs/bdd/evaluate.fx`);
- its nodes in flat arrays of `i32` (`make-flatarray`, Fixpt c25e269b:
  raw, and as fast as an array of ints: `docs/fx26-surprises.md`, entry
  51).

## The editor (`editor/`)

- **A trace of a session, to replay it** (`--record`, `--replay`): a
  plan, `docs/editor-trace.md`; none of its phases begun.
- **`*shell*` on a pseudo-terminal** (low priority). Its programs run on
  pipes (Fixpt's `process-start`), so none sees a terminal. No primitive
  is needed: a helper between the pipes and a pty, as `script -q -c
  '/bin/sh -i' /dev/null` shows (tried 2026-12-16). A tool of our own
  beside `tools/heist-image` would also drop the pty's echo of what is
  typed and its CRs, set the size, and say when echo goes off (a
  password asked for), which a trace could then leave out.

## FX-26's features, across the programs

`docs/survey-fx26-features.md` (2026-11-30): candidates for each program
but alibi, counted and most tried in small files; none done. Its first
section says what recurs. The ones that are small and were run:
- the editor: a time limit on a turn, and C-g inside one (`core.fx:222`);
- kit: `define-updater` to take keyword labels (`kit/records.fx:33`), then
  vault's and the console's positional rebuilders;
- casing: a model's fault as an abort to a prompt around each command;
  its solver's deadline, which is never set;
- combo: operators as a datatype; tables by value for the blaster's text
  keys and the term store;
- the CFA: tables by value in place of packed integer keys;
- `kit/tables.fx` (2026-12-02): `htable`, a table with its hash and
  equality given, as fast as one written out (`docs/kit.md`). ratfink's
  tables of terms use it. Not yet: casing's `circuit.fx` table (its
  arrays are the nodes' own, so the keys would be kept twice: measure),
  combo's and the CFA's hot `make-table`s (Fixpt's `fx26:table.fx`,
  three or more times slower on the benchmark, measured once on a busy
  machine); and it has no delete.

## Fixpt

- `docs/requests/fixpt-load-time.md`: of three costs of loading, two are
  done in Fixpt 21f4b60e; left, a source file read whole for its first
  form (`takes_modules_at`).
- Tables are `mapping` since Fixpt 4fbd1a81, which answered
  `docs/requests/fixpt-tables.md`. Now open to Heist and not begun: the
  editor's command table looked up in a turn, the CFA's numbers as
  generative keys, walks in place of s7st's own lists of keys
  (`docs/survey-fx26-features.md` has each).
- `docs/requests/fixpt-style-costs.md` (2026-11-30), answered by Fixpt
  3d3fb596, 2d2d34d5 and 5926600e: a module file's small procedures are inlined,
  `equal?` of a quoted symbol is `eq?`; a procedural
  macro at start costs 4 ms from `.fasl`s (19 before; 115 from source);
  the table keyed by a list of ints (1.6 times) is open there. Its
  quoted-symbol section was Heist's mistake. Now open to Heist and not begun: combo's operators as symbols (`'bvadd`, 95
  `string=?` tests); the macros kept only to avoid a call (kit's and
  combo's, `docs/macros.md`) written as procedures again; alibi's
  staged loops and combo against lockpick timed again. (Done
  2026-12-02: kit's `match` is Fixpt's as it came; `define-updater`
  was asked of every program by `tools/macros/updaters.py`, and none
  saves its 200 characters.)
- `docs/requests/fixpt-staged-code-speed.md` (2026-11-29): perhaps to be
  sent to the Fixpt team. The same code compiled by `stage` runs up to
  40% slower in some copies than in others, by where it is placed; the
  request has a benchmark that shows it every time, and no cause. **Low
  priority:** an artifact of placement, not of anything a program does,
  and Heist may well have moved to Kayak before anything is tried. Until
  then it is a rule for measuring (CLAUDE.md, "Reporting results").
