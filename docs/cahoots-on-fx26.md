# Porting cahoots to FX-26

Heist's first application is a port of cahoots, the actor-based
rewrite of yank, to FX-26 on Fixpt. This note says how cahoots' parts
map onto what FX-26 offers, what has to be added to Fixpt, and what
gets built first. It updates `fx26-for-yank.md`, which read yank's
`main` (a single command loop) rather than cahoots.

Sources read:
- cahoots at c337e2a (`~/Dev/Emacs/cahoots`): `DESIGN.md`, `ACTORS.md`,
  `src/yank/actor/core.sld`, `main.sld`, `src/yank/engine.sld`;
- `fixpt/` at 86eff712 (Fixpt 1e4d4ed6): `docs/fx26.md`,
  `crates/fixpt-fx26/src/standard.rs`, `TODO.md`.

## What cahoots is

- Actors in one heap, on one OS thread. Each has a mailbox, a state and
  a behavior `(behavior state message) → state`. They are spawned as a
  tree.
- A **turn** handles one message, and it is a transaction:
  - Sends, spawns and outside effects (`after-turn!`) are queued, and
    committed only when the turn ends well.
  - A turn that raises leaves the actor's state as it was. States are
    values; a buffer's text is a persistent rope.
- **Code is the currency.** Commands are procedures sent to a buffer
  and run on its state in its turn. A view's layers are procedures of a
  snapshot.
- An **activity** is a message plus all the turns that follow from it.
  A command is an activity. The frame starts the next command when the
  last one is done, and C-g gives up the one that is running.
- **Scheduling classes:**
  - interactive: the frame, buffers, the kill ring;
  - display: views, run only when nothing interactive waits;
  - idle: analyses, in 2 ms slices.
- Turns run in **engines** that pause after 20 ms, so a long turn holds
  up only its own actor.
- **Analyses** (syntax, names, flow, the index) are parties outside the
  text. They read snapshots by revision, and send back functions,
  advice and anchored annotations, never edits.

## Where the actors live

FX-26's processes copy every message deeply, except procedures, I-cells
and addresses (`fixpt/docs/fx26.md:1497`). A process may also hold only
transmissible data: nothing writable.

**So the interactive core is one FX-26 process with its own actor
scheduler,** a library ported from `core.sld`. Its actors share the
heap, so:
- a snapshot sent to a view is a pointer, not a copy of the rope;
- a message may be any closure, including one over mutable state.

That is cahoots as it is. The frame, buffers, views, the kill ring and
the buffer list all live there.

**Parties outside the text are FX-26 processes.** Syntax, names, flow
and the index:
- read an immutable snapshot (a rope is products and sums, so it is
  transmissible);
- run preempted by Fixpt's fuel slices, which takes the place of the
  idle class's 2 ms engines;
- send back closures, which are shared rather than copied, provided
  they are pure over transmissible data. That is what DESIGN.md's
  "functions, not results" asks for anyway.

A snapshot copied to an analysis costs O(text) each time it is sent.
The idle class already keeps only the latest snapshot of a burst, so
this is paid once per pause in typing, not once per key. If it shows up
in measurements, the fix belongs in Fixpt: sharing frozen data across
processes instead of copying it.

## Typing the actor core

Cahoots' messages are any Scheme value. In FX-26:
- **Every message is code.** An actor of state `S` is an `(actor S)`,
  and its messages are `(subr e (S) S)`.
  - This is already cahoots' convention for most messages.
  - Data messages such as `(key k)` or `(resize r c)` become closures
    built by the sender, or the frame's state gets a sum type of its
    own.
- **Transactions come from purity where possible.** A turn's sends and
  spawns are recorded and committed at its end, as in `core.sld`.
  Because states are values, a turn that fails rolls back by keeping the
  old state.
- **Heterogeneous actors** are a `poly` over the state type, held behind
  an existential (an `(actor S)` closed over by a send procedure) where
  a table needs them all.

## What FX-26 lacks, for this design

Revised from `fx26-for-yank.md` (R-numbers as there).

| Need | cahoots uses | Fixpt today | What to do |
|---|---|---|---|
| A failing turn leaves the editor running (R2) | `with-exception-handler` around each behavior | `error` and traps (car of nil, index) end the run; only `spawn-monitored` sees them | **First Fixpt change.** A fault caught in a dynamic extent, as R2 asks. Without it, one bad command kills the editor. |
| Pausing a long turn (R3, engines) | Larceny timer interrupt + `call/cc` | Fuel preempts between processes only; nothing to pause within one | **Defer.** Interactive turns are short. Long work goes to processes. Revisit if a command needs it. |
| C-g during a command (R3) | Between batches of turns, not inside one long turn | No program-visible interrupt; raw mode gives ^C as a byte | Same limit as cahoots: C-g is read between turns. Nothing is needed for now. |
| Cleanups (R1) | `dynamic-wind` for terminal mode; `at-stop!` | `fixpt` restores the terminal at exit even after a failure | Not needed for the slice. `at-stop!` is the scheduler's own. |
| Building a frame (R5) | String ports, one `write(2)` | Immutable strings; variadic `string-append`; `write-out` of a string | Build rows as strings and join them. Measure before asking for a builder. |
| Subprocesses (M-!, compile, shell, inferior) | `(yank process)`, FFI pipes | Absent (`fixpt/TODO.md` §84) | A Fixpt change when the port reaches them: spawn with pipes, read through `pselect`. |
| Files: exists?, stat, cwd, getenv (R7) | `(yank files)` | Absent (§84); `write-file` replaces atomically | A Fixpt change when visiting files needs them. |
| Tables: delete, iterate (R6) | R6RS hash tables | `table.fx` has neither; `eqtable` has delete | Library work in `table.fx`, or an association structure of our own at first. |
| Evaluating user code: `M-:`, init file (R4) | Larceny `eval` | `stage` and sessions (2026-10-31) | `M-:` done (`editor/eval.fx`, 2026-11-01); the init file next. |

## The first slice

The smallest thing that is still cahoots' shape, end to end:

1. **The actor core**, ported from `core.sld`: spawn, send, turns as
   transactions, activities, the three scheduling classes, timers, and
   the turn log. Turns run to completion; there are no engines.
2. **A rope** (`rope.sld`, an AVL tree of strings) as a datatype, with
   revisions.
3. **A buffer actor and a view actor:** insert, delete, point; a
   snapshot to the view; the view lays out lines.
4. **A frame actor:** keys bound to commands, the echo area, drawing
   the screen as one `write-out`.
5. **`main`:** raw terminal, then a loop that reads keys with
   `stdin-ready?`/`read-byte`, sends them to the frame, runs turns, and
   polls the terminal size.
6. **Commands:** self-insert, DEL, C-f/b/n/p/a/e, RET, C-x C-c.
   C-x C-f/C-x C-s for one file.

The first Fixpt change, R2, should land before or during step 1, so
that the actor core catches failing turns from the start.

## Status (2026-10-25, later)

`bin/heist-edit [FILE]` runs the editor on Heist's own build of Fixpt.
It is one program in seven files, run in one session: `base.fx`,
`buffer.fx`, `syntax.fx`, `index.fx`, `view.fx`, `frame.fx` and
`main.fx`, over the modules `core.fx`, `rope.fx`, `keys.fx` and
`screen.fx`.

**What it does:**
- Windows (C-x 2, o, 1, 0), each its own view.
- The minibuffer, used by C-x C-f, C-x b and M-x (any command by name),
  and *Buffer List*.
- Mark and region, the kill ring (C-w, M-w, C-k, C-y), and undo (C-/,
  C-x u).
- Incremental search (C-s, C-r).
- Tabs laid out as columns.
- For `.fx` files:
  - faces from Fixpt's own reader;
  - the read problem in the mode line;
  - M-. and M-, over the buffers, and over an index of the `.fx` files
    in the directories of the files visited.
- A command that fails (C-c ! does on purpose) is reported in the echo
  area and changes nothing.

**Actors:**
- Interactive: the frame, and each buffer.
- Display: each view, and the painter, which writes the screen once per
  burst.
- Idle: each `.fx` buffer's syntax actor, and the index.

**Fixpt's reader, used as it was meant** (`fx26:eager-reader.fx`, after
Shivers's "Eager parsing and user interaction with call/cc"):
- It suspends for input with a composable continuation, and never mutates
  what it has read. So each state is a value, and a checkpoint that can be
  resumed, more than once.
- The syntax actor keeps a state at every line start. After an edit it
  resumes from the last one before the first change, so only the text
  after it is read again.
- On a 1,000-line file, an edit at 90% is read again in under 1 ms, where
  reading the whole text takes 8 to 11 ms. Reading the whole text, which an
  edit near the start still costs, is about 150 ns a character.
- Its own context (`eager-context`: the open constructs, each with its
  start) gives where an unclosed form begins.
- The reader keeps state in its regions and leaves by escapes, so it runs
  in a command after a turn, not in a turn.

**Measured (`fast`):**
- A burst of keys costs 8 µs a key: laid out and drawn once.
- A key alone costs 0.4 ms, laid out and drawn. Cahoots measured 1.5 ms on
  Larceny.
- Both stay the same in a 2.6 MB file (53,000 lines).

**xref, and what it is not.** M-. finds a top-level definition by name;
it needs no flow analysis, and cahoots' M-. used none either (`index.sld`
and `scope.sld`). What is wrong today:
- A local binding that shadows a global still sends M-. to the global.
- Of two files that define a name, the first found wins.
- `import` and `with` are not followed.

Each of these is a matter of names, not flow. Fixpt's checker resolves
every name as it checks, but keeps no record of it, and has no API for it.
So the editor needs a resolver of its own: `docs/fx26-analysis.md`. What *does* need flow analysis, typed or not, is
the questions about values: the closures that reach a call through a
variable or a field, and where a value goes. That is R10 of
`fx26-for-yank.md`, a flow analysis on the checker's output, built once
for both the editor and the compiler.

**Tests:**
- `editor/tests/run.sh`: the modules, and the syntax analysis, incremental
  reads included, compared with whole reads.
- `editor/tests/ui.sh`: scenarios driven through a pseudo-terminal by
  `drive.py`, whose screens must match those recorded. `drive.py --faces`
  shows the faces as letters.
- `editor/tests/bench-typing.fx`: the timings above.

**Next:**
- Scope-aware M-., then the checker's names and types (type at point needs
  types kept by span, which Fixpt does not keep yet: its TODO §25).
- Horizontal scrolling of long lines.
- Activities and C-g between turns.
- Reading only the form an edit is in, as cahoots does, so that an edit
  near the start of a large file is cheap too.

## Status (2026-10-25)

The first slice runs: `fixpt/target/release/fixpt run editor/main.fx -- FILE`.
It has one buffer, one view and a frame, all actors. It has movement,
insertion, deletion, C-x C-s and C-x C-c. `C-c !` is a command that
fails on purpose: the echo area says why, and the buffer is left as it
was.

| File | From cahoots | What it is |
|---|---|---|
| `editor/core.fx` | `(yank actor core)` | Actors, turns under `attempt`, and commands run after a turn. No scheduling classes, activities or timers yet. |
| `editor/rope.fx` | `(yank actor rope)` | The persistent rope, as a `define-datatype`. |
| `editor/keys.fx` | `(yank keys)` | Keys as `(oneof char symbol)`, `kbd`, and decoding from a byte source. |
| `editor/screen.fx` | `(yank screen)` | Immutable rows with face spans; `screen-update` redraws the rows that changed. |
| `editor/main.fx` | `(yank actor main)`, a little of buffer, view, frame and commands | The slice. |

`editor/tests/run.sh` runs the modules' tests. The slice itself was
tried under `script(1)` with keys piped in.

**How a turn is typed.** A message to an actor of state `S` is a
`(subr turn-eff (S) (reply S))`. `turn-eff` is cancellable: it may
read, allocate and loop. A reply is the next state, plus commands
(thunks of `cmd-eff`) that the scheduler runs after the turn. The
checker accepts `attempt` around a polymorphic `run-one`, so rollback
is a property of the types, not a convention as it was in cahoots.

**What writing FX-26 at this scale taught:**
- A `cons` in one arm of an `if` gets a region of its own. Where the
  other arm is an acyclic list, the `cons` needs `(the (listof T
  acyclic) …)`, or a helper of that result type (`push` in
  `screen.fx`).
- `typecase` arms bind a name, `(char c …)`, and it must end with
  `else`.
- A type imported from a module file has no shape known at run time, so
  it can't be a member of a union outside that module. `screen.fx` uses
  `no-screen` instead of `(oneof false screen)`.
- `spawn` and `send` are FX-26's process forms, so the core's are
  named `spawn-actor` and `tell`.
- A definition sees only those before it. The actors are wired up after
  they are spawned (`subscribe`), and a buffer's subscribers are closures,
  so its type never names the view's.
- Types from a parameterized module are printed fully expanded, so one
  message about an actor is pages long. Naming them in messages would
  help.
- `fixpt check editor/main.fx` reports that "the checkers disagree" on
  `draw`. They agree on the type: one prints `cmd` by its name and the
  other expands it.

**Measured:** an empty program starts in 0.15 s, and checking and
compiling the actor core adds 0.05 s. An `attempt` costs about 1.7 µs.

**Next:**
- Scheduling classes, so that a burst of keys is drawn once.
- Activities, so that commands follow one another, and C-g.
- Windows and the minibuffer, then C-x C-f.
- Tabs laid out as columns (`(yank actor columns)`).
- Then the parties outside: a syntax actor that reads FX-26 with
  Fixpt's own reader, as a process sent snapshots.

## Dogfooding (2026-10-26)

The editor was used, through `editor/tests/drive.py`, to edit its own
source.

**What worked:**
- **Saving.** A file containing `λ` opened and saved unchanged is the
  same bytes.
- **Editing itself.** With paredit on, it added a key binding to its own
  `frame.fx`, and the editor run from that copy has the binding.

**What was missing or wrong, each fixed:**
- **M-DEL was unbound:** the keys typed into the middle of a word. Now
  bound, with M-d, C-o, M-g g, C-x C-w and C-x k.
- **M-g was not a prefix:** M-g g's keys went in as text. A file was then
  written with them, and that showed the next problem.
- **C-x C-w took a relative name against the editor's working
  directory** (`editor/`, where `bin/heist-edit` runs it), not the
  buffer's. It wrote into the repository; the stray file was removed.
  C-x C-f and C-x C-w now resolve names against the buffer's directory.
- **C-/ after a word undid one character.** A run of typing (up to 20) is
  now one undo, as in Emacs.
- **C-x C-c quit with unsaved files.** Now it asks.
- **TAB inserted a tab, and RET did not indent.** FX-26 buffers are now
  indented as Lisp. The rules were found from the editor's own 5,576
  lines: 243 differed at first, and the last 76 were edits of mine never
  re-indented. The sources were then re-indented by the editor's
  indenter (whitespace only).
- **Keys typed during C-x C-f went to the old buffer.** Activities now
  finish one key before the next (`tests/ui/type-ahead`).

## Several files, and programs beside the editor (2026-10-26, later)

The editor can now run programs, which needed Fixpt's F4
(`FIXPT-CHANGES.md`): `(io process)` and six `process-*` primitives.
`editor/process.fx` and `editor/files.fx` are new.

**Programs** (`process.fx`):
- **M-x compile, C-c c:** a shell command, its output in *compilation*.
- **M-x grep:** a grep, its output in *grep*.
- **M-!:** a shell command, its output in *Shell Command Output*.
- **M-x shell:** a shell in *shell*. RET sends the line, and C-c C-c
  interrupts what it runs.
- **Places in output:** C-x \` (and M-g n, M-g p) visits the next place
  the output names, as `FILE:LINE[:COLUMN]`. RET in the output visits
  the place on its line.
- **Running again:** g, or M-x recompile, runs the command again where it
  ran before. Its header says what and where.
- **Directories:** names are relative to the directory the header gives,
  or to the last `Entering directory 'D'` line not yet left, as make
  prints them. `tests/run.sh` now prints those lines around a failing
  test's output.
- **How output arrives:** it is polled, not waited for. The main loop
  asks each running process for its output every 50 ms, and tells its
  buffer what came. Fixpt has no `pselect` arm for a process yet; F4
  says what one would take.

**Several files** (`frame.fx`, `files.fx`):
- **TAB completes** in the minibuffer: file names (C-x C-f, C-x C-w),
  buffer names (C-x b) and command names (M-x). Several candidates show
  as `{a | b}`, as icomplete shows them. The line scrolls so that point
  stays in view.
- **Directories:** C-x C-f on a directory makes a listing. RET visits the
  file or directory on a line, and g lists it again.
- **The buffer list:** RET in *Buffer List* shows the buffer on its line.
- **C-x s** asks about each changed file (y, n, !, q).
- **M-x revert-buffer** reads the file again, keeping the old text for
  undo.
- **Keys by kind:** buffer keys can be bound by the kind of buffer, not
  only by its name. A listing is `<listing>` (`buffer-kind`).

**Dogfooding.** These sessions ran on a copy of the repository, through
`drive.py`. Its new `=` argument prints the screen part way through.
- **The test loop, inside the editor:**
  - I planted a typo in `tests/rope-test.fx`, then ran `tests/run.sh`
    with M-x compile.
  - C-x \` went to `rope-test.fx` line 16, column 38. The output's
    `Entering directory` line said where.
  - I fixed the typo there and saved, then ran M-x recompile, and the
    suite passed.
- **Across files:** M-x grep for a name over `*.fx`, then C-x \` through
  each match, in two files. C-x C-b, RET on a line. C-x b, `fi` TAB,
  completing to `files.fx`.

**What was missing or wrong, each fixed:**
- **C-c c from a file in `tests/` ran there,** and `tests/run.sh` was not
  found. Emacs does the same; its answer, also ours now, is `recompile`,
  which runs in the original directory.
- **The place in the command line.** The command echoed in the header
  (`echo b.txt:2:3…`) was taken as the first place. Places are now
  looked for after the header.
- **`sh -i` stopped at once.** With a process group of its own but the
  editor's terminal still its controlling one, it tried to take the
  terminal for job control and was stopped. Processes now start in a
  session of their own (F4).
- **A failed save said "Wrote".** `save-buffer` ignored `write-file`'s
  result and marked the buffer saved. This was older than today's work,
  and was found by reading it. Saving is now a message to the buffer, so
  it follows a C-x C-w's change of file. Its command reports
  `Could not write FILE: why`, and leaves the buffer modified.
- **Output marked its buffer modified,** so *grep* showed `**`. Output
  is no longer a change.
- **A five-digit size in *Buffer List*** pushed its file over: the
  column was a tab. It is spaces now.

**A mistake of mine, on the way.** A Python script that edited
`frame.fx` reopened the file for writing before reading it, which
emptied it. A UI test run was using the file at that moment. I restored
it from git and redid the edits. That run's results were thrown away,
and the screens it might have written were made again.

## Long lines wrapped, and Claude (2026-11-26)

**Wrapping** (view.fx). `M-x toggle-truncate-lines` makes the selected
buffer's long lines go on in the rows below, a `\` in the last column of
each row that goes on, as Emacs's continuation lines do. A line of `n`
columns takes `1 + n / (w - 1)` rows, `w` being the window's width, so a
line that exactly fills its rows leaves an empty one after it, where the
cursor at its end shows. The setting is the buffer's, by name
(`set-wrap!`, `wraps?`). The default is still to cut a line at the edge
and scroll the window sideways (the UI tests' screens are of that).
`*claude*` wraps (claude.fx). The view's top is still a line, never a
row inside one. When point's row falls outside the window, the top is
chosen so that point's row is about half the window down, counting
wrapped rows. Not yet:
- **Breaking between words** (Emacs's `visual-line-mode`).
- **A line taller than the window.** It shows from its start, and the
  cursor stays in the last row if point is further down.
- **Commands that count screen lines.** `C-v`, `M-v` and `C-n` count
  buffer lines, not rows.

**Claude** (claude.fx, json.fx, bin/heist-claude): `M-x claude`, a
conversation with Claude through Anthropic's API, which can look at the
editor and act in it through tools. See [claude-in-the-editor.md](claude-in-the-editor.md).

## A definition replaced while the editor runs (2026-11-26, later)

`C-M-x` in an FX-26 buffer (`M-x eval-defun-live`, eval.fx) takes the
top-level definition around point, reads it, and, if it is one of the
editor's live slots, stages it and puts it in the slot: the running
editor uses it from then on, no restart. The one slot so far is view.fx's
`lay-out`, which views now call through `live-lay-out`, a ref of type
`lay-out-type`. The new code is checked against `view-api` (the types and
procedures `lay-out` uses, by the same names) at that type. A
definition with more effect than a view's turn may have, or of another
type, is refused with the checker's reason, and the old `lay-out` stays.
Tested by `ui::eval-defun-live.fx`, which puts in a `lay-out` of its own.

Two things are workarounds. `view-api` restates each name's type by
hand, and eval.fx expands kit's `loop`, `iterate`, `when` and `unless`
itself, since staged code can load no file and use no macro. What Fixpt
would need to make these go is in
[requests/fixpt-live-modules.md](requests/fixpt-live-modules.md), with
repros. A call through a slot costs 1.3–1.9 ns more than a direct one.
Not yet:
- **More slots.** Each new one needs its names added to an API module.
- **Redefining a helper** (`segment-row`, say). It is no slot, so a new
  one is used only by a `lay-out` that defines it itself.
- **Saving.** A redefinition lasts until the editor ends. To keep it,
  save the file and rebuild.

## M-. on every kind of name (2026-11-26, later)

The user's aim: the editor as the place to read and explore FX-26, so
that `M-.` does something useful on whatever is under the cursor. A probe
of 25 names of each kind, on the editor's own files, found these failing,
each fixed:
- **Macros** (`loop`, `define-frame-command`). syntax.fx's definers now
  include `define-syntax`, and `import-with-syntax` brings in links as
  `import` does (resolve.fx's `import-links`).
- **`define-rec` items** (`command-named`). Each item's name is a
  definition.
- **A module's name** (`m-base`, `kit-macros`). A name bound to a module
  by `define` or by `module-parameters`, at the top level or in a `hide`,
  is a link to the file it is loaded from, `load-moduleof` included. Not
  looking inside `hide` was also why `M-.` on an imported name such as
  base.fx's `empty-rope` worked only once its file was open, or once the
  index, filled while the editor is idle, had reached it.
- **`m::x`.** With point on `x`, `x`'s definition in `m`'s file; with
  point on `m`, the file itself.
- **A file named in a string** (a `load-module`'s): the file is opened.
- **Built-in names.** These used to give only an echo-area note. Now a
  special form or type syntax opens Fixpt's grammar
  (`fixpt/docs/fx26-grammar.md`) at its production. A standard procedure
  opens fx26.md's table row for it, or else its entry in `standard.rs`,
  and its type is said. `M-,` comes back from these as from any
  definition.

Tests: `ui::find-definition-macro.fx`, `-rec.fx`, `-special.fx`, and
`ui::builtin-names.fx`, which now goes back with `M-,` after each lookup.
The cross-file cases were checked by hand on the editor's own files,
since the UI scenarios have one file. Not yet:
- **`(select m x)`**, as types write it.
- **Paths of three or more parts** (`a::b::c`).
- **A name defined by a macro other than frame.fx's and kit's.**
  syntax.fx knows which macros are definers by name.

## A buffer's kind is its file's (2026-11-26, later)

A buffer's kind (`"<fx26>"`, `"<scheme>"`, `"<listing>"` or `""`) decides
its syntax actor and the CFA's, its keys, eldoc, paredit and its
indentation. It used to be read off the buffer's name by its ending.
That failed for a second buffer of a name: `unique-name` makes a second
`core.fx` into `core.fx<2>`, which is no `.fx` name, so the cfa/ copy got
no colouring. A buffer's name is the buffer's identity here, as in Emacs,
`<2>` and all, so it is the wrong thing to tell a kind by.

Now a buffer has a `kind` field (buffer.fx), set from its file when it is
made (`new-buffer`, by base.fx's `file-kind`) and again when `C-x C-w`
gives it another file. Then, if the kind is a new one, its analyses are
attached. Every test of kind reads the field: `attach-syntax`,
`binding`/`binding-name` (which now take it), eldoc, `C-h b`, sexp.fx's
indentation, M-.'s Scheme fallback, Claude's `list_buffers`. Emacs
decides a major mode the same way, from the file and not the buffer's
name. So a buffer of no file is of no kind, whatever its name: `C-x b
x.fx` makes a plain buffer, as Emacs does. `*s7st*` is still Lisp for
indentation and eldoc by its name, which names that one buffer.
Tests: `ui::second-buffer-of-a-name.fx`, `ui::write-file-kind`
(`ui.sh` now takes a `#faces` line). Not yet:
- **Leaving a kind.** A buffer written from `.fx` to `.txt` keeps the
  syntax actor it has.
- **The settings kept by name.** `set-wrap!` and the mode-line notes
  (view.fx) are still keyed by the buffer's name, so a new buffer that
  takes a killed one's name gets its settings.

## Every module parameter qualified (2026-11-27)

Fixpt 23af3a07 marks a module parameter `#:qualified` (its names reached
as `m::name`, by `with` or `import`) or `#:unqualified` (included, as
all were). Every editor file's parameters are `#:qualified` now, so
where each name a file uses comes from is in its text: a module used
for a few calls is written `m-sexp::forward-sexp` at each; one used more
is named once, `(hide (import m-frame echo draw … (type frame)))`, after
the `module-parameters`. A parameter whose names a file uses none of is
there only for a later one's `load-moduleof` (main.fx has eight).

How it was done, for the other programs' turn: each module's names from
`fixpt check --module FILE` (its `moduleof`); a file's uses of them by
its code's symbols; then every imported name dropped that the file
compiles without (labels, tags and locals spelt like a name: `found`,
`state`, `running`). Macros needed no change: the files using another's
already `import-with-syntax` them, which takes a qualified parameter.
Not yet: combo, ratfink and casing are `#:unqualified`; M-. and the CFA
still resolve names by spelling, not by these imports.

**Each file's parameters cut to what it needs.** Qualified, a parameter
a file uses none of shows. Each file's list is now what it uses, plus
what typing those needs (each `load-moduleof`'s arguments, the cut lists
of the files below), and editor.fx gives each file that list; it still
makes every module, in the same order, so what one does as it is made
(its commands) is done as before. sexp.fx took `m-resolve` and
`m-syntax` and used neither; so view.fx, which uses only
`m-sexp::paren-match` of the three, now takes `base`, `buffer` and
`sexp` (6 before; `m-index` it never needed). frame.fx keeps its 7 (it
uses `syntax`, `index` and `view`), and so the files after it keep
nearly all theirs, each one fewer: process.fx and files.fx lose
`calls`, help.fx and every file after it `files`; index.fx loses
`sexp`.

**Then the hubs made to need less.** frame.fx took `syntax` and `index`
only for M-. and for attaching analyses to a buffer; index.fx took
`syntax` only to analyse the files it indexes. Now:

- M-.'s four definitions (`find-definition-at-point`, `visit-definition`,
  `module-file`, `land`) are xref.fx, after frame.fx, which registers
  `xref-find-definitions` by `define-command!`; M-, and what M-. shares
  with eldoc stay in frame.fx (six of its helpers now exported).
- A buffer's analyses are attached through buffer.fx's
  `attach-to-buffer`: attachers that syntax.fx (syntax actor, flow) and
  index.fx (a new buffer's directory) add as they are made; `new` false
  (C-x C-w to a new kind, Claude's `open_file`) indexes nothing, as
  before.
- The index analyses a file by buffer.fx's `analyze-text`, which
  syntax.fx sets to its `analyze`. (A `define*` used as a value as its
  module is made must say what globals it reads: `analyze`,
  `attach-flow` and `attach-syntax` now say `(read @globals)`.)
- `text-of-file` (index.fx) and `words` (calls.fx), general helpers, are
  in base.fx.

| file | before | after |
| --- | --- | --- |
| index.fx | 4 | 2 |
| frame.fx | 7 | 4 |
| calls.fx | 8 | 5 |
| process.fx | 8 | 5 |
| files.fx | 9 | 6 |
| help.fx | 10 | 6 |
| eldoc.fx | 11 | 8 |
| eval.fx | 11 | 7 |
| claude.fx | 12 | 8 |
| scheme.fx, cfa.fx, main.fx | 12, 13, 16 | 11, 13, 16 |

All the lists: 132 parameters, then 110 (xref.fx's 8 among them).

**The frame free of the view and of any language** (2026-11-27, later):

- A window holds a `view-handle` (buffer.fx): what resizes its view,
  what the buffer sends it (a subscriber), and what starts it. view.fx
  makes them, registered by `set-view-maker!`; frame.fx calls
  `make-window-view`. Its type says `spin`: a procedure kept that
  reads globals could reach itself through one.
- The wrap settings (`set-wrap!`, `wraps?`) are buffer.fx's: a buffer's,
  by name, as before; view.fx reads them, frame.fx's
  `toggle-truncate-lines` and claude.fx set them.
- Paren matching is a language's: buffer.fx's `matching-paren`, which
  sexp.fx sets to its `paren-match` (whose effect is now written,
  `spin`). view.fx calls it, and the live-layout API gives it as
  `paren-match`.
- The commands on s-expressions -- motion, paredit, and RET's and TAB's
  indentation (`newline`, `indent-for-tab-command`) -- and their keys
  are paredit.fx's, after frame.fx; frame.fx keeps the keymap that names
  them, `paredit-on` (moved from sexp.fx) and `paredit-mode`.
- xref.fx analyses a file it visits by `analyze-text`, not syntax.fx's
  `analyze`.

view.fx and frame.fx now take only `base` and `buffer`; xref.fx 4 (was
8), calls.fx 3. All the lists: 99, paredit.fx's 4 among them. What keeps
`sexp` in the lists after frame.fx is process.fx's own use of
`backward-sexp`.

**frame.fx made the frame and its tables** (2026-11-27, later):

- What each command does (`command-docs`, `define-doc!`, `doc-of`) is
  frame.fx's, beside the commands and keys it describes; help.fx reads
  it and adds the most to it. eldoc.fx, eval.fx and scheme.fx, which
  took help.fx only to add to it, no longer do.
- The commands on files and buffers are files.fx's, after its dired:
  find-file (with `visit-file`), switch-to-buffer, list-buffers,
  write-file, kill-buffer, goto-line, save-buffers-kill-terminal, 13
  definitions and 237 lines, registered by `define-command!` (four were
  in frame.fx's own table). Kept in frame.fx, since files before
  files.fx use them: the directory listing's text (`listing-text`,
  claude.fx's `list_directory`), `expand-file-name`, `split-showing`,
  `replace-text`, and the minibuffer and buffer-list procedures.
- In a module, an expression run as it is made (a `define-command!`)
  sees only what is defined before it: the moved definitions are before
  files.fx's first.

frame.fx: 1,562 lines at the start of this, 1,316 now. All the lists:
93 (eldoc.fx 7 to 5, eval.fx 7 to 5).

**The key tables and the command descriptions, each a file**
(2026-11-27, later): keymap.fx (104 lines, over `base`) holds the
default keymap, paredit's keys and `paredit-on`, the prefixes, the keys
files add (`define-key!`, `define-buffer-key!`) and `binding-name`;
docs.fx (26 lines, no parameters) holds what each command does
(`define-doc!`, `doc-of`). frame.fx dispatches a key by the name
keymap.fx finds, and uses none of docs.fx; help.fx reads both. frame.fx
is 1,222 lines. The cost: frame.fx takes keymap.fx, so every file that
takes frame.fx passes `m-keymap` to type it, binding keys or not, and
the files that describe commands take `m-docs`: all the lists, 93 to
114. trim.py (the cut) now adds what a file needs as well as dropping
what it does not, in `program`'s order.

## The editor in layers of bundles (2026-11-27, later)

Fixpt 0440cf2e lets a file import names from a module a parameter holds.
So the editor is made in three bundles, each a module file that makes a
layer's modules once: lower.fx (base, buffer, keymap, docs), mid.fx
(resolve, syntax, sexp, index, view, frame, over lower.fx) and upper.fx
(the eleven files of commands and analyses, over both). Inside a layer a
file keeps its chain of the layer's modules; a file above a layer takes
its bundle as one parameter and imports the members it uses, `(hide
(import m-lower m-base m-buffer))`, so its own `import` lines stay as
they were; a member's macros are imported by path, `(import-with-syntax
m-mid::m-frame (only define-frame-command))` (`import-with-syntax`
takes a name a `load-module` or a parameter bound, or a path, not an
imported name). editor.fx makes the three bundles and main.fx, which
takes three parameters (18 before); all the lists, 112 entries to 43.
The tests' prelude (editor/tests/run.sh) makes the bundles up to the
last file a test needs and names and includes each member, `(define
m-base m-lower::m-base) (include m-base)` (a top-level `include` takes a
bound name, not a path).

M-. on `m-frame::x` follows the module through the bundle: the file's own
link of `m-frame` is its import from `m-mid`, to mid.fx, whose link of
the same name, `(define m-frame ((load-module "frame.fx") …))`, goes on
to frame.fx; `module-file` (xref.fx) follows a name so for up to three
files, by a buffer's links or the index's (`index-links-of`). Test:
`ui::find-definition-bundle.fx`, whose files the scenario's `#file`
lines make (ui.sh). The lists are made by `bin/editor-module-lists`
from each file's uses, layers and all (`--check` to see whether they
are as it would make them).

**Literals coloured as literals** (2026-11-27): with a string's face, by
syntax.fx's `lexical-faces`, beside strings and comments: a keyword,
`#:name`; a `#` constant, `#u`, `#t`, `#f`, a character `#\a`, the
`#u8` of `#u8"…"`; quoted data, `'x` and `'(a (b "s"))` whole; a
quasiquote's template but for what it unquotes, `,q` and `,@(m s)` being
code. FX-26's `'` is always `quote`, a kernel form no program rebinds
(`define-syntax quote` is refused, and a local `quote` leaves `'b` a
symbol), so the text alone says what is data; R5RS's rebinding of
`quote` is a Scheme buffer's question, whose faces are s7st's. Numbers
are left plain, as Emacs leaves them. Tests: `ui::keyword-face.fx`,
`ui::literal-faces.fx`.

**A file's macros coloured as keywords** (2026-11-27): a head that names
a macro the file defines (`define-syntax`) or imports (an
`import-with-syntax`'s `(only …)`), at the top level or in a `hide` or
`module`, has a keyword's face, as `let` has: `let-fields`, `loop`,
`define-frame-command` (syntax.fx's `macro-names`). `define-syntax`,
`import-with-syntax` and `syntax-rules` are keywords too. Not yet: an
`import-with-syntax` of a whole module (no `(only …)`), whose macros are
another file's to say. Test: `ui::macro-faces.fx`.

**Binding sites coloured apart from uses** (2026-11-27): a name a scope
binds -- a `lambda`'s, `let`'s, `letrec`'s or `let*`'s, a `tagcase` or
`typecase` arm's, a `letregion`'s, and the macros resolve.fx knows
(`define-frame-command`, `frame-lambda`, `define-buffer-command`,
`define-buffer-msg`) -- has its own face, `variable-name` (yellow, as
Emacs's `font-lock-variable-name-face`), its uses none. resolve.fx
records each scope's binders as references to themselves (`introduced`),
sorted into the text's order; syntax.fx colours those; buffer.fx's
`uses-of` (M-?) counts them as no use. `binder` and `use`, bold and
underlined, stay M-?'s marks. Not yet: a macro resolve.fx does not know
(kit's `loop`, `let-fields`, a file's own), whose signature says its
binders (`x @ bvar`). Test: `ui::binder-faces.fx`.

**A macro's binders by its signature** (2026-11-27): a use of a macro
whose `define-syntax` gives a `(macro …)` signature is matched against
its pattern (resolve.fx's `match-parts`: `name @ kind` parts, bare kinds,
sub-patterns, `...`). Each `bvar` part is a binding site, coloured as a
kernel form's. Each `(bind A … in C)` fact puts A's binders in scope in C
and the parts within it, so M-? finds their uses. `label` parts are no
uses. The signatures come from the text itself and from the index. Each
annotation carries the text's own (`#:macros`) and the index keeps them
per file. The index now also reads the files a file loads wherever they
are, so kit/macros.fx is read for the editor's files (`clean-path`
makes `editor/../kit/m.fx` one name with `kit/m.fx`). A syntax actor
uses the signatures of the names its text imports (`imported-macro-sigs`).
When the index reads a file that defines macros, every syntax actor reads
its text again (`macros-learned`, `syntax-refresh`), so a buffer opened
before kit was read is coloured once it is. Not yet:

- a macro reached through a bundle's path (`import-with-syntax
  m-bundle::m-x`), whose module has no link: frame.fx's and buffer.fx's
  macros, which resolve.fx still knows by name;
- a `oneof` part, walked as an expression.

Tests: `ui::macro-binder-faces.fx` (the file's own), and
`ui::macro-binder-import.fx` (another file's, through the index).


**The editor's own files, and whether they are what runs** (2026-11-27).
The user's goal: the editor should know code that underlies itself from
code it only shows, and say whether the code shown is the code running.
It does not stop any edit. A buffer whose file the running editor is made
of says in its mode line, after the line number:

- `[heist]`: its text is what the editor is running;
- `[heist: differs]`: it is not. The text was edited, or a definition of
  the file was made the editor's from other text.

Any other file's buffer says nothing: text the editor only shows.

- **Which files:** `editor/editor.fx`, and every file a `load-module` or
  `load-moduleof` in one of them names, Fixpt's own (`fx26:`) aside: the
  editor's files and kit's (buffer.fx's own files). The loads are found by
  a search of the text, not by reading it.
- **What runs:** each own file's text is kept, as read when the first
  buffer of a file is made (about 35 files). A buffer is compared with
  it at each revision, by a subscriber that sets the mode line's note
  before the views lay out. Undoing an edit makes them equal again.
- **Back in sync by C-M-x:** when `eval-defun-live` stages a definition,
  its text takes the place of that definition in the text kept
  (`now-running!`). So after C-M-x in view.fx on an edited `lay-out`, the
  buffer says `[heist]` again, if nothing else in it was changed. A
  failed C-M-x changes nothing. C-M-x of a `lay-out` typed in some other
  file makes a buffer of view.fx say `differs`, as it then does.
- **Where the files are:** `$HEIST_DIR/editor/`. `bin/heist-edit` sets
  `HEIST_DIR`. Fixpt has no primitive for the working directory, so
  `world` gained `(io env-read)`.
- **By file, not by name:** `ratfink/core.fx` is `core.fx` and unmarked,
  `editor/core.fx` beside it is `core.fx<2>` and marked.
- **Found on the way:** C-M-x on view.fx's own `lay-out` had stopped
  working. Staged code can use no macro, and `lay-out` now uses kit's
  `let-fields`, which eval.fx's `kit-expanded` did not expand; and
  `view-api` gave `matching-paren` as `paren-match`. Both repaired. The
  scenario that tested C-M-x used a small `lay-out` of its own, so did
  not show it; `ui::own-file-live` uses view.fx's.
- **Not yet:**
  - The comparison is of text: a change to a comment or to spacing says
    `differs`.
  - A file changed on disk after the editor started, before its first
    buffer, is taken for what runs.
  - Only `lay-out` can be made the editor's while it runs, so any other
    edit stays `differs` until the editor is started again.

Tests: `ui::own-file` (marked or not), `ui::own-file-differs` (an edit),
`ui::own-file-live` (the edit, then C-M-x: in sync, the mode line drawn
by the new `lay-out`). `@HEIST@` in a scenario's keys is Heist's
directory.

**Front ends** (2026-11-27): the screen and the input are behind an
interface, frame.fx's `front-end` (start, stop, size, next, paint,
settled), with two behind it: `terminal.fx` and `web.fx`
(`bin/heist-edit --web`, a page in a browser, with the mouse).
`main.fx` is written against the interface alone, and queues each input
(a key, the mouse, a new size) as a message for the frame. New for the
mouse: frame.fx's `mouse`, view.fx's `position-at` (a cell's position in
the text), buffer.fx's `point-set`. `docs/front.md` has the design.

**Images** (2026-11-27): an image file opened is shown, in a page or a
terminal. A screen has images over rectangles of its cells
(screen.fx's `image-place`; frame.fx gives a window of an image's buffer
one), and each front end shows them as its display can: `docs/front.md`,
"Images". An image's buffer is not edited or written.
