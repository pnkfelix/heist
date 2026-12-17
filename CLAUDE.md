# Guidance for LLMs working on Heist

Heist is a suite of FX-26 programs on Fixpt: an editor, a Scheme (s7st),
a SAT/SMT solver (combo), a model finder (casing), a bounded model
checker (ratfink), answer set programming (alibi), a control-flow analysis (the CFA), a shared library
(kit), a web server library (front) by which each runs in a browser
(`--web`), a diagram library (blueprint: sequence charts and traces, as
SVG), a graph library (ring: layout under constraints) and a world of
boxes in space, served to browsers (vault). [README.md](README.md) introduces them, and
[HOWTO-BUILD.md](HOWTO-BUILD.md) has the build and update steps.

It is prototype code, written to learn what FX-26 needs. Try a design,
build it, measure it, and report what was learned. Don't ask before each
design step. Commit only working states.

## Build, test, run

```sh
(cd fixpt && cargo build --release -p fixpt-cli)   # Fixpt, once and after any change to fixpt/
fixpt/target/release/fixpt prewarm                 # after each Fixpt build
bin/heist-compile all                              # .fasl files and heap dumps
cargo nextest run                                  # every test, from the repository's top
```

- **After editing `.fx` files**, run `bin/heist-compile TARGET` for the
  programs you touched before testing. A stale `.fasl` makes Fixpt print
  a warning, and that warning fails every s7st and CFA test.
  - s7st's files are also the CFA's: `bin/heist-compile s7st cfa`.
  - ratfink, casing and alibi load combo's files: `bin/heist-compile combo ratfink casing alibi`.
    casing also loads ring (`casing/draw.fx`): after a change to ring or
    blueprint, `bin/heist-compile blueprint ring casing`.
  - The editor loads front's server: `bin/heist-compile front editor`.
  - blueprint and ring are loaded by programs that draw, and ring loads
    blueprint's `svg.fx`: `bin/heist-compile blueprint ring`. Their
    example tests compare SVG text: after a change, look at the pictures
    (`rsvg-convert`), then `UPDATE=1 blueprint/tests/run.sh` or
    `UPDATE=1 ring/tests/run.sh`.
  - Everything loads kit: after a change to `kit/`, `bin/heist-compile
    --force all`, twice. Without `--force` a program's files can be
    compiled against kit loaded from source, and then run differently
    (`docs/fx26-surprises.md`, entry 49: vault's `main` lost its native
    code and `web::vault` failed).
- **One test or one program's tests:** `cargo nextest run combo::` or
  `cargo nextest run ui::dired`. The names are listed at the top of
  `tests/heist.rs`. Each test is a shell runner (`PROGRAM/tests/run.sh`)
  you can also run by hand.
- **A web page cannot be run by the tests** (no browser in them): `web::`
  and `ui-web::` speak the pages' protocol from Python. After changing
  `editor/web.html` or `editor/web.fx`, run `editor/tests/browser.sh` (real
  keys and the mouse in headless Chrome), and `editor/tests/literals.sh`
  if how literals are shown changed (each literal policy, and what a
  literal's script can see). After changing the 3D viewer
  (`front/viewer/`), how a page shows a model, or three.js's version:
  `front/tests/viewer.sh` (orbit, pan and zoom by a real mouse, live
  updates, Ctrl-C). After changing `vault/vault.html`:
  `vault/tests/browser.sh`, `vault/tests/consender.sh` (choosing
  several, scripts, colours, `render`, cards), `vault/tests/worlds.sh`
  (portals between two vaults), and `vault/tests/xr.sh` for what it does in a headset (an
  emulated one: `vault/tests/iwer`, not to be edited). `front/viewer/three/` is three.js unchanged: do not
  edit it; its README says how to move to another version. For `front/console.html`,
  headless Chrome takes a screen of a server already running
  (`google-chrome --headless=new --screenshot=F.png --virtual-time-budget=5000 URL`),
  and `node --check` on the page's script catches a syntax error. Both
  pages are ASCII only.
- **Images in a terminal** are `tools/heist-image`'s (Rust; `cargo build
  --release -p heist-image`; the tests build it if it is not). No
  terminal emulator runs here, so the tests read its bytes as a terminal
  would (`tools/heist-image/tests/imagetest.py`). Say so when reporting:
  that is not having seen it in a terminal.
- **A `--web` server left running** by a script that failed holds no
  port you need, but end it: its relay ends when it does.
- **ratfink's tests** use `--solver combo`, so they need no z3. Its
  agreement with shakedown is checked by hand (`docs/ratfink.md`).
- **Don't edit `.fx` files while the UI tests run**, and don't run two
  suites at once. UI scenarios compile the current sources and read the
  screen by time. The same holds for any long run of the launchers (a
  corpus comparison, say): an edit makes the `.fasl`s stale, and every
  program started after it prints the warning and runs the new source.
- `HEIST_NO_DUMP=1` makes the launchers load from source, to test that
  path. `bin/heist-dump --stale` lists dumps that are out of date.

## Reporting results

- Report a test run from nextest's `Summary` line, or from a runner's exit
  status plus its count of passes. Never judge a pass from output piped
  through `tail`, `head` or `grep`: that has hidden failures here before.
- Send a long command's whole output to a file first (`… 2>&1 | tee
  FILE | grep …`), so that what a filter dropped can still be read.
- Timings of FX-26 code move 10–25% with code placement alone. Treat a
  smaller difference between two builds as noise unless a profile
  explains it. Code compiled by `stage` moves more, 40% seen, and the
  same way at every run (`docs/requests/fixpt-staged-code-speed.md`):
  before believing that a change to generated code made it faster or
  slower, time it again with a neutral change to that code (an unused
  binding or two).

## Fixpt (`fixpt/`)

- `fixpt/` is a squashed git subtree of Fixpt. Heist may edit it. **Every
  change is logged in `FIXPT-CHANGES.md`**: what needed it, why a library
  could not do it, and what Kayak will need later. Pulling a new Fixpt is
  in HOWTO-BUILD.md, "Updating Fixpt".
- After changing Fixpt, run its own full suite (`cd fixpt && cargo nextest
  run`). If a failure is only on a machine the editor does not use, or is
  a harness quirk, time-box it, log it in `FIXPT-CHANGES.md` and move on.
- **Finding a name or its type:** ask the REPL, don't grep Fixpt's source:
  `printf ',apropos string\n' | fixpt/target/release/fixpt repl`.
- **Fixpt's docs can be stale.** Check a claim by running it.
- **When Fixpt refuses a program** for an effect "beyond what is
  expected", widen our own declared effects first, at each `subr` between
  the effect's source and its mask. Only then call it a limit of Fixpt.
- **Requests to Fixpt or Kayak** go in `docs/requests/`, self-contained,
  with a repro, the exact commands and the answers. Never write into
  another repository. A gap that costs a few annotations is not worth a
  request: annotate and mention it. Request when the cost is large or
  recurs across programs.
- **OS actions** (moving files, making directories): run a host program
  and wait for it (`run-command!` in `editor/process.fx`) before
  proposing a Fixpt primitive. A primitive is for a frequent query whose
  answer is structured data.

## Other repositories on this machine

Yank, cahoots, lockpick, shakedown, Kayak, Alloy and Fixpt's own checkout
live beside Heist. Read them at a commit (`git show COMMIT:path`, `git
archive`), and cite that commit. Do not read their working trees, use
binaries or heaps found there, or build or write in them.

## Conventions in the FX-26 code

- **Use the language.** Heist is here to exercise FX-26: when designing
  an interface, a representation, a control structure or a hot loop,
  consider its continuations, effects, types (structural, generative,
  refined), macros, modules and run-time `stage` before integers,
  sentinel strings and plain loops, and try them before saying they do
  not fit. The skill `fx26-features` (`.claude/skills/`) has the
  catalogue and the steps; add to it what is learned. **A feature that
  seemed as if it should work and did not, or worked and made the
  program slower, goes in `docs/fx26-surprises.md`** (with a small
  reproduction in `docs/fx26-surprises/` where one can be made), for
  the user to review: also when a way round was found.
- **kit** (`docs/kit.md`): shared procedures go there when two programs
  need them. A module file loads kit inside `(hide …)`. A program keeps
  its own version where its behaviour differs.
- **Macros** (`docs/macros.md`): use one only where its uses save more
  characters than its definition costs.
- **alibi** keeps ratso's semantics, not clingo's syntax: its programs
  are s-expressions (`docs/alibi.md`, "The notation"). It is checked
  against ratso: `alibi/tests/*.out` are what ratso (at the commit the
  note names) wrote for each `.lp`, as sets of answers, and the test runs
  the `.alibi` beside it. Do not rewrite the `.out` files from alibi, nor
  edit an `.alibi` there by hand (`alibi/tests/run.sh --convert` writes
  them from the `.lp`). Record every departure in `docs/alibi.md`.
- **Ports from Scheme** (combo, ratfink) are checked for exact agreement
  with the original's output. Larceny's compiler evaluates `let`
  initialisers right to left, so where they have side effects the port
  mirrors that order.
- **s7st**: every global begins `s7-`. Edit `s7st/prelude.scm` and run
  `s7st/gen-prelude.py`. Never edit `prelude.fx` by hand. Only glue goes
  in `editor/scheme.fx`.
- **The editor's analyses** (names, types, flow) target FX-26 first.
  Reuse Fixpt's own reader, parser and checker as libraries.
- **casing** keeps Alloy's semantics. Check a change against Alloy's
  analyser, and record every departure in `docs/casing.md`.
- **Arithmetic never wraps** in anything designed here. Wrapping is
  offered only as separately named operations (`+%`, `-%`, `*%`).

## Documents

- A program's design, measurements and "not yet" list are in its note
  under `docs/`. Update the note in the commit that changes the program.
- `TODO.md` holds what is to be done. When an item is done it is removed,
  and the commit that did it says so.
