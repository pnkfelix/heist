# Request to Fixpt: reloading a module's code while the program runs

Status: mostly answered, on Fixpt a0f2bfa2 (2026-11-26): gaps 1, 3 and
4 done, gap 2 done for sessions but not for `stage`; see "Answered" at
the end. Drafted 2026-11-26 by Heist, against Fixpt f2b2dc42 (with
Heist's F1–F9).

## What Heist wants

Heist's editor is meant to be reprogrammed while it runs, as Emacs is: edit
the code of a part of it (the view's layout), and have the running editor
use the new code without a restart. Unlike Emacs, it should keep FX-26's
guarantees: the new code is checked, its types and effects within what the
old code's callers were promised, and a refused change leaves the old code
running.

Heist has a prototype (editor/view.fx, `live-lay-out`; editor/eval.fx,
`eval-defun-live`, C-M-x): it works, and every part of it that is not
Fixpt's own is a workaround of a gap listed below. Existing code is not
slowed: what can be replaced is only what a program puts behind a slot (a
typed `ref`) itself, and a call through one costs 1.3–1.9 ns more than a
direct call (10⁷ calls: 17–23 ms against 4 ms over two runs; the direct
loop likely inlined).

## What works now (measured, f2b2dc42)

- A behaviour behind a typed ref, `(ref (subr E (A) R) @r)`, replaced by
  `stage`d code: the code is checked against a module's names, at the
  ref's type, and refused with the checker's reason if its effect or type
  is beyond it (`… beyond what is expected, it has (io stdout)`); the old
  value then stays. Staged code is native code (F8).
- The staged code sees a module's transparent types (`(desc t T)`) and can
  take their values apart; `(desc t t)` in a module type names the
  program's own `t`.
- An untyped `lambda` staged at a known `R` takes its parameters' types
  from `R`, so a `define*`'s initializer can be staged as it is written.
- A staged expression may make a `module`, with `define-type`, `hide`,
  `define*`, and `m::x` paths.

Repros: `docs/requests/fixpt-live-modules/`, each run with `fixpt run FILE` in that directory, their output in `results.txt`. The shortest:

    (define-type pt (productof (x int) (y int)))
    (define-type api-type (moduleof (desc pt pt) (val scale int)))
    (define-type outer-pt pt)
    (define api api-type (module (define-type pt outer-pt) (define scale int 10)))
    (define-type behaviour (subr (maxeff spin (read @ed)) (pt) string))
    (define shown (ref behaviour @ed) (new (lambda ((p pt)) "old")))
    (stage api (maxeff spin (read @ed)) behaviour
           '(lambda (p) (string-append "new " (int->string (* scale (extract p x)))))
      (p (set shown (p))) (why …))

## The gaps, each with what Heist does instead

1. **Staged code cannot load a file.** `(load-module "f.fx")` in staged
   code is refused, `cannot read f.fx: it was not read`, even for a file
   the program loaded itself: the parser is given no files for staged code
   (`loaded-files! nil`, conductor.fx; `parse-loaded`, parser-exps.fx).
   *Heist instead:* view.fx defines `view-api`, a module restating, by hand,
   the type of each name `lay-out` uses (about 70 lines, each name given
   through an alias outside the module, since `(define-type t t)` inside
   one names itself). It has to be kept in step with view.fx by hand.

2. **Staged code has no macros.** `define-syntax` is unbound in staged code
   (in a staged `module` too), `letrec-syntax` is not a kernel form there,
   and `import-with-syntax` takes only a name a `load-module` bound, which
   staged code cannot make (1). The same `define-syntax` is accepted in a
   program file. *Heist instead:* eval.fx's `kit-expanded` rewrites kit's
   `loop`, `iterate`, `when` and `unless` itself before staging: a second
   copy of kit/macros.fx's definitions, which will drift from it.

3. **Nothing names "the module a file makes, made again".** Within one
   program every `load-module` of a path is one module (`%shared:key`, the
   first load), settled when the program is checked. That is right for
   the program. Reloading wants a fresh instance on purpose, beside the old
   one, which the program's own code keeps using until it is told
   otherwise.

4. **A module's type can't be named without writing it out.** `view-api-type`
   restates every item. A `(moduleof-of m)`, or an `(only m names …)`
   that makes a module of some of an existing module's items, would make
   the API one line. (The REPL already prints a module's type.)

## Proposal, in steps, each of use alone

**Step 1: `load-module` in staged code and sessions, read at stage time.**
`stage` and `session-check` read a file that staged code loads, as the
driver reads a program's, at stage time; `stage`'s effect then includes
`(io fs-read)` (or the staging code declares it). The `.fasl` rules apply
unchanged: fresh by digest, so a file unchanged since the program started
costs a `.fasl` read, not a compile. Which instance a staged load is:

- by default, **the program's own** where the program loaded that path (its
  `%shared:key`), so staged code can use the program's modules, their
  types and macros, without an API module (gap 1, gap 4);
- **a new instance** where asked, `(load-module "f.fx" #:fresh)` or a
  session option. Its abstract (generative) types are new ones. Its
  transparent types equal the program's where structurally equal, which is
  what lets a fresh view.fx's `lay-out` fit the slot typed with the old
  view.fx's `view`.

The user's first idea fits here as the session's own operation: **a
standard procedure that marks a path out of date for the staged loader**,
`(session-forget-file! s "f.fx")`, after which a load of it in that
session reads and checks it afresh. It touches nothing the program
already linked: the program's own calls stay direct, so no existing path
is slower. (A program-wide "forget" would not help: its loads are linked
before it runs, and nothing looks them up again.)

**Step 2: macros in staged code.** `define-syntax` in a staged `module`
and at a session's top level; and `import-with-syntax` of a module a
staged `load-module` made (step 1). Then Heist deletes `kit-expanded`.

**Step 3, perhaps a library: slots.** A standard library
(`fx26:live.fx`) for what Heist now writes by hand: a slot is a typed ref
and a module type; `(slot-redefine! slot code)` stages `code` against the
slot's module at the slot's type and sets it, or says why not. It needs
no language change once steps 1 and 2 are in. Proposed as a library so
that the cost stays where a program asks for it.

**Not asked for now:** replacing an actor's state whose type a new module
changes (Erlang's `code_change`), and code already captured in closures
or waiting in mailboxes, which keeps the old code. Heist's slots sidestep
both: the state's type is the slot's, fixed; the next message takes the
new code.

## Answers Heist found on the way

- `load-module` within a run: one module a path, decided at check time;
  no function invalidates it, and none is needed for the program itself.
- `.fasl`s: fresh by digest, not date: a file's stamp hashes its text with
  its loads' stamps, in order, so a change anywhere below it is seen; also
  keyed by the Fixpt executable (size and time), the architecture, the
  calling convention, and the standard types' definitions. Switches:
  `FIXPT_NO_FASL` (ignore them), `FIXPT_STALE_FASL=source` (load a stale
  one's source instead of refusing), `FIXPT_NO_CACHE` (the front end's
  cache).

## Answered (Fixpt a0f2bfa2, 2026-11-26; checked by Heist)

Every repro run again (`results.txt`). Repros 2 and 3 had a fault of
their own, hidden by gap 1's refusal: the module they pass the file
wrote `(define scale int scale)`, which names itself (`` `scale` uses
`scale`, before it is made``); now `(let* ((s scale) …) … (define scale
int s))`.

- **Gap 1, done** (Fixpt 58dd8f0a): staged code's `(load-module
  "f.fx")` reads the file as staging runs, from the program's directory
  or `(stage-directory! "path")`'s. Repros 2 and 3 now print `reloaded`
  and `file v1 30`.
- **Gap 3, done the other way round** from step 1's default: a staged
  load is always the staging's own module, made from the file's text as
  it is then, never the program's (`%shared:key~stageN`); its
  generative types new (`docs/fx26.md`, "Staged code may load a file").
  That is what reloading wants; staged code that wants the program's
  module is given it in the module it stages against (gap 4).
- **Gap 4, done** (cbfcf5b6): `(module (include m-base) (include
  m-view))` is a module of the program's modules, their names and types
  not restated. Fixpt's `programs/stage/included.fx` gives its expected
  output here. view.fx's `view-api` (about 70 lines) can become one.
- **Gap 2, sessions only** (b18bd9b9): a session's step may be a
  `define-syntax` or an `import-with-syntax` of a module a committed step
  loaded. `stage` is unchanged: repros 4 and 5 refuse as before
  (`unbound variable `define-syntax``). Heist's live redefinition stages
  with `stage`, so `kit-expanded` stays until it moves to a session or
  `stage` takes syntax.
- Step 1's `session-forget-file!` is not needed: each staged load reads
  the file afresh.
- Also fixed on the way, found by Fixpt measuring staged loads for Heist
  (TODO §311, §312): a staged load of a file using the scheduler's
  forms, and of one with a procedural macro, in the native convention.

