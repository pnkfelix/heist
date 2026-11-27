# Request to Fixpt: macro expansion a program can use

Status: open. Drafted 2026-11-26 by Heist, for the user to take to the
Fixpt team. Against Fixpt f2b2dc42 (with Heist's F1–F9).

## What Heist wants

Heist's flow analysis (the CFA, `cfa/`) reads FX-26 programs to say, in
the editor, which lambdas a call can reach (`C-c e`), which calls can
reach a lambda (`C-c r`) and what can reach a variable (`C-c v`). It
reads text with Fixpt's own reader (`fx26:eager-reader.fx`) and does not
expand macros. Heist's editor defines its commands with macros
(`define-frame-command`, `frame-lambda`, `and-then`, …), so the CFA
cannot see into much of it. The editor's own `M-.`, eldoc and indentation
would also use expanded code.

What it needs is each top-level form of a file, **expanded, with every
part that came from the user's text still at its place in that text**,
using the macros the file defines and the ones it imports from other
files (`import-with-syntax`). The CFA keys everything it says by those
places.

## What Fixpt has

- The expander, in FX-26: `fixpt/crates/fixpt-fx26/src/macros.fx`.
  `expand-top` (line 605) is exactly the operation: "Top-level form
  `form` expanded: a use of a macro that makes definitions, the
  definitions it makes, in order, … each at `form`'s place". `expand`
  (line 592) keeps places: "A form of the program's is at the place
  written for it, whatever a use made of it."
- It runs inside the parser (`parse-tops`), on the parser's state (the
  macros defined so far, the files read).
- No standard name exposes it: `,apropos expand` at the REPL lists only
  `%macros:expand-procedural`, `%macros:call-procedural` and
  `%macros:limit`. `fixpt --help` has no command that prints expanded
  code.

## The gap, measured

A program can load the front end's other libraries the same way
(`fx26:eager-reader.fx` is how the CFA reads), but loading the expander
fills the heap. In `docs/requests/fixpt-expand/`:

    $ time fixpt run load-reader.fx      # (proj (load-module "fx26:eager-reader.fx") @ms @ms @ms @ms)
    real 0.05                            # exit 0

    $ time fixpt run load-macros.fx      # (proj (load-module "fx26:macros.fx") @ms @ms @ms @ms @ms)
    thread 'fixpt' panicked at crates/fixpt-heap/src/heap.rs:1019:9:
    the heap is full: it would need 3286321446 words live, and holds at most 2147483648
    real 69.57                           # exit 134

(`load-macros.fx` panicked the same way in two runs, the first not
timed; `load-reader.fx` was timed once. Whether this is a bug or the
cost of building the whole front end from source in a program, Heist did
not find out. Either way, a program cannot use the expander now.)

## Proposal, either of

1. **A command:** `fixpt expand FILE…` prints each top-level form of the
   last FILE expanded, as data with places, the earlier FILEs (or the
   file's own `load-module`s) read for the macros it imports. One form
   a line, e.g. as `fixpt check --reps` prints a line a name. A program
   runs it as a host process (Heist's CFA already runs that way, and the
   editor runs the CFA as a server).
2. **A library entry**, loadable as `fx26:eager-reader.fx` is: given a
   file's text and how to read the files it loads, its top-level forms
   expanded, as the reader's `syn` (which has places). This needs the
   load above to fit in the heap.

Either removes Heist's own copies of macro knowledge:

- `cfa/fx26.fx` reads kit's `loop`, `iterate`, `when` and `unless`
  itself, and takes any other macro's use as code not known (its
  contents escape, its value is `?`), guessing that a top-level use
  defines its first argument's first symbol.
- `editor/eval.fx`'s `kit-expanded` rewrites the same four kit macros
  before staging (see also `fixpt-live-modules.md`, gap 2).

## What Heist does meanwhile

Commit 7ebe022e: macro uses are code not known, so the CFA no longer
answers "this call reaches no lambda" inside one, which it did before
(it read a macro's use as a call of a standard procedure that keeps
nothing). The answers inside macros are sound but useless: for
`define-frame-command`'s `make` parameter (editor/frame.fx:428) it says
`make: code not known`, where an expansion would give the two lambdas
`scroll-up-command` and `scroll-down-command` pass.
