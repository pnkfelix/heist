# Heist

Heist is a set of programmer's tools, all written in one new programming
language, FX-26: a text editor, a Scheme, a solver, an answer set
programming system, two program checkers and a program analyser. It exists to find out whether FX-26 holds up
when real programs are written in it, and what the language still
lacks.

It is prototype code. Nothing here is stable, and much of it is meant to
be redone.

- To build it: [HOWTO-BUILD.md](HOWTO-BUILD.md).
- To try it: [HOWTO-PLAY.md](HOWTO-PLAY.md).
- To work on it with an LLM: [CLAUDE.md](CLAUDE.md).

## The language: FX-26

In most typed languages, a function's type says what it takes and what it
returns. In FX-26 the type also says what the function *does*: which
memory it reads, writes and allocates, whether it may run forever, whether
it does input or output. These are called **effects**, and the compiler
checks them. A function declared `pure` that writes to a variable someone
else can see is refused.

FX-26 is written with parentheses, like Lisp:

```scheme
(define sum-to (subr pure (int) int)
  (letrec ((go (subr pure (int) int)
             (lambda (n) (if (<= n 0) 0 (+ n (go (- n 1)))))))
    go))
```

`(subr pure (int) int)` is the type: a procedure with no effects that
takes an integer and returns one. The checker accepts `pure` here only
because it can see that the recursion counts down and so ends.

The idea is from MIT in the 1980s. **FX-87** (1987) was the first language
with an effect system, and **FX-91** (1991) was its successor. FX-26 is a
new language in that line. Its name follows theirs.

**Fixpt** is the implementation of FX-26 that Heist runs on: a checker,
a compiler to machine code, and a runtime, in Rust and in FX-26 itself.
It is a separate project, and a copy of it is kept in `fixpt/`. Its own
[README](fixpt/README.md) is the introduction to the language.

## What is in the suite

Everything below is FX-26 source, about 37,000 lines in all. Each program
has a launcher in `bin/` and a design note in `docs/`.

| Program | Run it with | What it is | Design note |
| --- | --- | --- | --- |
| the editor | `bin/heist-edit` | A text editor in the style of Emacs | [cahoots-on-fx26](docs/cahoots-on-fx26.md) |
| s7st | `bin/s7st` | The Scheme language, compiled to FX-26 | [s7st](docs/s7st.md) |
| combo | `bin/combo` | A SAT and SMT solver | [combo](docs/combo.md) |
| casing | `bin/casing` | A model finder with Alloy's semantics | [casing](docs/casing.md) |
| ratfink | `bin/ratfink` | A bounded model checker for Scheme and FX-26 programs | [ratfink](docs/ratfink.md) |
| alibi | `bin/alibi` | Answer set programming: clingo's language as s-expressions, grounded and solved | [alibi](docs/alibi.md) |
| the CFA | `bin/cfa` | A control-flow analysis of Scheme and FX-26 programs | [cfa](docs/cfa.md) |
| kit | (a library) | List, string, character and number procedures the others share | [kit](docs/kit.md) |
| front | `bin/heist-web`, each launcher's `--web` | A web server library, and each program above used from a browser | [front](docs/front.md) |
| blueprint | (a library) | Diagrams as SVG: message sequence charts, an algorithm's steps; a macro language for the charts | [blueprint](docs/blueprint.md) |
| ring | (a library) | Graphs as SVG, laid out in rows, as a tree or by distance, under constraints (`above`, `left-of`, `same-row`, differences of coordinates), with groups; and pure graphs (Knuth's families and products) drawn to show a symmetry, or in space, as a 3D model to orbit in a browser | [ring](docs/ring.md) |
| vault | `bin/vault --web` | A world of boxes in boxes, in space, kept by a server and changed from browsers (a headset's too): consender in 3D | [vault](docs/vault.md) |

### The editor

**Emacs** is a text editor from the 1970s and 80s that is still widely
used. It is driven from the keyboard, with commands on key chords such as
`C-x C-s` (hold Control, press x, then s) to save, and it is extended by
writing more commands in the language it is written in.

Heist's editor works that way, and its commands are FX-26. It knows the
language it is written in: it can show the type of the expression under
the cursor, jump to a name's definition, and list which procedures a call
might reach.

It is a port of *cahoots*, an editor written in Scheme, which is built
from *actors*: independent parts (a buffer of text, a window, the screen)
that share nothing and talk only by sending messages.

### s7st, a Scheme

**Scheme** is a small, old (1975) and influential dialect of Lisp. It has
a short standard, R7RS, which s7st implements. s7st reads Scheme and
translates it to FX-26, which Fixpt then checks and compiles as the
program runs.

It is here because the checkers and the analyser below work on Scheme
programs as well as FX-26 ones, and because the editor can run Scheme.

### combo, a solver

A **SAT solver** is given a formula over true-or-false variables and
finds values that make it true, or shows that none exist. An **SMT
solver** does the same for formulas that also mention integers, real
numbers and fixed-width machine words. Many questions about programs can
be put as such formulas, and so the checkers below are built on a solver.

combo is one, a port of a solver written in Scheme. casing uses it.

### casing, a model finder

**Alloy** is a language from MIT for describing designs: a file system,
a protocol, a locking scheme. A description says what things exist and
how they relate. Alloy's analyser then searches every small case for one
that breaks a property you claimed, and shows it.

casing keeps Alloy's way of describing a design (everything is a relation
between things; a system that changes is a sequence of states) with its
own parenthesised notation. It turns the question into a formula and asks
combo.

### ratfink, a bounded model checker

A test runs a program on the inputs you thought of. A **bounded model
checker** runs it on all inputs at once. You write a *proof*: a short
piece of code that takes arbitrary values, calls your program and asserts
something about the result. ratfink follows every path through the
program, up to a bound on loops, and asks a solver whether any input
makes the assertion fail. If one does, it prints that input.

### alibi, answer set programming

In **answer set programming** you write down what a solution is, not how
to find one: facts, rules ("a route is fine if it has no closed road"),
choices ("each guest sits at one table") and constraints ("no two rivals
at the same table"). The system finds every set of facts that satisfies
all of it, each an *answer set*; or the best one, if you say what costs.
alibi takes the language of clingo, the standard system, written as
s-expressions (and converts a clingo program to them). It first
*grounds* the program (replaces variables by every value that could
matter), then hands the result to combo's SAT solver, with a check of
its own that nothing is true merely because it supports itself. It is a
port of ratso, a Rust version of clingo. Another FX-26 program can use
it as a library, grounding and solving in steps of its own
(`alibi/control.fx`).

### The CFA, a control-flow analysis

In a language where procedures are values, `(f x)` does not say which
procedure is called: `f` is a variable. A **control-flow analysis**
works out, without running the program, which procedures each call might
reach and what kinds of values each variable might hold.

The standard family of such analyses is called **k-CFA**. The `k` is how
much of the calling context the analysis keeps apart: 0-CFA merges all
calls of a procedure, 1-CFA separates them by caller, and so on. Higher
`k` is more precise and slower. Heist's does 0-CFA unless asked for more.

The editor asks it which procedures a call under the cursor may reach.

## Where things are

| Path | What |
| --- | --- |
| `bin/` | A launcher for each program, and the build scripts `heist-compile` and `heist-dump` |
| `editor/`, `s7st/`, `combo/`, `casing/`, `ratfink/`, `alibi/`, `cfa/`, `kit/`, `front/`, `blueprint/`, `ring/`, `vault/` | The programs' source (`.fx` files) and their tests |
| `tools/heist-image/` | The one program in Rust: an image as the bytes that show it in a terminal |
| `fixpt/` | A copy of Fixpt, the FX-26 implementation |
| `docs/` | Design notes, one or more a program |
| `docs/requests/` | Requests Heist has made of the Fixpt and Kayak projects |
| `FIXPT-CHANGES.md` | Which version of Fixpt is in `fixpt/`, and every change Heist made to it |
| `TODO.md` | What is to be done next |
| `tests/` | A Rust crate that runs every program's tests under one command |

## Names you will meet in the notes

- **Yank** and **cahoots**: the Scheme editors Heist's editor was ported
  from. cahoots is Yank rebuilt from actors.
- **lockpick** and **shakedown**: the Scheme programs combo and ratfink
  were ported from.
- **ratso**: the Rust program alibi was ported from, itself a port of
  **clingo** (Potassco's answer set system: gringo grounds, clasp
  solves).
- **Larceny**: the Scheme implementation those four run on.
- **Kayak** and **KFX**: a second implementation of FX-26, under way,
  which Heist is meant to move to. KFX is the smaller language Kayak is
  written in.
