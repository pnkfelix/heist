---
name: fx26-features
description: Use when writing or designing FX-26 code in Heist (a new module, an interface between programs, a data representation, a control structure, a hot loop) and at the end of any FX-26 task. Makes Claude consider FX-26's unusual features (continuations, effects, intersection and union types (`allof`, `anyof`, `oneof`), structural types, macros, runtime `stage`/eval for the effect of JIT compilation, generative types, modules) before reaching for integers, sentinel strings and plain loops, try them in small experiments, record what each bought, and list in docs/fx26-surprises.md every feature that should have worked and did not, or worked and was slower.
---

# Using FX-26 as a language

Heist exists to exercise FX-26. The user, 2026-11-29: "the whole point of
Heist is to leverage FX26 as a language." Code that could as well have
been written in C teaches nothing about it. The default failure is
quiet: integers for everything, `""` for "no error", a pull loop for
want of a callback, and a confident sentence that the language cannot do
what was never tried.

## When this applies

- **Before** writing a new FX-26 module, an interface another program
  will call, a data representation, a control structure, or a loop that
  will be hot.
- **While** working, whenever one of the smells below appears in what
  you are about to write.
- **After** an FX-26 task: say in the report which of the language's
  features the work used, which were considered and why not, and put
  what was learned in the program's note under `docs/`.

It is for new design work. Do not rewrite working internals for its own
sake: say what could be done, and ask or leave it.

## The loop

1. **Name the candidates.** For the piece being designed, go through the
   catalogue below and write down, in a line each, the features that
   could shape it. Aim for one that is not obvious.
2. **Look it up before believing anything about it.** Start from the
   language's own lists of what it has: `editor/frame.fx`'s
   `type-syntax` (every type form, effect and base type) and
   `editor/syntax.fx`'s special forms; any name there you cannot
   explain is the next thing to read about. Then
   `printf ',apropos NAME\n' | fixpt/target/release/fixpt repl`, and
   `fixpt/docs/fx26.md` with `fixpt/docs/research/` (they can be stale:
   check by running). Search for FX-26's names, not a textbook's: its
   intersection type is `allof`. Never say FX-26 lacks something on the
   strength of not having seen it.
3. **Try it small.** A ten-to-thirty-line `.fx` file in the scratchpad,
   run with `fixpt/target/release/fixpt run FILE` or checked with
   `fixpt check FILE`. Most of these features work at the first try.
4. **Use it, or say why not.** If it fits, build with it. If it does
   not, one sentence of why goes in the note: that is a finding too.
5. **Make the misuse a test.** Where a type is meant to stop a mistake,
   write the mistake once and see the checker refuse it; quote the
   message in the note.
6. **When it does not work, or is slower, write it in the list.** See
   "When it does not work, or is slower" below: this step is not
   optional, and working round the trouble does not replace it.
7. **Measure before claiming speed.** Timings of staged code move up to
   40% with where the code is placed
   (`docs/requests/fixpt-staged-code-speed.md`): perturb the generated
   code neutrally and time again, and isolate a cause in a small
   benchmark before stating it.

## Learned from the survey of 2026-11-30

`docs/survey-fx26-features.md` has, for every program but alibi, the
candidates found and what was tried; read a program's part before
working on it. What it taught about method:

- Time an experiment with a `main` and `fixpt run FILE`, not `fixpt
  eval`: `eval` has a step limit and may not run the loop as native
  code (surprises, entry 45).
- A `(oneof false T)` is narrowed by `typecase` or the member's own
  test (`int?`, `string?`, `procedure?`), not by `if` (entry 44).
- A closed set of names is a `sumof` or datatype taken apart by
  `tagcase`, or symbols tested by `(symbol=? x 'name)`: a quoted symbol
  is a constant and the test costs what an int's does (entry 42, which
  said otherwise, was a benchmark's mistake). Write `'=`, not
  `(string->symbol "=")`, in a test.
- A table whose keys are lists or other structures, in a hot loop:
  `kit/tables.fx` (hash and equality given; as fast as one written out,
  `docs/kit.md`), not a table written out in the program.
- A table by value is good for keys of ints and small products; measure
  for long lists (entry 41); none inside an `attempt` (entry 39); none
  keyed by a generative type (entry 40).
- An error's abort is masked from a parser's type when the tag is made
  in a `letregion` and passed to code that is `poly` in that region.
- A solver or analysis wanted under a time limit needs its region *and*
  its clock given by the host (entry 27).

## When it does not work, or is slower

`docs/fx26-surprises.md` is the list the user reviews (asked for
2026-11-29). Add an entry, in the same turn, whenever a feature of
FX-26 that seemed as if it should work for the job

1. **does not work**: the checker refuses it, the piece is missing, or
   its message sent you the wrong way for more than a few minutes; or
2. **works, but the program is slower** than with what it replaced.

Do this even when a way round is found at once, even when the refusal
is plainly the language's design (say so in the entry: the surprise is
the finding), and even when it is small. Do not decide on the user's
behalf that it is not worth their seeing.

An entry has: what was tried and for what; what happened, in the
checker's own words or in numbers (the same build, both ways; for staged
code, after a neutral perturbation); a reproduction of a few lines in
`docs/fx26-surprises/` when one can be made, and "not reduced" when
not; what was done instead; and where it stands (open, by design, or a
request in `docs/requests/`). Read the list's table first: if an entry
already has the refusal, add "met again" to it, not a new one. A new
entry takes the next number (numbers never change: Fixpt's sources cite
them), goes in the section of its subject, and gets a row in the table.
What was tried and gave neither goes in the list's last section, in a
line, so that it is not tried again as if new.

Say in the report to the user that an entry was added, and what it is.

## Smells, and what to reach for

| about to write | consider |
|---|---|
| two kinds of `int` that must not be mixed (an id and an index, a symbol and an atom) | a generative type for each |
| `""`, `-1` or `nil` meaning "nothing" or "failed"; 0/1/2 for a small set of cases | a sum (`sumof`, `sum`, `tagcase`), or a datatype |
| a procedure of the caller's passed in, and a worry about its effect | `poly` over an effect |
| a host listing another module's regions in its own effect | the module's own name for its effect, `(select m e)` |
| state in module-level `ref`s, and "one at a time" | the module as a maker: two makings are two instances; or a region parameter |
| a flag threaded through a loop to stop early; an error passed back up by hand; a callback turned inside out to get a stream | a prompt and an abort; a composable or one-shot continuation |
| an interpreter walking a tree in a hot loop; the same generic code run on data known only at run time | code made as a datum and compiled by `stage` |
| the same shape of code written five times, or a binding form a procedure cannot be | a macro (within the rule in `docs/macros.md`) |
| a test `(int? x)`, `(null? x)` and then a cast or a second test | the predicate's refinement of the type |
| a list of one or none, or a sum, for "a T or nothing"; a wrapper to say "a number or a name" | `(oneof false T)`, `(oneof T U)`: a union told apart by a test |
| two procedures that differ only in the types they take; one loose type and a cast at each caller | `allof`: one body with each type |
| a table keyed by an object's identity, or by a value's contents | `(make-mapping (identity-of T))`, `mapping-ref`, `-lookup` (a sum), `-update!`; walked by `fx26:mappings.fx`; `eqtable` until Fixpt 4fbd1a81 |

## The catalogue

Each with the question it answers, where Heist uses it, and what is
known. Add to it when something new is tried: a line here, the story in
the program's note.

### Continuations

*How does control get somewhere a return cannot take it?* FX-26 has
typed delimited control: `(prompt tag body handler)`,
`make-continuation-prompt-tag`, `abort-current-continuation`,
`call-with-composable-continuation`, `call-with-oneshot-continuation`,
continuation marks. A tag's type says what its prompts deliver, what its
aborts carry, and the effect of what it delimits; capturing and aborting
are effects (`comefrom`, `goto`) on the tag's region.

- In Heist: `alibi/tests/control/host.fx` (a host's procedure leaves an
  enumeration by aborting to its own prompt); `s7st/machine.fx` and
  `s7st/lower.fx` (Scheme's `call/cc`); `ratfink/machine.fx`;
  `editor/frame.fx`.
- Think of: early exit without a flag; errors that unwind; generators
  and coroutines (a producer written as a loop, consumed as a stream);
  backtracking; cancelling work from a callback.
- Known: an abort out of a library's callback is sound only where the
  library's state is whole at that point; check, and say so.

### Effects

*What may this code do, and can its type promise what it does not?* A
`subr`'s type carries its effect: reads, writes and allocations by
region, `spin`, `stage`, kinds of `io`, control. Effects can be named
(`define-effect`), are polymorphic (`(poly ((e effect)) …)` with
`plambda`), and an effect on a region nothing outside can name is
masked.

- In Heist: `kit/lists.fx` (procedures over a caller's procedure of any
  effect); `alibi/control.fx` (`control-each-answer!`); every module's
  `define-effect`.
- Think of: an interface whose types say "pure", "reads only", "does no
  I/O"; a caller's callback of any effect; state private to a
  computation in a region of its own, so that the whole is pure outside;
  an effect exported by name so that clients do not list a module's
  insides.
- Known: when Fixpt refuses an effect "beyond what is expected", widen
  our own declarations first (`CLAUDE.md`). State that lasts between
  calls cannot be masked: name it.

### Intersection and union types (`allof`, `anyof`, `oneof`)

*Can one value have several types, or a type be "this or that" with no
tag between?* FX-26's logical types (`fixpt/docs/fx26.md`, "True
unions", "One procedure with several types";
`fixpt/docs/research/logical-types.md` is the design):

- **`(allof (subr …) (subr …) …)`** is the intersection: one procedure,
  one body, with each member's type. A call takes the members its
  arguments fit, and its result is theirs: `same` of type `(allof (subr
  pure (int) int) (subr pure (string) string))` gives an `int` for an
  `int` and a `string` for a `string`.
- **`(oneof T …)`** is a union whose members a run-time test tells apart
  (by shape: an integer, a pair, `nil`, a string, a symbol, a sum …; or
  two sums with no tag in common). `false` is the type of `#f` alone, so
  `(oneof false int)` is "an int or none" with no box.
- **`(anyof T …)`** is a true union: members may overlap, no test need
  tell them apart; `car` of an `anyof` of an `int` list and a `bool`
  list is a `(oneof int bool)`.
- **A test narrows.** Predicates' types say what they prove (`(bool
  (then (shape 0 int)) (else (not (shape 0 int))))`): after `(int? x)`
  the branch has `x` an `int`, and the other branch the rest. `tagcase`
  takes a union of sums apart. `void` is below every type.

In Heist: `alibi/ground.fx`'s `code-or-none`, `(oneof false rulefn)`, "a
rule's code or none", told apart by `procedure?` (2026-11-29: the first
`oneof` in a program's own types; it replaced lists of one or none).
**No program uses `allof` or `anyof` yet**: the first use is worth
doing and writing up. alibi had none for `allof`, and why is a finding
(`docs/alibi.md`, "What of FX-26 it uses"): its tree is one product
with a kind's number, not a sum for each sort. A program whose tree is
sums (the editor's s-expressions? casing's formulas?) is where to look.

Think of: one procedure over several representations with the result
keeping the argument's kind (an operation on each sort of a syntax tree,
each sort a sub-sum: Herman and Wand's `swap`, the case it was built
for); "a T or none" as `(oneof false T)` or `(oneof nil …)` in place of
a sum or a list of one; an argument that is "a number or a name" with no
wrapper; a function with a precise type for each kind of input in place
of one loose type and a cast.

Known: a `oneof`'s members need known shapes, so a type variable, or an
abstract or generative type, is not one (yet); an `allof`'s members are
monomorphic `subr`s of one convention, and its one body must check under
each.

*How this entry was first wrong:* it said intersection types were not
found, after a search of the documentation for the word
"intersection". The constructors are named for what they are, `allof`
and `anyof`, and the editor's own source in this repository lists them.
**To learn what the language has, read its list of forms, not a search
for the textbook's word:** `editor/frame.fx` (`type-syntax`: every type
form, effect and base type) and `editor/syntax.fx` (the special forms),
then `,apropos` and `fx26.md` for each name not recognized.

### Structural types

*Can the shape of the data be the type, with no declaration between?*
`productof` and `sumof` with keyword fields, `oneof`, `listof` with a
place (`acyclic`, a region), `arrayof`, `moduleof` for modules; `the` to
say which is meant; `define-type` for a name that stays transparent, and
`dletrec` for recursive ones.

- In Heist: everywhere as records (`docs/kit.md`); `kit/lists.fx`
  returns `(sumof (#:none unit) (#:some a))`; `alibi/control.fx`'s
  `outcome`, `truth` and `answer`.
- Think of: results that must be looked at, not strings to be tested;
  small enumerations by name; a function taking "anything with these
  fields"; a module's type written as its signature.

### Generative and abstract types

*Can two things with the same representation be kept apart?*
`define-generative` in a module makes a type only that module can seal
and unseal; `define-datatype` makes a new type with constructors.

- In Heist: `alibi/control.fx` (`term` and `atom`, both numbers inside:
  a number, the other, or a term of another making of the module is
  refused); `editor/rope.fx`, `combo/sat.fx` (`define-datatype`).
- Known: the type is the making's, so two instances of a module have
  types that do not mix, for nothing. A hidden generative type in a type
  the module shows is refused.

### Macros

*Is there a form a procedure cannot be?* `define-syntax` with a `macro`
signature (which says what each part is and what it binds) and
`syntax-rules`; a module file can export macros
(`import-with-syntax`).

- FX-26 has two kinds. **`syntax-rules` with a signature** (`(macro
  SHAPE MADE FACT …)`: what each part is, what binds where; checked, so
  a template that places an expression twice is refused).
  **Procedural** ones (`er-macro-transformer`, `sc-` and `rsc-`; a
  contract may be given; they run at phase 1, to which
  `begin-for-syntax` adds definitions and loaded modules), for what a
  pattern cannot do: comparing names, computing, checking a text.
- In Heist: `kit/macros.fx` (`loop`, `when`, `unless`, `let-fields`,
  and `do-each` and `map-each`, 2026-11-29, in place of 76 of alibi's
  loops); `kit/records.fx` (`product-with`, `define-updater`:
  procedural); `ring/ring.fx`, `editor/buffer.fx`. `docs/macros.md` has
  the rule (a macro's uses must save more characters than its
  definition costs) and the names that cannot be used.
- How to find one: count before writing. A script that parses the
  files and counts the loops (or forms) of exactly one shape says what
  a macro would save, and then rewrites them
  (`docs/alibi.md`, "What of FX-26 it uses").
- Think of: binding forms; a small language for one program's tables or
  rules; code that must be expanded before it is checked. Explore
  freely in an experiment; keep one only if it meets the rule, and say
  in the note what the experiment showed either way.
- Known: a macro's template names only what its file defines or the
  standard environment gives; a mis-shaped use gives a message that
  points at the macro, not at the use (count parentheses first). A
  signature cannot yet bind over several bodies (take one). A program
  that loads a procedural macro pays some 4 ms once from `.fasl`s (115 ms
  from source). A file whose
  imported macros name a standard procedure cannot be loaded at phase 1
  (`docs/fx26-surprises.md`).

### Run-time `stage` (eval): the effect of JIT compilation

*Is something known only at run time that would make this code much
simpler if it were known?* `(stage m E R code (p body) (why else))`
checks and compiles a datum against a module `m` (whose names, types and
effects are all the code may use) to a value of type `R`, and gives it
to `body`, or the failure to `else`.

- In Heist: `alibi/ground.fx` ("bodies as code": a rule's body and head,
  aggregates and choices, become loops with the variables as locals;
  five to thirty times an interpreter); `s7st/lower.fx` (Scheme compiled
  to FX-26); `editor/eval.fx`.
- Think of: any interpreter in a hot path (a rule, a query, a pattern, a
  format, a schema, a regular expression); code specialized on data (a
  layout, an arity, a set of columns); a policy of compiling what is hot
  and interpreting what is not.
- Tried, 2026-12-03 (`docs/bdd.md`): a decision diagram's operations
  gain nothing from code made for the store's arrays (a `ref` in a
  record reads as fast as a global; the time is memory's); a finished
  diagram as code, each node a local procedure and each call a tail
  call, is 1.4 times walking it, not the many times hoped.
- **Write the code as code: `quasiquote`.** A generator that builds a
  datum with `list` and `cons` is hard to read and easy to
  mis-parenthesize; `` `(if (< ,f 0) ,no ,(k f)) `` is the code with
  holes, `,@` splicing a list. `alibi/ground.fx`'s `body-code` was
  rewritten so (61 forms, by a small program; the generated code the
  same character for character). Wrap one in `(the datum …)`: a
  quasiquoted proper list is a `(listof datum acyclic)`.
- Known (all in `docs/alibi.md`, "Measured"): a stage costs some 17 ms
  whatever it compiles, so batch, and compile only what will be much
  work; keep the interpreter and check the two against each other on
  everything; put values the code needs into it as constants when it is
  made; what the code calls back into dominates once the loops are code,
  so profile before staging more.

### Modules

*Is this a value?* A module is one; a module file with
`module-parameters` is a procedure that makes one from other modules
(or regions).

- In Heist: every program's `program` file and `*.fx` loader; `alibi`'s
  library is five makers, and making them twice gives two programs
  (`alibi/tests/control/host.fx`).
- Think of: several instances of what looked like a singleton; a
  component given its dependencies; a signature (`moduleof`) as an
  interface that two implementations meet.

### Regions and places

*Whose is this memory, and can the type say what points where?* Regions
name where data lives and what effects touch it; a `listof T acyclic` is
a promise about shape; identity is exact on what is made in a region.

- In Heist: `alibi/solve.fx`'s `on-cycles` keeps its scratch arrays in
  a `letrena` arena (`rmake-array`, `rnew`): gone when it returns, and
  absent from its type, which went from the solver's whole effect to
  what it reads and makes. No time gained or lost; the type is the
  gain.
- Think of: a computation's scratch data in its own region; an
  interface that takes the caller's region as a parameter; tables by
  identity or by value (`mapping`).
- Known: **state in a region named in a file (`@al`) is global**, and
  that decides what the code may be part of: see "Tasks and time".

### Tasks and time (`attempt`, `attempt-within`, `race`, `par`, processes)

*Can this be stopped, raced, or run beside something else?*
`(attempt-within ms e on-failure on-timeout)` stops `e` when its time
is up; `(race e …)` gives the first branch to finish; `(par ((x e) …)
body)` runs branches perhaps at once; `spawn`, `send`, `receive`,
`pselect` are processes and mailboxes; an `icell` is written once.

- The rule that matters: a body that may be stopped half way (`attempt`,
  a `race`'s branch) must be **cancellable**: it may read, allocate and
  spin, and do anything in regions of its own, but not write what
  outlives it, nor do I/O. The checker says so: "an `attempt`'s body may
  be stopped half way, so it must do nothing another could see, and
  this one has (write @solver)".
- In Heist: the editor and front use processes. alibi cannot yet: its
  state is in global regions, so a solve is no `attempt`'s body
  (`docs/alibi.md`, "As a library"; tried 2026-11-29 with a stand-in: a
  search with state of its own was stopped, one with global state
  refused).
- Think of, **when starting a program**: put its state in a region the
  caller gives (`module-parameters ((r region))`, or made inside a
  `letrena`), not one named in the file. Then a time limit, a
  portfolio of two strategies raced, and work in parallel are each one
  form; with a global region they are a rewrite of every type.

## What to write down

In the program's note, where the design is described: the feature, what
it is for here, the checker's message for the misuse it stops (or the
measurement), and what did not work. In `docs/fx26-surprises.md`, every feature that did not work or
was slower (above). In `docs/requests/` if Fixpt fell short in a way
that costs much or recurs (`CLAUDE.md` has the threshold). In this file, a line in the catalogue when a feature is used
somewhere new or a "Known" is learned.
