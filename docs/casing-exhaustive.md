# casing: checking traces of any length (a plan)

A plan, 2026-12-03; nothing here is built. It adds to casing a mode that
checks a command for traces of **any** number of steps, where today a
command is checked up to its scope's most steps (`(steps 1 8)`). It is
Alloy 6's `1.. steps`, the item "Unbounded traces" of `docs/casing.md`,
"Not yet", done for the models that have the shape below. Alloy does it
with another program (nuXmv); this plan does it with what casing has:
the translation, combo's incremental solver, and the enumeration of
instances.

The sizes stay bounded: a verdict is for the scope's atoms, as TLC's is
for its constants.

## What it is

    (check safe 3 (steps all))          ; Alloy: check safe for 3 but 1.. steps
    bin/casing --all-steps MODEL.cs     ; every command so, if it has the shape

The model's facts are sorted into a first-state condition (**Init**), a
one-step relation (**Next**) and conditions on every state. casing then
finds every reachable *world* (a configuration, which is the relations
that do not change, with one state of those that do), by asking the
solver for the first worlds and for each world's successors until none
is new. An invariant that holds in each is proved for the scope.

## The shape

Each fact, and each conjunct of a top-level `and`, is one of:

| a fact | is | from |
| --- | --- | --- |
| no temporal operator, no `prime` | Init | phase 1 |
| `(always f)`, `f` with no temporal operator but `prime` | Next (a condition on every state, if `f` has no `prime`) | phase 1 |
| the declarations' facts and the universe's | conditions on every state (they are so already: `run-command` wraps them in `always`) | phase 1 |
| `(always (eventually f))`, `f` as Next's | fairness | phase 3 |
| anything else (`eventually` alone, `until`, `after` nested, past operators) | refused | |

The command's formula:

| a command | is | from |
| --- | --- | --- |
| `check` of `(always p)`, `p` a state's formula | an invariant | phase 1 |
| `check` of `(always p)`, `p` with `prime` (`(always (implies (enter) (unchanged @lamp)))`) | a property of every step | phase 1 |
| `run` of `(eventually p)`, or of `p` with no temporal operator | reaching `p` | phase 1 |
| `check` of `(eventually p)`, `(always (implies p (eventually q)))`, `(always (eventually p))` | liveness | phase 3 |
| anything else | refused | |

A refusal names the fact or the command, says which shape it lacks, and
says to give a bound: `casing: (steps all): fact 3, (until …), is
neither a first state's nor a step's; say (steps MIN MAX)`. With
`--all-steps` a command that is refused runs bounded, as before, and
says so.

Events (`(event … #:writes …)`), `stutter`, `unchanged` and regions need
nothing: they are formulas over a state and its `prime` when translated.
The idiom of `docs/casing.md` (`tests/light.cs`, `tests/regions.cs`) has
the shape.

## How (phase 1)

**One problem of two states.** `make-ctx` with k = 2, the bodies
translated at position 0 only, where `prime` is state 1 whatever the
loop (the loop's inputs are there and unused). In it, each under an
input of its own that a solve assumes or not (`c-solve!` takes
assumptions):
- `init`: Init and the conditions on every state, of state 1;
- `step`: Next's bodies at position 0, the conditions on every state of
  state 1;
- `new`: state 1 with the statics is no world seen (a clause added for
  each world found).

So one solver holds the whole search, and what it learns stays.

**The search.**
1. Assume `init` and `new`: each answer is a first world. Its snapshot
   (`snapshot-of`'s statics and state 1) goes in the table and on the
   queue, and `new` gets its clause.
2. For a world on the queue, assume `step`, its statics and its state as
   state 0 (`alike` gives the literals), and enumerate **all** its
   successors, not only the new ones: each found is blocked under an
   input made for this world, dropped after. Each step is kept (two
   world numbers).
3. Until the queue is empty, or more worlds than `#:limit` (100,000 if
   not said): then `gave up: more than N worlds`, which is not a verdict.

The table of worlds is kit's `htable`, a snapshot packed into ints (60
cells each) hashed by `ints-hash`. A world keeps the number of the world
it was first reached from, for the trace shown.

**Why all successors: worlds that go nowhere.** An Alloy trace is
infinite. A world with no successor, or whose every path ends in one, is
in no trace, and a fault found there is not a counterexample (TLC would
call the world a deadlock, an error of its own). So the steps are kept,
and before a fault counts its world is shown to reach a cycle (worlds
with no successor removed until none is left). A model that may always
`stutter` has no such world, which is known at the first world with a
step to itself. The verdict says how many worlds went nowhere, when any
did: it is nearly always a mistake in the model.

**Checking.**
- An invariant `p`: translated once of state 1, and read in each answer
  that finds a world (`c-value` of `p`'s circuit, encoded so that the
  solver has decided it): no solve of its own.
- A property of every step: for each world, one more solve assuming
  `step` and the property's negation, without `new`.
- `run` of reaching `p`: the first world where `p` is true.

**A fast path: induction.** Before the search, one solve: assume `step`
and `p` of state 0, not `init`, and ask for `(not p)` of state 1. If
there is none, and `p` holds in every first world (one more solve), `p`
holds at every step: no enumeration. If there is one, it may be a world
never reached, so it says nothing, and the search runs. Reported as
`by induction`. (Dead worlds do not matter here: a proof over more
worlds than there are is still a proof.)

**What is shown.** A counterexample is a path from a first world to the
fault, then on to a cycle: a lasso, as the bounded mode shows. It is
shown by the bounded mode itself: the problem of that many states made
as today (`setup k`), each state and the loop asserted to be the path's
(`alike`), solved, and written by `instance-shown`. So **every
counterexample is checked against the bounded translation of the facts
as written**, and if that solve fails casing says so as its own error:
the new mode can be wrong only by saying "none".

    check safe: counterexample found, for 3, any steps, 6 states (212 worlds seen)
    check safe: no counterexample, for 3, any steps: 1,840 worlds, 9,112 steps, 12 configurations
    check safe: no counterexample, for 3, any steps: by induction

## Phases

1. **Invariants, steps' properties, reaching.** The sorting of facts and
   its refusals; `(steps all)` in `read-scope` and `--all-steps`; the
   two-state problem; the search with all successors and the pruning of
   worlds that go nowhere; induction first; counterexamples replayed.
   No symmetry broken. New file `casing/reach.fx` beside `model.fx`
   (which is 2,100 lines), `model.fx` exporting `form`, `static-mats`,
   `state-mats` and `setup`'s body as a procedure.
   - Done when: the tests below pass, and `--check-all-steps` (below)
     agrees on every temporal test model.
2. **Symmetry, at the first worlds only.** `break-symmetry!`'s
   lex-leader over the statics and the first state, under `init`. Every
   first world has a symmetric one that is searched, and what is reached
   from a world's image is the image of what is reached from it, so the
   verdict is the same and the configurations far fewer (all graphs on 4
   nodes are 65,536; up to symmetry, 218). Sound as long as the property
   names no atom, which `break-symmetry!` already decides swap by swap.
   Not canonical worlds (TLC's symmetry sets): two symmetric worlds
   reached later are both kept.
   - Done when: the same verdicts with `--symmetry 0`, and the worlds
     counted on the ring model below drop as the configurations do.
3. **Liveness and fairness.** On the worlds and steps kept (those that
   go somewhere): `check (eventually p)` fails if a cycle is reached
   through worlds without `p`; `(always (implies p (eventually q)))`,
   if from a world with `p` a cycle is reached without `q`; `(always
   (eventually p))`, if a cycle without `p` is reached at all. Strongly
   connected components (Tarjan's), and a fairness fact `(always
   (eventually f))` asks of a component a world (or a step, if `f` has
   `prime`) where `f` holds. With symmetry of phase 2 only (first
   worlds), which liveness can keep.
   - Done when: `tests/light.cs`'s and `tests/time.cs`'s liveness
     commands agree with their bounded answers, and a model fair and
     unfair (below) differ as they should.
4. **If measured to matter.** Past operators by history relations added
   to the state; partial-order reduction from events whose `#:writes`
   are disjoint (the note's "An FX-style effect discipline" has the
   idea); a successor computed by evaluating an event of the form
   `prime r = e` rather than by a solve; the search stopped by a time
   limit (`attempt-within`, once the solver's state is in a region given
   it: `TODO.md`, alibi's item). Each only after a profile says where
   the time is.

## Tests

- **Against the bounded mode**, automatically: `casing --check-all-steps`
  runs each command both ways, the bounded one to 2·W + 1 steps (W the
  worlds found: a world is reached in fewer than W steps, and a cycle
  closes in W more), and fails if the verdicts differ. `run.sh` passes it
  for the small models, as it passes `--check-symmetry`.
- **New models** (`casing/tests/`):
  - `counter.cs`: a fault 20 steps in; `(steps 1 8)` finds none,
    `(steps all)` finds it.
  - `mutex.cs`: two processes and a lock; safe, and not inductive
    without help (the search runs); with the helping invariant, `by
    induction`.
  - `dead-end.cs`: a fault only in a world that goes nowhere: none
    found, and the count of such worlds said.
  - `ring.cs`: a token on a ring of up to 4 nodes, the ring static: the
    configurations, with and without symmetry.
  - `fair.cs` (phase 3): a request granted only under fairness.
  - `refused.cs`: each refusal's message.
- **Against Alloy**, by hand if at all: Alloy's `1.. steps` needs nuXmv
  or NuSMV beside its jar, which this machine has not. `xcheck.sh` could
  take it as an option; the bounded cross-check above is what guards the
  mode.

## What to measure, and what is expected

- Worlds a second. Each world costs a solve for each of its steps and
  one more: with combo's solver kept warm, some thousands a second on
  small models is the hope, to be measured; TLC does 10^5 to 10^6, by
  evaluating rather than solving. So this mode is for models of up to
  some 10^5 worlds, and induction for the rest.
- How often induction alone answers, on the test models.
- The clauses of `new`: one a world, each as long as a world has cells.
  At 10^5 worlds of 100 cells that is 10^7 literals the solver carries;
  alibi met the same cost enumerating answers (`TODO.md`, combo's last
  item). If it shows, the worlds seen are left to the table (successors
  found are looked up, and blocked only for their own world).

## Open, for the user

- **`(steps all)`** as the spelling, and `any steps` in what is said.
- **Worlds that go nowhere** follow Alloy (not in any trace, counted and
  said), not TLC (an error). A flag could make them an error.
- Whether `(steps all)` should become what a command of a model that
  changes does when it has the shape and no steps are said (today: 10).
  Not proposed: a verdict's cost would change under existing models.
