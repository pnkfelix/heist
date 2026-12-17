# alibi: answer set programming in FX-26

alibi is ratso (github.com/pnkfelix/ratso, the user's own: a Rust port
of clingo, the Potassco grounder and solver for Answer Set Programming)
ported to FX-26 (the user's request, 2026-11-28; the name chosen with
them: an answer set is a story that holds up). It reads a logic
program, grounds it, and writes its answer sets. **What is ported is
ratso's meaning, not clingo's spelling** (the user, 2026-11-28: "use
sexp-inspired syntax for alibi; it's just the semantics that you need to
preserve"): a program is written as s-expressions ("The notation",
below), and so are the atoms of an answer.

    bin/alibi [N] [-n N] [-c NAME=VALUE] [--project] [--text] [--as-clingo] FILE...
    bin/alibi --from-clingo FILE     a program in clingo's notation, in alibi's
    bin/alibi --web ...              the same, in a browser's console (front)

N answer sets (0: all; 1 unless said). With something to minimize, each
answer costs less than the one before, down to the least. `--text`
writes the ground program and solves nothing. What it writes is laid
out as clingo and ratso lay it out (`Answer: 1`, `SATISFIABLE`,
`Models : 4`), with the atoms in alibi's notation, `(at ann 1)`;
`--as-clingo` writes them as clingo does, `at(ann,1)`. The exit status is
clingo's: 10 an answer set (30: and no more, or the least), 20 none, 65
the program was not understood or is refused.

**The original** is ratso at 89fda00e81, fetched from GitHub and built
in a scratch directory (not the checkout beside Heist). clingo itself
is not on this machine: what alibi is checked against is ratso (which
its own tests check against clingo).

## What "ported" is held to

For every program of ratso's own tests and examples: the same answer
sets (as sets: which is found first is the SAT solver's choice, and
combo is not batsat), the same number of them, the same verdict, the
same exit status; with something to minimize, the same least cost.
`alibi/tests/` holds those programs (ratso's 62 `tests/diff/cases`, its
19 examples, 5 puzzles, and 14 runs of its "engineering" examples:
several files, `-c`, includes): each `.lp` is ratso's file, the
`.alibi` beside it the same program in alibi's notation (made by
`--from-clingo`, comments kept; `run.sh --convert` makes them again),
and the `.out` what **ratso** wrote for the `.lp`. A test runs alibi on
the `.alibi` (with `--as-clingo`, so that atoms compare) against
ratso's `.out`. All 100 agree. `options/` holds eight more programs,
written here and checked against ratso in the same way (sixteen, with
`compiled`, `compiled-aggregates`, `by-value`, `incmode-by-value`, `indexed`, `rounds`, `incmode-kept` and `choice-pools`), for what ratso's own do not reach: `--project` (on `project`'s atoms, and on
what is shown), incremental mode's `imax`, `imin` and `istop`,
recursion through `count` and `sum`, and the two refusals. `own/` holds
eight tests of alibi alone, compared with what it wrote before, where
ratso has nothing to say: the notation's reader (the forms the converter
never writes, four errors, the once-only warning), `--text`, `-n`. In
all, with a host program of the library ("As a library"), 125; they are `alibi::` in the suite (`cargo nextest run alibi::`,
half a second).

It is not a transcription. ratso is 7,700 lines of Rust; alibi is 2,800
of FX-26, written to ratso's design where that is the solver's, and to
a simpler plan where it is the grounder's. ratso's source was read for
what is subtle (the normal forms, what is refused, the output).

## The parts

| ratso | alibi | what |
|---|---|---|
| `symbol.rs` | `symbol.fx` | ground symbols, interned (a symbol is an int); clingo's order and printing |
| `lexer.rs`, `grammar.lalrpop` | `read.fx` | alibi's notation read to a tree of plain nodes (kind, string, number, parts); and clingo's notation read to the same tree (a lexer and a recursive-descent parser; ratso's is LALRPOP's), only for `--from-clingo`, which writes the tree in alibi's |
| `ground.rs` | `ground.fx` | the grounder |
| `gprogram.rs` | in `ground.fx` | the ground program: rules, aggregates, costs, what is shown |
| `solve.rs` (on batsat) | `solve.fx` (on combo's `sat.fx`) | completion, aggregates, unfounded sets, enumeration, optimization |
| `main.rs` | `main.fx` | the command line; output as clingo's; `#include`; incremental mode |
| `control.rs` | `control.fx` | alibi as a library, for a program that grounds and solves in steps of its own ("As a library", below); what an answer shows |

State is in region `@al` (symbols, the ground program) and combo's
`@cb` (the solver, and the program as the unfounded check needs it: the
check runs inside the SAT solver, which knows only `@cb`).

## As a library

`alibi/control.fx` is ratso's `Control` (clingo's object of that name)
as FX-26 procedures: a host program adds program text in parts, makes a
part ground when it chooses, says what the external atoms are, and
solves, again and again.

| procedure | what |
|---|---|
| `(control-reset! consts)` | a new, empty program; `consts`: `name=value` texts, over the program's own |
| `(control-add! part params text)` | text in alibi's notation added to a part; `(program step t)` within it changes the part, as in a file. An `outcome` |
| `(control-add-statements! nodes)` | statements already read (a file's, with its includes) |
| `(control-ground! part args)` | that part made ground, its parameters the terms `args`, against all that is ground. An `outcome` |
| `(control-assign-external! t v)` | the external atom that is term `t` is, from now: `#:not-so`, `#:so` or `#:either` |
| `(control-release-external! t)` | it is external no more, for good |
| `(control-solve!)` | ready to answer for what is ground and assigned now. An `outcome` |
| `(control-next!)` | the next answer set (`#:answer` atoms), or `#:none` |
| `(control-each-answer! most f)` | `control-solve!`, then `f` of each answer (at most `most`; 0: all): `f` the host's, of any effect |
| `(control-more?)` | whether there may be another |
| `(control-const name)` | a constant's value, if it has one |
| `(term-number n)`, `(term-name s)`, `(term-apply s terms)`, `(term-text t clingo?)`, `(atom-term a)` | terms made and written; an atom's term |
| `(answer-shown atoms clingo?)` | what an answer shows, written |

**What the types are for** (2026-11-29: the user asked whether the
interface used the language; at first it did not: terms and atoms were
numbers, a refusal an empty text or not, an external's value 0, 1
or 2).

- **A `term` and an `atom` are types of their own**
  (`define-generative`, over the grounder's numbers; only `control.fx`
  makes them and takes them apart). The checker refuses a number where
  a term is wanted (`a m-control..term is expected here, and this is a
  int`), an atom where a term is, and a term of one program given to
  another (`... and this is a n-control..term`: the type is the
  making's). The grounder and the solver inside are as they were:
  numbers, which they add and index by.
- **What can go wrong is a sum** (`outcome`: `#:done`, or `#:refused`
  and why), as `truth` and `answer` are: a host cannot test a text for
  emptiness and forget to, nor pass 3 for an external's value.
- **`control-each-answer!` is `poly` over an effect:** the host's
  procedure may have any, and the call has the library's and that. In
  the host program it counts answers in the host's own region, and
  leaves at the fifth by a continuation of the host's
  (`abort-current-continuation` to a prompt of its own; the answers are
  all there when asked again).
- **The host says the library's effect by its name**, `(select
  m-control control-eff)`: not the regions, the clock and `stage`,
  which the first host program listed. It is not masked: the state is
  the modules', and lasts from call to call, so its regions are in
  every caller's effect, under that name.
- **Two programs at once** are two makings of the modules: a module
  file is a procedure that makes a module, and each making has state
  of its own. The host program holds two and asks them in turn.

**Stopping a search from outside: found, and not yet possible here.**
FX-26's `(attempt-within ms e on-failure on-timeout)` runs `e` and
stops it when its time is up. Its body must be *cancellable*: stopped
half way, it must have done nothing another could see. A stand-in
search whose state is in a region of its own (a `letrena`) is stopped
(`own state: finished 1000, stopped -2`); one whose state is a global
region's is refused: "an `attempt`'s body may be stopped half way, so
it must do nothing another could see, and this one has (write
@solver)". alibi's state is of that second kind (`@al`, `@cb`, named in
its files), so a solve cannot be an `attempt`'s body, nor a branch of a
`race` (two solvers, the first to answer) or of a `par`. What would
make it one: the five files, and combo's `sat.fx`, taking their region
as a parameter (`module-parameters ((r region))`), so that a host makes
a solver in a region of its own within the `attempt`. Not done: it is
every type in six files.

`alibi/tests/control/host.fx` is a host: it loads the five modules and
does ratso's own five tests of its `Control` (`tests/control_api.rs`:
parts with parameters; an external not so, so, either, released; the
pattern of incremental mode; that what is ground is not made ground
again; a constant given), with what ratso's tests expect, and then
the uses above; 23 cases. It is in the suite
(`alibi::control/host.fx`). alibi's own incremental mode is the other
client (`main.fx`, `run-incmode`), so its six tests are of this too.

As clingo and ratso: a part made ground is not made ground again when
later parts add atoms; an external atom assigned nothing is not so; one
released stays so whatever is assigned or declared after. Not as ratso:

- **The solver is kept** from one `control-solve!` to the next when
  what was added changes nothing it was made of ("Departures",
  incremental mode); ratso makes its solver again at each solve. A
  released external with no rule is said not to be so, once, in the
  solver kept.
- **One part a call.** ratso's `ground` takes several parts at once and
  orders their rules together; here each call is one part, in the order
  the host calls.

## What of FX-26 it uses

Beside the library's types ("As a library"), and Fixpt's `stage`
("Measured", steps 3, 9 and 11), tried on 2026-11-29 on the user's
asking for the language's own features to be used
(`.claude/skills/fx26-features/`):

- **`quasiquote` in the code generator.** `body-code` makes FX-26 code
  as data; it had spelled each piece with `list` and `cons`:
  `(the datum (list 'if (list '< f 0) no (k f)))`. Each is now the code
  it makes, with holes: `` (the datum `(if (< ,f 0) ,no ,(k f))) ``; 61
  forms, rewritten by a small program (`,@` for a list spliced in). The
  generated code of four programs, 46,618 characters, is the same
  character for character, and the ground text of all the suite's.
- **A region that ends, `letrena`.** The solver's search for atoms on
  cycles (`on-cycles`, Tarjan's) keeps five arrays and cells while it
  runs; they are in an arena of its own, gone when it returns, and its
  type no longer says anything of them: `(subr (maxeff spin (read @cb)
  (write @cb) (alloc @cb)) …)`, where it had the whole of the solver's
  effect, the clock and the globals with it. No difference in time
  (0.153 s and 0.154 s on Hanoi's 32 calls); what is gained is the type.
- **A union told apart by a test, `oneof`.** "A rule's code, or none"
  was a list of one procedure or of none, in four places; it is
  `(oneof false rulefn)`, a procedure or `#f`, and `(procedure? f)`
  says which, the branch after it having `f` a procedure. The first
  `oneof` in a Heist program's own types. A union's members need known
  shapes, so "a term or none" of the library's abstract `term` cannot
  be one, and stays a sum.
- **`allof`, one procedure with several types: no use found here.**
  It is for one body over several sorts of one tree, each sort a
  sub-sum, the result keeping the sort (Herman and Wand's `swap`).
  alibi's tree is one product with a kind's number in it, read.fx's
  `node`, so there are no sorts for a procedure to have several types
  over. A reader whose tree is a sum for each sort (term, literal,
  statement) would have, and `vars-of`, `with-constants` and `prepared`
  would each be one such procedure; that is read.fx and most of
  ground.fx written again, and is noted, not done.
- **`attempt-within`, `race`, `par`:** "As a library", above: found,
  and what stands between.
- **Macros.** Two of `syntax-rules`, with signatures, for the two
  loops alibi writes most: `(do-each E (l T list) body)`, `body` at
  each place of a list, and `(map-each E (l T list) R body)`, the list
  of `body`'s values (`kit/macros.fx`; each is a `loop` with nothing to
  name and no step to forget). A small program found the 76 loops of
  alibi's 427 that are exactly those and rewrote them: 6,052 characters
  less, for some 1,400 of definitions and their descriptions, which is
  Heist's rule for a macro (`docs/macros.md`). The macros are hygienic
  (a caller's own `go` is not the macro's), the ground text of every
  test program is what it was, and so are the times. Two things did
  not work, and are in `docs/fx26-surprises.md` (entries 10 and 30): a
  signature cannot yet say a binder is in scope of each of several
  bodies, so each macro takes one; and a procedural macro that would check an alibi program's
  text when its host is compiled (alibi's reader run at expansion)
  stopped at loading the reader at phase 1.

## The notation

A program is a sequence of s-expressions. `;` begins a comment; `#| |#`
is one too. As in FX-26, **a bare name is a variable and a keyword
stands for itself**: `x` is a variable, `#:ann` the constant ann (the
user, 2026-11-28). `_` is the variable nobody names. A predicate or
function is the head of a list, `(at #:ann 1)`; an atom of no arguments
is `(rain)`.

| | alibi | clingo |
|---|---|---|
| a fact | `(at #:ann 1)`, `(rain)` | `at(ann,1).` `rain.` |
| a rule | `(:- (wet x) (out x) (rain))` | `wet(X) :- out(X), rain.` |
| a constraint | `(never (at #:ann t) (at #:bob t))` | `:- at(ann,T), at(bob,T).` |
| not, twice not | `(not (p x))`, `(not (not (p x)))` | `not p(X)`, `not not p(X)` |
| classical negation | `(- (p 1))` | `-p(1)` |
| a comparison | `(< x y)`, `(<= 1 x 9)`, `(chain 1 < x <= 9)` | `X < Y`, `1 <= X <= 9`, `1 < X <= 9` |
| arithmetic | `(+ x 1)` `(- x)` `(* 2 x)` `(/ x 2)` `(mod x 2)` `(** 2 x)` `(abs x)` | `X+1` `-X` `2*X` `X/2` `X\2` `2**X` `\|X\|` |
| bits | `(bitand x 1)` `(bitor ..)` `(bitxor ..)` `(bitnot x)` | `X&1` `?` `^` `~X` |
| an interval, a pool | `(n (.. 1 5))`, `(guest (each #:ann #:bob))` | `n(1..5).` `guest(ann;bob).` |
| a tuple, a string | `[1 #:a]`, `"text"` | `(1,a)`, `"text"` |
| the least, the greatest | `#inf`, `#sup` | `#inf`, `#sup` |
| a disjunction | `(or (a) (b))`, `(:- (or (a) (b)) (c))` | `a ; b.` `a ; b :- c.` |
| a choice | `(choose (a) (b))`, `(choose (for (in x) (item x)))` | `{a;b}.` `{ in(X) : item(X) }.` |
| a choice with bounds | `(<= 1 (choose (for (at g t) (table t))) 1)`, `(= (choose (a) (b) (c)) 2)` | `1 { at(G,T) : table(T) } 1.` `{a;b;c} = 2.` |
| a conditional literal | `(:- (all) (for (s x) (n x)))` | `all :- s(X) : n(X).` |
| an aggregate | `(>= (count (for [x] (p x))) 2)`, `(= n (sum (for [w i] (pick i) (cost i w))))` | `#count{ X : p(X) } >= 2`, `N = #sum{ W,I : pick(I), cost(I,W) }` |
| ... over a set of literals | `(<= 2 (count (a) (b) (for (c x) (d x))))` | `2 { a; b; c(X) : d(X) }` |
| a head aggregate | `(= (count (for [x] (q x) (p x))) 2)` | `#count { X : q(X) : p(X) } = 2.` |
| what costs | `(minimize (for [w i] (pick i) (cost i w)))`, `(maximize ...)`, weight `(@ 3 2)` at priority 2 | `#minimize{ W,I : pick(I), cost(I,W) }.` `:~ a. [3@2]` |
| a constant | `(const n 8)`, then `(row (.. 1 n))` | `#const n = 8.` `row(1..n).` |
| what is shown | `(show at 2)`, `(show (- p) 1)`, `(show)`, `(show-term (seat g) (at g 1))` | `#show at/2.` `#show -p/1.` `#show.` `#show seat(G) : at(G,1).` |
| an external atom | `(external (query t) (step t))` | `#external query(T) : step(T).` |
| another file | `(include "team.alibi")`, `(include incmode)` | `#include "team.lp".` `#include <incmode>.` |
| a program part | `(program step t)` | `#program step(t).` |
| projection | `(project at 2)` | `#project at/2.` |
| true, false | `#true`, `#false` | `#true`, `#false` |

The aggregates are `count`, `sum`, `sum+`, `min`, `max` (plain names:
a leading `#` is kept for what a Scheme reader would call a token of its
own: `#:name`, `#true`, `#false`, `#inf`, `#sup`). An aggregate is one
side of a comparison, with at most one bound before it and one after. In
`(for A B ...)`, B ... is the condition: of a tuple `[t ...]` in an
aggregate, of a literal in a choice, a disjunction or a body. `(+ ...)`
and `(* ...)` take any number of terms. Weak constraints are `minimize`
of one element (the same thing).

**Constants.** `(const n 8)` (or `-c n=8`, or a part's parameter) gives
the name `n` a value: from then the bare `n` is that value, not a
variable. It gives `#:n` the value too. That is ratso's meaning, kept:
there a constant is any name given a value, in whatever file or on the
command line, and a name given none is itself (ratso's `roster.lp` rests
on it: `captain` is a plain name until `-c captain=ann`).

**A variable that is in a statement once** gets a warning (the
statement, the name, "a constant is #:name; `_` if any value will do"):
with bare names variables, a constant written without its `#:` is a
variable that matches anything, silently.

The words that begin a form (`not`, `for`, `each`, `or`, `choose`,
`never`, `show`, `mod`, `abs`, `count`, `sum`, `min`, `max`, ...) cannot
begin an atom or a function; one of that name is `(call abs x)`.

**An answer's atoms** are written the same way: `(at #:ann 2) (rain)`.

Why this shape: a statement is a list, so a rule needs no terminator and
no precedence; bounds are ordinary comparisons, so clingo's `1 { ... }
2`, `{...} = 1` and `N = #count{...}` are one form; `for` is the one way
to say "where"; and names mean what they mean in the language alibi is
written in.

**Not compared with ratso:** the reader of this notation has no
original. It is checked by the 100 programs converted to it giving
ratso's answers, and by hand on forms the converter never writes (`(+ 1
2 3)`, a few errors).

## The grounder

- **Pools** are expanded when a rule is read: one in a head makes
  several rules, one in a body several literals. A chain `a < b < c` is
  a literal for each link (under `not`, kept whole). `not p(X,_)` is
  `not aux(X)` with `aux(X) :- p(X,_)`.
- **A rule is instantiated** by joining its body's positive literals
  with the atoms derived so far. A test (a comparison, `not a`) is done
  as soon as its variables have values; `X = term` gives X a value (and
  `X+1 = term`, `f(X) = term`: what can be solved for); aggregates and
  conditional literals are last.
- **Predicates are taken in the order of what they need** (Tarjan's
  components of "a head's predicate needs every predicate its rule
  names"). A component's rules are instantiated again and again until a
  round derives no new atom; then its predicates are *finished*. Of a
  finished predicate everything is known that grounding can know: `not
  a` is dropped if `a` was never derived and fails if `a` is a fact; an
  aggregate over it is decided if its elements decide it; a conditional
  literal's instances go into the body itself. That is gringo's and
  ratso's exactness, and it is what keeps `tests/34_reccond.lp` (clingo's
  own example) finite: without it the over-approximation derives a new
  step forever.
- **Inside a component** (recursion through an aggregate or a
  condition) a rule is instantiated before all atoms are known. So what
  ranges over atoms there is a *definition* kept by a made-up atom, to
  which later rounds add, never a list fixed in a rule: an aggregate's
  elements (shared by every atom made for the same aggregate, so that a
  value thought possible early still gets the elements found late), a
  conditional literal's instances (a rule written at the end), a
  choice's bounds. A `count` or `sum+` there is decided as soon as its
  certain elements are enough, and skipped for the round while it
  cannot yet hold (its rule is instantiated again when atoms are
  derived).
- **A choice's bounds and a head aggregate** are the choice rules plus
  a constraint `:- body, not AGG`, as ratso has them.
- **A disjunction's head**: `not a` in it is `not not a` in the body; a
  comparison that holds drops the rule, one that does not is left out;
  intervals multiply out (`r(1..2) ; s(3..4)` is four rules).
- **Costs** (`minimize`, `maximize`), **`show-term`** and
  **`external`** are grounded as rules with a head that stands for the
  statement.
- **Program parts** (`(program step t)`): `ground-part!` grounds one
  part with its parameters as constants, on top of what is.

Made-up atoms' names begin `#` (`(#agg3 1)`, `#all5`, `(#p2 a)`), which no
program can write; they are never shown.

**A rule's body may be compiled** (FX-26 code made from it and given to
Fixpt's `stage`: "Measured", below, says when and what it gains). What
it does is what `join` does.

**Rounds.** A component's first round instantiates each of its rules
whole. A later round finds only what the round before made possible
(semi-naive, as ratso does): a rule can hold anew only with a new atom
of the component among its body's positive literals, so for each such
literal the rule is instantiated from that literal's new atoms, the
other literals ranging over all. What two of those both find is written
once: a rule's body is kept in one order (its literals' numbers'), so
that it is known whichever literal it was found from. An atom derived
earlier that is now found to be a fact counts as new, so that rules with
it are written again without it. This is for rules whose head is plain
atoms and whose body is atoms and comparisons; a rule with an aggregate,
a conditional literal or a choice ranges over atoms and is instantiated
whole in every round, as before. Compiled bodies have a variant for
each such literal, compiled in the same `stage`.

**Simpler than ratso:** what has been written is found by a string of
its numbers.

**Indexes.** A literal some of whose arguments have values by then (a
variable an earlier literal gave one, a number, a name) is tried with
the atoms that could match, not with all of its predicate: an index of
the predicate by those arguments (`index`: a hash of them to a list of
atoms), made at the first such literal and added to as atoms are
derived. A list may hold atoms of other arguments, so each atom is still
matched as before; and each list is in the predicate's own order, so
that the ground program is written in the order it was without. Both
`join` and the compiled code use them, and a second kind as well: an
index by a number worked out from the arguments ("Measured", step 12).

## The solver

As ratso: Clark's completion as clauses (each rule body a variable;
`atom -> one of its supports`; for a disjunction the support of a head
is the body with the other heads false), and an **unfounded-set check
in the SAT solver's theory hook** when every variable is assigned, only
over atoms on a positive cycle (Tarjan again). The unfounded set found
gives a loop formula as a conflict clause. combo's `sat.fx` already had
the hook (its SMT theories use it); one procedure of it was un-hidden
(`sat-lit-true?`).

- **Aggregates**: a tuple counts when one of its conditions holds.
  `count`, `sum`, `sum+` are a pseudo-Boolean sum: "the items from i
  on sum to at least b" is a variable for each (i, b) that is reached
  (negative weights by counting the item's absence). `min`, `max`:
  "the value is w" for each weight, "none counts" for `#sup`/`#inf`.
- **Optimization**: after an answer, a clause that the cost is less (by
  priority, the greatest first), until none is: the last is the least.
- **Enumeration**: after an answer, a clause that some atom differs
  (`--project`: some atom of `project`, or of what is shown).

## Departures from ratso

- **The notation** (above), and atoms written in it. `--as-clingo` and
  `--from-clingo` are the bridges.

- **Recursion through an aggregate.** ratso's solver refuses an
  aggregate on a positive cycle (its grounder rewrites the monotone ones
  it can). alibi's unfounded check takes an aggregate that only grows
  with its elements (`count`, `sum` of weights not negative, no `!=`):
  it is founded when its founded elements are enough, and the loop
  formula names the conditions that could support it from outside. The
  others on a cycle are refused, as ratso refuses them (with other
  words). Checked by hand on company controls and two small loops
  (same answers as ratso, which takes them by its rewriting).
- **Incremental mode** keeps the ground program and the solver, and
  adds each step to both, as clingo and ratso do (since 2026-11-29:
  before, each step made the whole program ground again and a new
  solver of it; "Measured", steps 7 and 8). What a step's parts made is
  added to the solver kept when it changes nothing made before: no rule
  for an atom there was, no more elements for an aggregate there was,
  no atom there was newly on a cycle or newly external, nothing to
  minimize. When it does (clingo forbids most of that; alibi and ratso
  take it), the solver is made anew of the whole program, as before. In
  a kept solver `query(t)` and any external atom without a rule is an
  assumption of each solving, not a clause; and the clauses "not this
  answer again" carry a literal of their step, assumed during it and
  false after, so that a later step may find those answers again.
- **A head's variable that the body gives no value** (`(:- (q x y) (p
  x))`) is refused as unsafe, as clingo refuses it. ratso drops the rule
  and says so in a note. (Before the tests in `own/`, alibi dropped it
  and said nothing.)
- **Numbers are unbounded** (clingo's and ratso's are 32-bit): nothing
  wraps.
- **Aggregates in heads:** alibi takes `#sum`, `#min` and `#max` there;
  ratso only `#count` ("not supported yet"). Not checked against
  anything but alibi's own reading of them.
- **Recursion through a sum with a negative weight** (`q :- #sum { X :
  p(X) } >= 1. p(-2) :- q.` with `p(1)`): alibi refuses it (the sum can
  shrink); ratso answers `p(-2) p(1)`, without `q`, which does not look
  like an answer set (not checked with clingo).
- **A pool in a choice's bound** (`(1;2) { a(X) : q(X) }.`): alibi makes
  a choice for each (so both bounds hold); ratso says the bound is
  undefined and drops it (the choice has none). Not looked into which
  clingo does.
- **A fault found and mended, 2026-11-29:** a pool in a choice's
  *element* made several choices, each with the bounds, where it is
  several elements of one choice: `1 { a(1;2) ; b } 1` had the answer
  `a(1) a(2)`, and not `a(1)` and `a(2)` apart. None of ratso's 100
  programs has one; found by trying, when asked what the gaps were.
  `options/choice-pools` is the test.
- **No warnings** ("unconditionally violated constraint", a weight that
  is not a number): the answers are the same without them.
- **`--text`** writes alibi's ground program in alibi's notation, with
  `(<=> atom aggregate)` for each made-up atom of an aggregate; the
  program is close to ratso's (the same simplifications, mostly) but not
  compared with it.
- Not ratso's options `--progress`, `--profile`, `-v`.

## Measured (2026-11-28, this machine)

| | alibi | alibi, `--no-compile` | ratso |
|---|---|---|---|
| start to finish, a small program | 57 ms (48 of them before `main`: the heap dump's resume) | the same | 5 ms |
| 8 queens, all 92 | 85 ms | 83 ms | 13 ms |
| 10 queens, all 724 | 0.87 s (grounding 0.02) | 0.85 s | 0.26 s |
| 20 queens, one: grounding | 0.06 s | 0.20 s | 0.04 s |
| 30 queens, one: grounding | 0.18 s | 0.97 s | 0.21 s |
| 60 queens, one: grounding | 2.2 s (0.25 s after steps 4 to 12, a day later) | 15.3 s | 3.4 s |
| paths in a graph of 200 nodes: grounding (after steps 4 and 5; 0.06 s after step 9) | 0.13 s | 0.12 s | 0.03 s |
| Towers of Hanoi, incremental, 16 calls | 205 ms (never compiled); 70 ms after steps 7 and 8, of which 26 are alibi's own | | 15 ms |

**Grounding** was ten times ratso's (30 queens: 2.07 s against 0.21 s),
and is now ratso's, or less. Three steps, each from a profile
(`FIXPT_PERF_MAP=1 perf record`):

1. The grounder was comparing strings: a node's kind (`"var"`, `"fun"`)
   at every look, a variable's name at every lookup of its value, an
   operator's name at every `+`. Kinds, operators and comparisons are
   numbers too (`kind-code`; a rule's variables are numbered when it is
   read: `prepared`). 2.07 s to 1.58 s.
2. A body's literals are put in order once per rule (`ordered`), not
   chosen again at every step of every instantiation; and the symbols of
   small numbers are kept in a table, not found by their text. To 1.04 s.
3. **A rule's body is FX-26 code**, compiled by Fixpt's `stage` (the
   user's suggestion; ground.fx, "bodies as code"). What was left after
   2 was spread evenly over an interpreter: `join` walks the rule's tree
   for every way the body might hold, asking each node what it is. The
   code is a loop for each atom, the rule's variables its locals, the
   tests plain comparisons of numbers. To 0.18 s; at 60 queens, seven
   times faster than without, and faster than ratso.

   - It was made, at first, for bodies of atoms, `not` atoms,
     comparisons and arithmetic with one value each, and called back
     for the head with the variables' values. (Since then: plain heads,
     step 9; aggregates, conditional literals and choices, step 11.) A
     body with an interval, or `X+1 = t` to be solved for X, is
     `join`'s, as before.
   - A compiling costs some 17 ms whatever it compiles, so all of a
     part's bodies are compiled at once, and only when a rule is about
     to be much work (its positive literals have 20,000 ways or more to
     be chosen between them); never in incremental mode, whose steps'
     parts are small. `--compile` and `--no-compile` say
     always and never.
   - Checked: all the tests against ratso pass with `--compile` and with
     `--no-compile` (`ALIBI_FLAGS=--compile alibi/tests/run.sh`, by
     hand: the suite's programs are small and compile nothing unless
     told to), and `options/compiled` is in the suite with `--compile`.
   - A first trial (a loop in a loop, 9 million steps) ran at 3.6 ns a
     step where `join` took 400 a pair; the real code is some 60 ns a
     pair, since each atom's arguments are still read from the symbols'
     tables.

4. **Indexes by the arguments that have values** (2026-11-29; "The
   grounder"). Measured that day against the same build with the index
   switched off, grounding only:

   | | compiled: off | on | `--no-compile`: off | on | ratso |
   |---|---|---|---|---|---|
   | 30 queens | 0.215 s | 0.203 s | 1.35 s | 1.23 s | 0.21 s |
   | 60 queens | 2.87 s | 2.68 s | 21.3 s | 19.6 s | 3.4 s |
   | paths in a graph of 200 nodes, 394 edges | 4.31 s | 2.13 s | 21.4 s | 2.43 s | 0.03 s |
   | colouring that graph (`edge(X,Y), col(X,C), col(Y,C)`) | 0.038 s | 0.035 s | 0.048 s | 0.015 s | 0.003 s |

   - Queens gains little: only "same column" has an argument to index
     by, and it was the cheap rule. The two diagonal rules join on
     `R1-C1 = R2-C2`, which no argument holds, and still try every pair
     (the profile at 60: reading the four numbers out of the symbols'
     tables for each pair, `sym-num?` and `sym-num-value`, 17%).
   - A join on a shared variable gains much: nine times, interpreted.
     With it the interpreter is within a fifth of the compiled code on
     such rules, which says the rest is not the join.
   - The rest, on paths, is the rounds: each of some 30 rounds tries
     every path again with its edges, where ratso tries only the paths
     the last round found. That is the factor of 70 left.
   - Whether a rule is worth compiling is still guessed from the sizes
     of its predicates, an indexed literal counted as the square root of
     its predicate. That guess is too high for the colouring rule (it
     compiles, 17 ms, to save nothing: 0.035 s where the interpreter
     takes 0.015).

   (The day's compiled figures without the index are some 15% above
   those of the table at the top, taken the day before: placement, or
   the machine. The comparison here is within one day.)

5. **Rounds from what the last round derived** (2026-11-29; "The
   grounder", "Rounds"). Grounding only:

   | | before | after | `--no-compile`, after | ratso |
   |---|---|---|---|---|
   | paths, 200 nodes (19,900 paths) | 2.13 s | 0.13 s | 0.12 s | 0.03 s |
   | paths, 400 nodes | | 0.51 s | 0.54 s | 0.13 s |
   | 30 queens | 0.203 s | 0.212 s | 1.23 s | 0.21 s |
   | Towers of Hanoi, incremental | 205 ms in all | 184 ms | | 15 ms |

   - Sixteen times on paths; four times ratso's is what is left there.
     Compiled and interpreted are now the same on it: the join is no
     longer where the time goes.
   - Nothing for queens (no recursion), nor for incremental mode, which
     grounds the whole program again at each step.
   - A gain that was not looked for: with bodies kept in one order,
     `:- queen(1,1), queen(2,1)` and `:- queen(2,1), queen(1,1)` are one
     rule. The ground program of 8 queens is 602 lines where it was
     1,106; map colouring 65 for 83.
   - Checked beyond the tests: each of the suite's 95 programs made
     ground by the build before and by this one, compiled and
     interpreted, gives the same set of rules (bodies compared as
     sets). `options/rounds` is the test: two literals of one component
     in a rule, predicates that need each other, a literal with no
     variable, an atom that becomes a fact in a later round, and rules
     done whole among those that are not.
6. **A variable's number read once** (2026-11-29). In compiled code a
   variable used in arithmetic or a comparison has, beside its symbol,
   whether that is a number and the number, worked out where the
   variable gets its value and not at each use; and `=` and `!=` of two
   symbols are a comparison of their numbers as symbols (the same
   symbol is the same term), not a call. Grounding 30 queens 0.212 s to
   0.179 s; 60 queens 2.50 s to 1.90 s (ratso 3.4 s). The ground text
   of each of the 95 programs, compiled, is what it was.

   What is left at 60 queens is still the pairs: each diagonal rule
   tries all 13 million, and for each reads the inner atom's symbol,
   its arguments and their two numbers (some 1.2 of the 1.9 s by the
   profile). Only an index by the computed value (`R2-C2`) would remove
   that, perhaps to 0.7 s. (Left at the time, as serving few programs;
   done in step 12, where it gave more than that.)
7. **Incremental mode adds a step** (2026-11-29), and does not make
   the program ground again from its first part. The parts are made
   ground in the order they were before, so the ground program at each
   step is what it was. alibi's own time, the start aside:

   | | before | after | ratso |
   |---|---|---|---|
   | Hanoi, 4 disks, 16 calls | 139 ms | 72 ms | some 10 ms |
   | Hanoi, 5 disks, 32 calls | 1.23 s | 0.87 s | 0.13 s |

   Of the 72 ms: 11 making ground, 27 making the solver (`prepare!`, 16
   times, each of the whole program so far), and the rest solving: the
   solver's side, which step 8 takes up.

8. **Incremental mode keeps the solver** (2026-11-29; solve.fx,
   `solve-keep!`; "Departures", incremental mode). alibi's own time:

   | | step 7 | now | ratso |
   |---|---|---|---|
   | Hanoi, 4 disks, 16 calls | 72 ms | 26 ms | 11 ms |
   | Hanoi, 5 disks, 32 calls | 0.87 s | 0.16 s | 0.13 s |

   From the first to now, 5 disks: 1.23 s to 0.16 s. What the solver
   learned at a step is there at the next, and the 27 ms of making it
   16 times are the making of each step's part once. An atom's variable
   is no longer its number plus 2 (the solver makes others between one
   step's atoms and the next's): a table. Outside incremental mode
   nothing is different: the same variables, clauses and order of
   answers.

   Checked: the five incremental programs of the suite against ratso,
   all answers at each step (`options/incmode-kept` is new: a step that
   gives a rule to an atom there was, so that the solver is made anew,
   among steps that are added; p and a -p of an earlier step; a count;
   a cycle). By a counter put in for the check and taken out: Hanoi
   adds 15 of its 15 steps, `incmode-kept` 1 of its 3.

9. **Heads as code, and two tables** (2026-11-29). The profile of the
   paths program after step 5 was strings: every rule written was known
   by a string of its numbers, and every function symbol found by its
   text, written out each time. Grounding only:

   | | before | rules found by their numbers | and heads as code | `--no-compile` | ratso |
   |---|---|---|---|---|---|
   | paths, 400 nodes | 0.50 s | 0.36 s | 0.21 s | 0.39 s | 0.13 s |
   | 60 queens | 1.80 s | 1.34 s | 1.25 s | | 3.4 s |
   | 30 queens | 0.179 s | 0.116 s | 0.100 s | | 0.21 s |

   - A rule written is found in a hash table of rules by its heads' and
     body's numbers (`emit!`), not by a string made of them. This was
     the larger part, and is the interpreter's gain too.
   - A function symbol is found by its name and its arguments' numbers
     (symbol.fx, `sym-fun`); its text is written when it is new. Alone
     it moved nothing that could be measured.
   - A compiled rule whose head is one plain atom, or none (a
     constraint), writes the rule itself: the head's symbol is made
     from the variables by the code, and its predicate is found once
     for the rule, not from each symbol's name. Before, the code called
     back with a list of the variables' values, from which an
     environment was made and the head's tree walked. Other heads
     (choices, disjunctions, an interval in the head) are called back
     for, as before.

   Checked: for each of the suite's 97 programs, the ground text with
   `--compile` is the text with `--no-compile`, and is what the build
   before wrote.

10. **Predicates by number** (2026-11-29). A predicate was a string,
   `"path/2"`, found by comparing strings along a list, and made again
   (`string-append`) at each literal the interpreter tried. Now each
   has a number. Its key is an FX-26 symbol, found in a hash table by
   `symbol-name-hash` and compared by `symbol=?` (what it is, not its
   letters); a rule's atoms are given their predicates' numbers when
   the rule is read (`prepared`: in the node of the atom's arguments),
   and compiled code has them as constants.

   | grounding | before | after |
   |---|---|---|
   | paths, 400 nodes, `--no-compile` | 0.39 s | 0.35 s |
   | colouring, 200 nodes, `--no-compile` | 0.013 s | 0.008 s |
   | 60 queens (compiled) | 1.25 s | 1.17 s (not a difference: see below) |
   | paths, 400 nodes (compiled) | 0.21 s | 0.21 s |

   - **Not an `eqtable`:** FX-26's table by identity is of things that
     are made (a pair, a ref, an array, a cell); it takes a witness
     that the key's type has identity, and there is none for symbols.
     So the table is alibi's own, some twenty lines.
   - **Constants in the code.** A predicate's number (and an index's)
     is written into the generated code as a constant when the code is
     made, so the code looks nothing up when it starts.
   - **A wrong conclusion, withdrawn.** A first version had the code
     find each predicate once at its start and keep it in a local. With
     that, 60 queens took 1.65 s for 1.25, at every run, and this note
     said that a generated procedure holding one more value was a third
     slower. It is not so. Asked for a small benchmark of it, none
     showed it: the two versions of the generated code, alone, take the
     same time. In alibi, the slow version with one or two *unused*
     bindings added took 1.19 s. What was measured is where the staged
     code happened to be placed: the same datum staged twelve times in
     one process gives eleven copies at 150 ms and one at 210, every
     time (`docs/requests/fixpt-staged-code-speed.md`, with the
     benchmark). So compiled timings here that differ by less than
     some 40% between two versions of the generated code say nothing
     by themselves, 1.25 s and 1.17 s among them; steps 6 and 9 above
     were of that kind for queens (their profiles, and the paths
     program's larger factors, are what they rest on).
   - Checked: the ground text of each of the suite's 97 programs,
     compiled and not, is what the build before wrote.
   - Three string keys are left, each for one element and not one rule:
     an aggregate's element, a cost, a term shown.

11. **Aggregates, conditional literals and choices as code**
   (2026-11-29). A rule with any of them had been `join`'s whole.

   - What an aggregate or a conditional literal gathers and decides
     (the made-up atoms, the definitions that later rounds add to, the
     guards, whether it can be decided now) was taken out of `join`
     into procedures of its own (`agg-base!`, `agg-finish`,
     `cond-begin`, `cond-item`, `cond-end`), which `join` and the code
     both call: there is one account of it. This moved first, alone,
     and changed no ground text.
   - The code is the loops: an element's condition, a conditional
     literal's, a choice element's are bodies within the body, made by
     the same generator with another ending (add the element; say the
     instance; derive the atom). The code gives the procedures the
     variables' values as a list where they need them, once for each
     instance of the literal, not for each atom tried.
   - `X = #count{...}` is code too: `agg-finish` calls the code back
     with each value. A choice's head is: its elements' atoms are
     derived, and its choice rules and its bounds written, by three
     small procedures (`rt-choice-atom`, `-add`, `-end`) that do what
     `choice-head` does.

   Grounding and writing the program (`--text`), with the start:

   | | compiled | `--no-compile` | ratso |
   |---|---|---|---|
   | counts, a sum and a conditional literal over a graph of 160 nodes | 0.65 s | 1.18 s | 0.27 s |
   | two choices over a graph of 600 nodes | 0.42 s | 0.70 s | 0.22 s |

   Less than the factor for plain bodies, and the profile says why:
   what is left is the procedures, not the loops. Each instance of an
   aggregate makes two made-up atoms by name (`sym-fun`, 11% of the
   run) and each element is still known by a string.

   Checked: `options/compiled-aggregates` (with `--compile`, against
   ratso; 114 answers) has each form; all the tests pass with
   `--compile`; and for each of the suite's 98 programs the ground text
   with `--compile` is the text with `--no-compile`, and for the 97
   there were, what the build before wrote. One fault was found so, in
   two programs: a variable met only in a choice's condition was used
   as a number without its number having been read.

12. **An index by a number worked out from the arguments**
   (2026-11-29; "The grounder", "Indexes"). Where a literal after an
   atom says `known = expr`, `expr` sums, differences and products of
   numbers and of that atom's variables alone, and no argument of the
   atom has a value to index by, the atom's predicate is indexed by
   `expr`'s value, and the code tries only the atoms whose value hashes
   as `known` does. Queens' diagonals are such: `R1-C1 = R2-C2`.

   | grounding | before | after | `--no-compile` | ratso |
   |---|---|---|---|---|
   | 30 queens | 0.100 s | 0.042 s | 1.26 s | 0.26 s |
   | 60 queens | 1.17 s | 0.25 s | | 4.1 s |
   | 100 queens | | 1.4 s | | 31 s |

   - Each diagonal rule tried every pair of queens' places, 13 million
     at 60; now each place meets the 60 or so on its diagonal. What is
     left of a 60-queens run is the solving (0.58 of 0.83 s).
   - The index is made when the code is (one for the literal; not
     shared), kept up as atoms are derived, as the others are. An atom
     whose arguments give `expr` no value (one is not a number) is not
     in it: the literal could not hold of it.
   - The literal `known = expr` is still in the code and still tested:
     the index only says which atoms to try.
   - In compiled code only, at first: `join` tried every atom, and
     `--no-compile` was 30 times the compiled at 30 queens. Then for
     `join` too (the same day): which literal is such a join is one
     procedure's to say (`value-join`), asked by the code when it is
     made and by `join` at each atom with no argument to index by, and
     an index by the same expression of the same arguments is found,
     not made again. Interpreted, 30 queens ground in 0.084 s for
     1.26 s, 60 in 0.76 s; the paths and aggregates programs take what
     they took (0.36 s, 0.99 s), so the asking costs nothing seen.
   - Where it counts is incremental mode, which does not compile.
     Queens with a row placed at each step (`options/incmode-by-value`
     is it at 6 rows; each step's diagonal rules join its queen to
     those before): the whole run, with its solving, at 20, 40 and 60
     rows was 0.15 s, 2.17 s and 11.2 s, and is 0.042 s, 0.45 s and
     2.20 s; ratso 0.036 s, 0.50 s and 2.47 s. All 14,200 answers at
     12 rows, as ratso.
   - Not for `expr` with division, a remainder, a power, or a variable
     that has its value from elsewhere (`X1 + Y2 = X2 + Y1`, say).

   Checked: `options/by-value` (with `--compile`, against ratso):
   differences, sums, a product, what is known a variable, a number or
   an expression, arguments that are not numbers, a negative value, a
   predicate that grows while it is read so. The ground text of each
   of the suite's programs, compiled and not, is what it was; and at
   25 queens the compiled text is the interpreted.

**Solving** all 724 answers of 10 queens is three times ratso's, and it
is combo's propagation (`propagate!` 36%, `unfalse-pos` 11% of the run):
each answer adds a clause over every atom that is not a fact, some 100
literals, and 724 of those are what the solver then carries. clasp and
ratso do the same; batsat is faster at it than combo.

**Starting** is 48 of the 57 ms of a small run: Fixpt resuming the heap
dump, before alibi's first line.

## Not yet

- A condition in a disjunction's head (`(or (for (a x) (p x)) (b))`):
  refused, as ratso refuses it ("conditional literals in disjunctive
  heads are not supported yet"); clingo takes it.
- `@`-terms (external functions): not evaluated by either. alibi takes
  `@f(1)` as a function named `@f` and keeps the atom; ratso says the
  operation is undefined and drops the rule. (Tried 2026-11-29; this
  note had said alibi refuses them.)
- For a host program ("As a library"): parts made ground together in
  one call; assumptions other than externals; a search stopped from
  outside, or two raced (the modules' state in a region given them:
  "As a library").
- The tree as a sum for each sort, and `allof` over them ("What of
  FX-26 it uses").
- In the grounder: the index by a computed value (step 12) for more
  than sums, differences and products; rounds from what is new for
  rules with aggregates, conditional literals and choices (they are
  code now, but instantiated whole in every round); an aggregate's
  made-up atoms and elements found without writing their names
  (step 11); and a first round that does not try twice what its own
  rules derive.
- Disjunctions that are not head-cycle-free (ratso refuses them too).
- Enumerating all optimal answers (clingo's `--opt-mode=optN`): the
  descent to one optimum is what there is, in ratso too (it does not
  know the option).
- `--web` is the console every program has (`bin/heist-web`): the
  suite's `web::alibi` speaks the page's protocol to it (a run, and a
  run again with other files); it has not been looked at in a browser.

## How it went (what FX-26 needed)

- Nothing of Fixpt was changed. combo's solver served as it was.
- `stage` did what was hoped, at the first try that type-checked: code
  made as a datum from a rule, checked against a small module of what it
  may call (`rt`), compiled, and called like any procedure. Two things to
  know: the code names effects and types only through that module (an
  effect of the program's own, `g-eff`, had to be given a name in it);
  and the code is an expression of the type asked for, not a procedure
  that returns one.
- Two readers: clingo's notation by recursive descent in one `letrec`
  of 20 procedures over refs (460 lines), then alibi's own over
  s-expressions (320 lines, and no precedence, no lookahead, no
  terminators to get wrong). Both were easy to write and check; the cost was parentheses (every
  session of edits ended in counting them: a tool that says where a
  form's depth goes wrong, by indentation, would have saved an hour).
- `with`, `sum` and `stage` are words of FX-26: a `loop` named so fails
  with a message about something else. A parameter named `part` hid
  read.fx's `part` (the checker said "not a subroutine: string", which
  was enough).
- Module state: `ground.fx` and `solve.fx` each had to grow a `reset!`
  for incremental mode, since a module applied once is its state for
  good. Applying a module again at run time, for a fresh one, was not
  tried.
- The first grounder (no order of predicates, everything again until
  nothing new) passed 77 of 80 programs and was wrong in kind: two of
  the three failures were unsound answers from lists fixed too early,
  the third a grounding that never ends. Both came from instantiating
  a rule before its atoms were all known, and both are what gringo's
  design (components in order, and definitions that grow) is for.
