# ratfink: shakedown in FX-26, for Scheme and FX-26 programs

`ratfink/` is a port of shakedown (`~/Dev/LangPlay/shakedown`, at 80ed588),
a bounded model checker for Scheme written in R7RS Scheme for Larceny, to
FX-26. Like the CFA (`docs/cfa.md`), it is meant to check programs written
in either language: a core that knows neither, and a front end for each.
Like combo (`docs/combo.md`), it is used two ways:

- **as a program**, `bin/ratfink`, run as shakedown is run
  (`ratfink [--unwind N] [--split] … file …`), and as a server,
  `bin/ratfink --serve`;
- **as a library**: a program loads its module files, as `ratfink/ratfink.fx`
  does.

## Plan (2026-10-29)

1. **The Scheme front end and the core, as shakedown has them**, checked
   for exactness against shakedown: the same reports byte for byte, and the
   same SMT-LIB text sent to z3 (`SHAKEDOWN_SMT_LOG` against
   `RATFINK_SMT_LOG`), on shakedown's examples, the programs of its
   `test/check-test.scm`, and its corpus.
2. **`--solver combo`** in place of shakedown's `--solver lockpick`:
   combo's module files linked in (`smt.fx`'s interface). Done 2026-11-25
   ("The solver in this process", below).
3. **The FX-26 front end**: FX-26 text read with Fixpt's reader (as
   `cfa/fx26.fx` reads it), types erased, into the forms the core compiles.
4. **`--serve`**, as combo's and the CFA's servers.

## Design: what the port changes

- **One value type**, `rf-value` (core.fx), for the checked program's
  values and its text alike, as shakedown uses Larceny's values for both:
  concrete data, terms, symbol choices, unions, several values, closures,
  primitives, records, ports, tables.
- **Mutable slots are arrays.** A pair is an array of two slots (car,
  cdr), so that the store (`store!`, logs, the trail) treats frames,
  global cells, vectors, records' fields and pairs alike, as shakedown's
  `slot-ref` does.
- **Path aborts and errors are aborts to one prompt tag** (`rf-tag`, at
  region `@rk`); shakedown's `guard`s that restore state and raise again
  are prompts that restore and abort again.
- **Splits use composable continuations** where shakedown uses Larceny's
  re-entrant `call/cc`: a split captures the rest of the proof up to the
  proof's prompt, keeps it with its arms, and ends its path there. A loop
  (`finish-splits!`) then runs each arm and resumes the rest with its
  value, each under a fresh prompt. Two things this needs (both found
  2026-11-25, when proofs that split ran only their first path):
  - The proof's prompt has a tag of its own (`rf-split-tag`), not the
    signals' `rf-tag`. An arm runs under a catch of `rf-tag`, so with one
    tag a split inside an arm kept only the rest of the arm.
  - No arm runs where its split is, and no continuation is resumed inside
    another. A continuation captured there holds the frames under it too,
    and with each split in the rest of the one before, the continuations
    double in size at each: a proof with 24 did not end.
- **A comparison of choices that is false in every case stays a term**,
  as on shakedown, where `(cond ((combine-cases < a b)) (else (mk '< …)))`
  takes the answer `#f` for no answer. So a loop on `(< i n)`, with `n` a
  choice of 0 and 1, unwinds to its bound and its unwinding check is made.
  ratfink had folded these to false, and so made fewer checks.
- **Evaluation order.** Where shakedown's code makes terms, constants,
  aliases or temporaries in a `let`'s inits, ratfink makes them in the
  order Twobit does (right to left), as combo does, so that term ids,
  constant names and playback text are shakedown's.
- **The tables of terms are kit's** (`kit/tables.fx`, `htable`;
  2026-12-02): terms by operator and arguments, and the two tables of
  equalities pushed into an `ite`'s arms, whose keys are compared by
  walking them, with an effect. Until then `core.fx` had a table of its
  own for them (73 lines). The tables by a term's id are Fixpt's
  (`fx26:table.fx`), whose hash and equality are pure.

## The solver in this process (`ratfink/solver-combo.fx`)

`--solver combo` puts each check to combo (`docs/combo.md`) in ratfink's
own process, with no z3 and no SMT-LIB text. It is shakedown's
`(shakedown lockpick)`, which the first port left out: until 2026-11-25
the option was read and then failed, "no in-process solver linked in".

- **How it is linked.** `ratfink.fx` loads combo's module files up to
  `smt.fx`, makes `solver-combo.fx` from them, and gives its
  `start-combo` to `check.fx` (`set-combo-solver-maker!`). To `check.fx`
  it is a `solver` record, as z3's is.
- **Translation.** Each of ratfink's terms is made into combo's once,
  iteratively over the DAG, and kept while the solver is. An index
  constant is n Booleans with exactly one true (`mk-card`), as for z3.
- **What combo cannot do.** combo does linear arithmetic only. Before an
  assertion is made, combo's term is looked through for what its blaster
  refuses: a product of two terms, a division by other than a nonzero
  number. Such an assertion is left out, and every check while it is in
  force is UNDETERMINED. With z3 those checks are decided.
- **Building.** ratfink's program now includes combo's files:
  `bin/heist-compile combo ratfink`, in that order, after a change to
  combo.

**Checked against shakedown** (80ed588, with lockpick 2bae0a4, both built
from those commits), `shakedown --solver lockpick` against `ratfink
--solver combo`, the whole report compared:

- shakedown's `examples/basics.scm`, `contracts.scm` and `modifies.scm`:
  the same, byte for byte, the counterexamples too.
- 178 of its corpus's 1147 programs (all of quixbugs, every eighth of the
  rest; 24 of them have proofs that `(split)`): 173 the same byte for
  byte; 5 end in neither within 60 s; none differs.

Before the two repairs above (splits, and comparisons of choices), 27 of
the 178 differed, whatever the solver: 17 by the splits (on
`corpus/quixbugs/detect_cycle.scm` ratfink reported `buggy` VERIFICATION
SUCCESSFUL, where shakedown finds its failures), 10 by the comparisons
(fewer checks, and other counterexamples). The corpus of 124 that earlier
changes were checked against showed neither.

**Tests** (`ratfink/tests/run.sh`; `cargo nextest run ratfink::`): each
`NAME.scm` and each `fx26/NAME.fx`, checked with `--solver combo`, so
they need no z3; the report and the exit status compared with `FILE.out`.
`split.scm` and `choices.scm` are the two repairs' cases; shakedown gives
the same reports for both.

## The FX-26 front end (`ratfink/fx26.fx`)

An `.fx` file is read with Fixpt's syntax (`#u`, and `#:n`, read as the
symbol `n`: a checked program writes keywords only as labels), the module files its
`load-module`s name followed (Fixpt's `fx26:` modules and
`ratfink/proof.fx` are ratfink's own, in Scheme), types erased: FX-26's
forms are special forms of the compiler in FX-26 mode (`eval.fx`,
`install-fx26-forms!`). A product is an alist of its labels, a sum
`(label . value)`, a datatype's value a sum of a product labelled 1, 2, ….

**Specifications.** A procedure whose type `requires` or `ensures` is a
contract (`define/contract`), and has a proof of its own calling it on
symbolic values of its parameters' types, its calls inside that proof
stubs (a value of the result's type assumed to meet the `ensures`): the
proof is modular, as Fixpt's verifier's. A `nat` parameter requires
`(<= 0 x)`, a `nat` result ensures it; `(bool (then …) (else …))` is an
`ensures` of `implies`. A local `letrec`'s specification is a stub for
its callers, and a verification of its body where the `letrec` is. A
*harness* (a `unit` result, a body that `assert`s; what `fixpt test`
runs) has a proof on symbolic values too, as has a `proof-…` procedure
of no arguments.

**Values of a type** (`type-value`; a stub's result, `type-shape`):

| type | symbolic value |
| --- | --- |
| `int`, `nat`, `(nat k)` | an integer; `nat`'s assumed `≥ 0`; `k` itself |
| `i32`, `u32`, `i64`, `u64` | an integer in the type's range |
| `bool` | a boolean |
| `unit`, `(proves …)` | `#u` |
| `char`, `string`, `symbol`, `f64`, `f32` | one of a *domain*: the program's literals of the type (up to 6; a quote's symbols), and `#\a`; `""`, `"a"`; `ratfink-other`; `0.0`, `1.0`, `-0.5` (the solver has no sort for them) |
| `(listof T r)`, `(arrayof T r)` | up to 4 elements (a stub's result, 8) |
| `(nlist T k)`, `(pairof A B r)`, `(ref T r)` | of their parts |
| `(productof …)`, `(sumof …)` | each field's; one of the labels' |
| a `define-type`'s name, a family applied, a datatype, `mu`, `dletrec` | unfolded, 3 deep at most (a recursive value's depth) |
| a `poly`'s type variable | `'opaque` |

A procedure with a parameter of another type (a procedure's, `datum`, a
module's) has no proof. A proof over a domain's type is exhaustive only
over the domain.

**Counterexamples** show a proof's inputs as FX-26 expressions of their
types (`proof-inputs`, rendered by `render-input`): `p = (product (x 2)
(y 3))`, `t = (leaf)`, `xs = (list 0 0)`, `b = (new -1)`; then what else
the model says, of constants not made for the inputs (a stub's result).

**Not yet:** playback (running a counterexample under Fixpt); telling an
`ensures` that is not inductive (Fixpt's verdict) from a false one; type
checking (a program Fixpt refuses is checked as written).
`ratfink/tests/fx26/types.fx` has true and false claims over these types.
