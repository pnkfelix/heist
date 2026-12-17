# Fixpt: five places where the better-styled program is the slower one

From Heist, 2026-11-30, against Fixpt `main` at 4fbd1a81 with Heist's one
patch (`FIXPT-CHANGES.md`, F10, which costs section 4's table some 3%;
x86_64 Linux, a release build, `fixpt prewarm` done).
Measured first on 799d0ed5: sections 1, 2, 3 and 5 were the same there
to 0.03 s but for the 0.55 s of section 2's first row; section 4 was not
(it says how).

**Answered** by Fixpt 3d3fb596 (2026-12-01, its `TODO.md` §326). The
text below is as it was sent; measured again on 3d3fb596 with `run.sh`:

| | Was | Now | |
| --- | --- | --- | --- |
| 1 | 0.84 s against 0.45 s | 0.43 s against 0.45 s; across files 0.46 s | fixed: a module's small members are inlined, and behind a re-export |
| 2 | 0.63 s against 0.13 s | 0.10 s, as ints | **our mistake.** Four of the 39 tests called `(string->symbol "=")` and the like at each dispatch; written `'=`, a quote costs nothing (`b-dispatch-symbol-quoted.fx`, added; the file sent still gives 0.56 s) |
| 3 | 0.93 s against 0.35 s | 0.53 s against 0.35 s | fixed in part: atoms compared at once; the rest is the call out of native code |
| 4 | 0.54 s against 0.27 s | 0.53 s against 0.27 s | as before; Fixpt's §325 |
| 5 | 18.7 ms (157.9 from source) | 18.9 ms (155.0) | as before; open there, "profile a start" |

**And again** on Fixpt 2d2d34d5 (2026-12-02, §326 carried on): section 3
is fixed, `dispatch-by-match.fx` 0.27 s against 0.36 s for the library
that tests symbols first and 0.31 s for the strings (`(equal? x 'sym)`
is compiled as `eq?`). Section 2's file as sent now gives 0.10 s too
(`string->symbol` of a literal is compiled as the quote). Section 1:
0.47 s against 0.46 s. Sections 4 (0.53 s against 0.27 s) and 5
(18.6 ms; 157.4 from source) as before.

**And section 5** on Fixpt 5926600e (2026-12-02): from `.fasl`s 4.3 ms
(38.9 and 43.2 ms), from source 115 ms (39.8 and 155.2 ms); the phase-1
namespace is made ahead and kept in the front end's image. What is left
from source is open there. So of the five, sections 1, 3 and 5 are
answered, 2 was ours, and 4 (0.54 s against 0.27 s) is Fixpt's §325.

**Section 4** on Fixpt bd090a49 (2026-12-02, §325's steps 1 and 2),
measured on b92fccc7: 0.43 s against 0.27 s, 1.6 times (2.0 before, 6.3
at first). The rest of §325 is in design there.

**Section 4 by a library** (2026-12-02, Heist's `kit/tables.fx`): the
hand-written table as a module file, its hash and equality given as
procedures kept in the table. 0.28 to 0.29 s
(`hashcons-kit-table-big.fx`, run from the library's `.fasl`), against
0.26 to 0.27 s written out and 0.42 to 0.44 s by `mapping`. So Heist no
longer needs to write the table out; what `mapping` would still add is
the key described by its type alone.

## Summary

Heist keeps a list of every FX-26 feature that looked right for a job
and was not used (`docs/fx26-surprises.md`, 46 entries). Most are
refusals. This report is about the other kind: **five entries (11%)
where the feature works, gives the right answers, reads better than what
it would replace, and was not adopted, or was worked round, only because
it measured slower.**

| | The style | What Heist writes instead | Cost of the style |
| --- | --- | --- | --- |
| 1 | Small procedures in a module file | macros, or the body written out | 1.9 times the loop's time |
| 2 | Symbols for names, tested against `'name` | strings and `string=?` | 2.9 times the strings; 4.8 times a symbol in a variable |
| 3 | `equal?` to compare a datum with a literal | `symbol?` and `symbol=?` first | 2.6 times |
| 4 | A table keyed by a frozen list of ints | its own buckets, hash and rehash | 2.0 times (6.3 before 4fbd1a81) |
| 5 | A procedural macro in a library | a longer `syntax-rules` macro, or none | 19 ms at each start (158 ms from source) |

Each is small. They are sent together because of what they do together:
in each case the program that uses the language as it is meant to be
used loses to the one that avoids it, so Heist's hot code drifts toward
integers, strings and hand-written tables, which is what Heist exists
to find out whether FX-26 can do without. None is a soundness or a
design question, and we think each has a local answer (the last
paragraph of each part). The fourth is already half answered, by Fixpt's
work on mappings of the same day.

Every number below is from `fixpt-style-costs/run.sh`, run twice on the
day, the two runs within 0.01 s of each other. Each time is wall clock,
the least of three, and includes the process's start (about 0.035 s).
Heist's rule for timings of FX-26 is that a difference under 25% may be
code placement alone; the smallest here is 85%.

```sh
FIXPT=/path/to/fixpt docs/requests/fixpt-style-costs/run.sh
```

## 1. A module file's small procedures cost a call each; a program's do not

`1-small-procedures/`. Three one-line procedures from combo's
`sat.fx` (a literal's variable, its negation, its sign), and a loop of
100,000,000 turns that calls each once.

```scheme
(define* lit-var (subr pure (int) int) (lambda (l) (arithmetic-shift l -1)))
(define* lit-neg (subr pure (int) int) (lambda (l) (bitwise-xor l 1)))
(define* lit-negative? (subr pure (int) bool) (lambda (l) (= 1 (bitwise-and l 1))))
```

| where the three are | file | time |
| --- | --- | --- |
| a program's, by `define`, the loop beside them | `call.fx` | 0.45 s |
| a program's, as `syntax-rules` macros | `macro.fx` | 0.44 s |
| a module file's, by `define*`, the loop in the same file | `within-module.fx` | 0.84 s |
| the same, with an unused definition added | `within-module-perturbed.fx` | 0.82 s |
| a module file's, the loop in the program that imports them | `across-modules.fx` | 0.80 s |
| a module file's, as macros, the loop in the same file | `within-module-macro.fx` | 0.47 s |

So in a program the three calls cost nothing over their bodies, and in a
module file they cost 0.39 s for 300,000,000 calls, 1.3 ns each, which
doubles this loop. The perturbed file is there to show it is not
placement.

**Why it matters.** All of Heist's code that is worth timing is in
module files: every program is a set of them, and kit is nothing else.
The accessor, the predicate and the one-line conversion are the first
things one writes for a representation, and the only way to hide it.
What Heist does now: combo's inner loops write `(bitwise-xor l 1)` out,
or use a macro; alibi's staged loops show the same in profiles
(`fixpt_native::direct::callout` at 5 to 9% of a run, each one-line
procedure a few per cent, where the loop's own code is 15%). A macro is
not a procedure: it cannot be passed, it has no type to read, and it
does not cross `import` without `import-with-syntax`.

**Asked.** That a `define*` of a module file whose value is a `lambda`
be called from the same file as a program's `define` is: the file's
maker knows it will not be assigned. Across files would be better still
(`sat.fx`'s literals are used by five others), but within a file is most
of it. We have not read how a program's case is done, and do not know
that it is inlining; the table is what we know.

## 2. A quoted symbol in a test costs four times a symbol in a variable

`2-symbol-tests/`. A dispatch over combo's 39 operator names, taken in
turn, 3,000,000 dispatches; each is a chain of tests, the first that
holds giving its index.

| the operator is | the test | file | time |
| --- | --- | --- | --- |
| a symbol | `(symbol=? op 'bvadd)` | `b-dispatch-symbol.fx` | 0.63 s |
| a symbol | `(symbol=? op s-bvadd)`, `s-bvadd` defined once as `'bvadd` | `b-dispatch-symbol-var.fx` | 0.13 s |
| a string | `(string=? op "bvadd")` | `b-dispatch-string.fx` | 0.22 s |
| an int | `(= op 28)` | `b-dispatch-int.fx` | 0.11 s |
| a tag of a `sumof` | `tagcase` | `b-dispatch-datatype.fx` | 0.13 s |

A dispatch makes 20 tests on average, so a test against a quoted symbol
costs about 8 ns more than one against a variable holding the same
symbol. It looks as if `'bvadd` is made, or looked up, each time it is
reached, and is not a constant of the code.

**Why it matters.** Symbols are what a Scheme programmer reaches for in
place of strings as names, and comparing two is supposed to be the cheap
thing about them. Here the natural way of writing it is slower than the
strings it would replace, and the fast way needs 39 definitions whose
only purpose is to hold a constant. combo tests its operators with
`string=?` in 95 places (`blast.fx`, `eval.fx`, `bv.fx`, `arith.fx`), ported so
from Scheme; the survey that looked at changing them to symbols found
this, and proposed a datatype instead, which is the better answer for
combo but not for code that reads forms (section 3).

**Asked.** That a quoted symbol (and any quoted datum) in compiled code
be one value, made when the code is loaded.

## 3. `equal?` of two symbols costs several times `symbol=?`

`3-equal-symbols/`. Fixpt's own typed `match` (`match-lib.fx`, as it
came to us from a Fixpt session on 2026-11-30), thirty clauses
`((opN ,a ,b) …)`, 600,000 dispatches over forms `(opN 1 2)`. The
library tests a pattern's literal by `(equal? t 'a)`.

| | file | time |
| --- | --- | --- |
| `match`, literals by `equal?` | `dispatch-by-match.fx` | 0.93 s |
| `match`, a symbol tested by `symbol=?` and anything else by `equal?` | `dispatch-by-match-symbols-first.fx` | 0.35 s |
| no `match`: `string=?` on the head's name, `nth` for the parts | `dispatch-by-head-string.fx` | 0.31 s |

The two libraries differ in one line (`diff match-lib.fx
match-lib-symbols-first.fx`):

```scheme
((_ t a k f) (if (equal? t 'a) k (f)))
((_ t a k f) (if (let ((u t) (q (the datum 'a)))
                   (if (symbol? u) (if (symbol? q) (symbol=? u q) #f) (equal? u q)))
                 k (f)))
```

9,300,000 tests in all, so `equal?` of two symbols costs about 60 ns
more than `symbol?` twice and `symbol=?`. Both lines still pay
section 2's cost for the `'a`.

**Why it matters.** `equal?` is the comparison one writes when the type
is `datum` and the shape is not known, which is every macro that takes a
literal, and every reader of forms: casing's dispatcher on a model's
forms has 110 arms, s7st's `lower.fx` and ratfink's front ends are the
same. With `equal?` as it is, `match` cannot be offered for them; with
the second line it can, and kit's copy (`kit/match.fx`) has it. But the
second line is knowledge of the runtime written into a library.

**Asked.** That `equal?` answer for two identical values, and for two
symbols, before whatever it does for data in general (cycles, regions).

## 4. A table keyed by a frozen list of ints is twice as slow as a hand-written one (it was six times)

`4-structured-keys/`. Hash-consing of gates as casing's `circuit.fx`
does it: a gate is asked for by the list of its three inputs, made anew
for each ask; 500,000 distinct gates, 3,000,000 asks.

| | file | lines | 799d0ed5 | 4fbd1a81 |
| --- | --- | --- | --- | --- |
| `(make-mapping (identity-of (listof int acyclic)))` (then `make-eqtable`) | `hashcons-eqtable-big.fx` | 17 | 1.69 s | 0.54 s |
| `circuit.fx`'s own: an array of buckets, a hash over the ints, a compare, a rehash | `hashcons-by-hand-big.fx` | 58 | 0.27 s | 0.27 s |

This was section 4 of `docs/requests/fixpt-tables.md`, and Fixpt's
answer (its `TODO.md` §324, steps 4 and 5) took two thirds of the time
away the same day: the key's description compiled once to a plan, and
the entries dense in the order made. Its note says, rightly, that most
of our six times was the benchmark's order of asking, which the
hand-written arrays are laid out in. (0.52 s without Heist's patch F10.)

**Why it still matters.** This is the hot table of three of Heist's
programs (casing's gates, combo's and ratfink's terms): one lookup for
every node built. At twice the time the table by value is still not the
one to use there, though it is 41 lines shorter.

**Asked.** What Fixpt has already filed as §325: the probe compiled at
its call site for a key type known there, so that the three ints are
hashed in line as the hand-written table hashes them. This report adds
only that Heist has three users waiting for it.

## 5. A program that loads a procedural macro pays for it at every start

`5-procedural-macro/`. Two programs that do nothing: each loads one
module file and returns 0. One file holds `(define z int 0)`; the other
holds that and one `er-macro-transformer` macro, casing's
`product-with` (30 lines), which the program never uses. Medians of 20
starts:

| | `plain-drv.fx` | `er-drv.fx` | difference |
| --- | --- | --- | --- |
| module files compiled (`fixpt compile-file`) | 38.2 ms | 56.9 ms | 18.7 ms |
| from source | 38.7 ms | 196.6 ms | 157.9 ms |

Measured before, on other Fixpts, compiled: about 15.5 ms on 7d5ab26d,
the same for `er-`, `sc-` and `rsc-macro-transformer`, with or without
a contract, once a program and not once a file or a macro; nothing for
`syntax-rules`. (A measurement on a0f2bfa2 gave 66 to 69 ms; we did not
find out why it differed, and today's agrees with the earlier one.) In a
large program it grew with uses: s7st, on e5a55c09, started in 0.62 s
without such a macro, 0.63 s with one defined and unused, 0.69 s with
106 uses.

**Why it matters.** Heist's command-line programs start from heap dumps
in 40 to 60 ms, so 19 ms is a third of a start, paid by a program that
only loads a library in which someone wrote one such macro. It has
decided things: alibi's records were not given kit's `define-updater`
(2026-11-29), and kit's macros are `syntax-rules` wherever that can be
made to do, at some length. The procedural macro is the one that can
check its arguments and say what is wrong with them.

**Asked.** It looks like the making of phase 1 (the namespace
transformers run in). That it be made when a transformer first runs, not
when one is loaded; or be part of what a `.fasl` or a dump keeps.

## What is not in this report

Six more entries of the list are about time or size and are not this:
two are fixed (21, 22: `.fasl` sizes); 33 (the same staged code at
speeds 40% apart) is `docs/requests/fixpt-staged-code-speed.md`; 34 (a
stage costs 17 ms) and 36 (a dump resumes in 23 ms at least) are costs
with no other style to choose; 46 (`par` no faster) is not isolated.

## The files

`docs/requests/fixpt-style-costs/`; `run.sh` runs all of it.

| | files | run by |
| --- | --- | --- |
| 1 | `call.fx`, `macro.fx`, `within-module.fx` (loads `lits.fx`), `within-module-perturbed.fx` (`lits-perturbed.fx`), `across-modules.fx` (`lits.fx`), `within-module-macro.fx` (`lits-macro.fx`) | `fixpt run` |
| 2 | `b-dispatch-symbol.fx` (and, since the answer, `-symbol-quoted.fx`), `-symbol-var.fx`, `-string.fx`, `-int.fx`, `-datatype.fx` | `fixpt eval` |
| 3 | `dispatch-by-match.fx` (`match-lib.fx`), `dispatch-by-match-symbols-first.fx` (`match-lib-symbols-first.fx`), `dispatch-by-head-string.fx` | `fixpt eval` |
| 4 | `hashcons-eqtable-big.fx`, `hashcons-by-hand-big.fx` | `fixpt run` |
| 5 | `plain-drv.fx` (`plain-file.fx`), `er-drv.fx` (`er-file.fx`) | `fixpt run`, after `fixpt compile-file` of the two module files |

In Heist's list these are entries 35, 42, 38, 41 and 23.
