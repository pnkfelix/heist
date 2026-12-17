# Tables: where `eqtable` falls short for Heist

Status: a report for the Fixpt team, written 2026-11-30 against Fixpt
799d0ed5 (the day after `(identity-of T)` came, TODO §317). Not a single
request: a review of the table interface as Heist met it, in order of
what it costs us. Every claim below was run; the files are in
`docs/requests/fixpt-tables/`, each run from that directory with `fixpt
eval FILE` (the timings with `fixpt run FILE`).

**Answered** by Fixpt 4fbd1a81 the same day (its `TODO.md` §324; Heist's
`FIXPT-CHANGES.md`, "Base"). Tables are now `(mapping k v r)`: no keys'
region, a lookup `(read r)` and so allowed in an `attempt` (section 1;
the guard moved to `identity-of`, and was needed, not vacuous as this
report argued); `#:identity-via-rep` makes a generative type a key
(section 2); `mapping-lookup`, `-update!`, `-clear!`, walks and
`ordered-mapping` (section 3); a list of three ints 0.54 s where it took
1.69 s, against 0.27 s by hand (section 4; what is left is in
`fixpt-style-costs.md`). Still as written: a witness for a type variable
(section 2, case 3). The text below is as it was written, with the old
names; the repros in `fixpt-tables/` are changed to the new ones, and
`4b-generative-key-via-rep.fx` added. Two faults of the new tables in
heap dumps: `fixpt-mapping-in-dump.md`.

## Summary

Tables by value are what Heist asked for, and where they fit they are
shorter and faster than what they replace. A survey of every Heist
program the same day (`docs/survey-fx26-features.md`) found some 80
places that want one. Most cannot take one as the interface stands:

1. **A lookup has a write in its type**, `(write kr)`, so that frozen
   data is never compared by identity. That keeps a table out of every
   `attempt`, `race` and `par`, and out of every procedure whose type
   says it only reads. Since `identity-of`, the write guards against
   nothing: frozen keys are compared by structure. **We think this trade
   is now the wrong one**, and that it can be had both ways (section 1:
   by moving the guard, or by two lookups, one that may reorganize the
   table and one that may not).
2. **A key's type must be spelt out where the table is made**: not a
   type variable, not an abstract or generative type (section 2).
3. **A table can be asked and told, and nothing else**: not walked,
   emptied or folded; and a lookup needs a default of the value's type
   (section 3).
4. **A structured key costs some six times an `int` key** for each
   operation (section 4).
5. Smaller: names and what must be written (section 5).

## What Heist wants tables for

From the survey, counted by its surveyors:

| program | today | sites |
| --- | --- | --- |
| the CFA | `fx26:table.fx` with a hand hash, keys packed as `(* v 16777216)` | 24 tables, 65 operations |
| combo | text keys made by `int->string` and `string-append` for each gate; the term store's own buckets | 5 tables, and 35 lines of hashing |
| ratfink | hand-written buckets (`core.fx:334-401`); `make-table` with a hash and an equality given | 3 and 31 tables |
| casing | `circuit.fx`'s hash-consing of gates by a list of ints | 1 table, 45 lines |
| alibi | buckets keyed by symbols, by function terms, by rules | 4 tables |
| the editor | a list of 43 commands scanned by `string=?` at each key; keymaps | none: see section 1 |
| s7st | namespaces by symbol, in buckets of its own | 1, which must be walked |

## 1. A lookup writes

```
eqtable-ref  : (subr (maxeff (read r) (write kr)) ((eqtable k v kr r) k v) v)
eqtable-has? : (subr (maxeff (read r) (write kr)) ((eqtable k v kr r) k) bool)
```

`fx26.md` gives the reason: a table's "operations write the keys'
region, so that no table is keyed by frozen data, whose lookups would
depend on what the compilers shared". It is a device of the types: the
checker refuses a write of frozen data, so a table keyed by identity
cannot be given frozen keys (`6-identity-frozen.fx`: `this writes frozen
data, whose region is 'const'`). Nothing is written to a key.

### What it costs

**No table in a cancellable body.** `1-lookup-in-attempt.fx`: a table
keyed by strings, read inside an `attempt`.

```
fixpt: 1-lookup-in-attempt.fx:7:10: an `attempt`'s body may be stopped half way,
so it must do nothing another could see, and this one has (write @k)
```

The editor runs every command as a turn inside an `attempt`
(`editor/core.fx:222`), which is what lets a failed turn change nothing,
and what would let a turn have a time limit. So the editor can use no
table at all where a turn reads it, which is nearly everywhere: its
command table and keymaps stay lists scanned by `string=?`. The same
holds for anything under `race` or `par`, and for a solver run under
`attempt-within`, which is where Heist's solvers are going.

**No table behind a reader.** A procedure that looks something up is no
longer `(read r)`: combo's `term-op` and its other accessors are typed
as readers of `@cb`, and stay so only while no table is behind them. The
write spreads to every caller's type, and says something false of each.

**A region must be made up.** A table keyed by strings or ints has no
keys' region, but its type has a place for one, and the operations write
it, so it cannot be `const` (`2-key-region-const.fx`: the table is made,
and the first `eqtable-set!` is refused, `this writes frozen data`).
Every such table names a region that holds nothing, and every procedure
that reads the table carries a write of it.

### Why the write no longer guards anything

- **Frozen data is now compared by structure.** With `(identity-of T)`,
  a frozen pair, list, product or string is a key by its contents
  (`6b-identity-of-frozen.fx`: a `(pairof int int const)` made twice is
  one key). What a compiler shared cannot be seen through such a table,
  whatever region its type names. The thing the write was there to
  prevent cannot happen by this route.
- **Identity itself is already pure.** `eq?` is `(subr pure (t t)
  bool)`, and `fx26.md` records that a first version, with each identity
  test a write of its region, was given up the same day. Tables kept the
  device that `eq?` dropped.
- **Nothing is written at run time.** In `fixpt_runtime::eqtable`, a
  table none of whose keys' parts is compared by identity has no stamp
  and is never rehashed; `get` and `has` on it read and return. (A table
  with a part by identity may be relinked by a lookup after a
  collection. That is a write of the *table*, which the lookup's type
  calls `(read r)`; it is not what `(write kr)` stands for.)

So for the common table, keyed by ints, symbols, strings or frozen
structures, the write in the type corresponds to nothing in the meaning
and nothing in the machine, and costs the three things above.

### What we would ask for

In order of preference; any one of them unblocks the editor.

1. **Put the guard on the witness, not on each operation.** What must
   not exist is a witness of identity for frozen data. `pair-identity`,
   `ref-identity`, `array-identity` and `icell-identity` could refuse to
   be made at a frozen region (or be types only of `(identity K r)` for
   `r` not `const`), and `identity-of` already never compares frozen
   data by identity. Then no table by identity has frozen keys, and
   `eqtable-ref` and `eqtable-has?` can be `(read r)` alone, for every
   table.
2. **Or let a table by value have no keys' region.** If the write must
   stay for parts compared by identity, give the by-value witness a
   type whose operations do not write: `kr` a marker that `(write kr)`
   is vacuous for (allowing `const` there would do, since nothing is
   written), or a second, three-parameter table type.
3. **Either way, say what a lookup's relinking is.** If a lookup of a
   table by identity may relink the table after a collection, and the
   body may be cancelled, either the relinking cannot be interrupted
   (the runtime's comment says nothing moves during an operation, so
   perhaps that is already so) or the lookup's type should not say
   `(read r)`. Which leads to the next.

### Or: two lookups, one that may reorganize the table and one that may not

(The user's, 2026-11-30.) The three above try to make the one lookup
honest as a read. Another answer is that there are two different
operations here, and the interface should offer both, so that a client
says which it means and the types carry it:

```
eqtable-ref    : (subr (write r) ((eqtable k v kr r) k v) v)    ; the owner's: may reorganize
eqtable-peek   : (subr (read r)  ((eqtable k v kr r) k v) v)    ; anyone's: changes nothing
```

(and `-has?` likewise; the names are placeholders.)

- **The owner's lookup** may do whatever makes later lookups cheaper:
  relink after a collection, as now; keep a key's hash (§317, step 3);
  move a found entry to the front of its chain; grow or shrink. Its
  type says so, `(write r)`, which is what today's lookup does and does
  not say. It is for code that has the table to itself: a solver's
  inner loop, a compiler's pass.
- **The shared lookup** changes nothing anyone could see, so it is a
  `(read r)` in truth: allowed in an `attempt`, in each branch of a
  `par` or `race` over one table, and behind a procedure whose type
  says it only reads. This is the one the editor's turns want, and the
  one that makes a table built once and then read by several workers
  possible at all.

What each must do in the hard case, a table with a part compared by
identity whose keys a collection has moved since it was last hashed:
the owner's relinks; the shared one cannot, so it must still answer
rightly without, by walking every entry (slow, and right), or by a hash
that does not move with the object (a number kept in or beside it).
For a table by value there is no hard case, and the two cost the same.
A host that wants the shared one fast on a table by identity can call
the owner's (or an `eqtable-settle!`) before handing the table out.

This also answers the first question without needing its premise: the
write that keeps frozen keys from identity can stay on `-set!`, where a
key enters the table, and on the owner's lookup; the shared lookup
needs no such guard if no frozen key by identity was ever let in.

We have not tried either design; of the two families, this one costs
more to build and gives more: it is the only one under which a table is
shared between `par` branches with the types saying it is safe.

We know the general principle here (a program must not observe what a
compiler chose to share) and think it is right. The point is only that
the principle is now kept by how keys are compared, and the write that
used to keep it has become a cost with nothing behind it.

## 2. What may be a key

**Not a type variable** (`3-key-type-variable.fx`):

```
fixpt: 3-key-type-variable.fx:3:28: `identity-of`: no table compares keys of type `k`, a type variable
```

A library cannot make a table for its caller. The way round works
(`3b-witness-passed.fx`): the caller passes `(identity-of symbol)`, and
the library is `poly` in `k` with a parameter of type `(identity k
@k)`. That is a dictionary passed by hand; it is fine for kit, once
known. `fx26.md` lists this as not yet.

**Not a generative or abstract type** (`4-generative-key.fx`):

```
fixpt: 4-generative-key.fx:3:57: `identity-of`: no table compares keys of type `lam`, abstract, or of no comparison yet
```

This one sets two good things against each other. The CFA has eleven
kinds of number (variables, lambdas, calls, contours, …), all `int`, and
its tables are keyed by them. Making each a `define-generative` over
`int` is the plain use of the feature, and each such type is then no
key: every table operation would unseal its key, and the tables' types
would say `int` again. The same for combo's terms and literals, the
editor's activities, front's connections.

Asked for: where the seal is in scope (the defining module), `(identity-of
lam)` is the representation's; the module can then export the witness,
as it exports the seal. A generative type over a keyable representation
compares as its representation does; nothing about what a compiler
shared is exposed by it.

## 3. What a table can do

The whole interface is `make-eqtable`, `-ref`, `-has?`, `-set!`,
`-delete!`, `-count`.

- **It cannot be walked.** No keys, no entries, no fold. s7st's
  namespaces must list their names; ratfink's tables are asked for their
  keys (`table-keys`, 2 uses); alibi lists a predicate's atoms. Each
  keeps a list beside the table, or keeps its own buckets. Any order
  would do if it is said to be unspecified; the order of insertion would
  be better, since Heist's programs are checked for the same output run
  to run, and across machines.
- **It cannot be emptied.** A new one is made and the old dropped, which
  is not possible for a table held in a `define`.
- **A lookup needs a default of the value's type.** `eqtable-ref t k
  default`. Where the value is a procedure, a record or an abstract
  type, there is no natural default: one is made up and never used, and
  `eqtable-has?` is called first, so the key is hashed and found twice
  (`5-value-or-none.fx`; combo does this at five places today with its
  own tables). A lookup that returned `(oneof false v)` would do for
  most types, but not for a `v` that is generative (a union refuses an
  abstract member) or itself holds `#f`. A lookup taking two
  continuations, `(eqtable-find t k (lambda (v) …) (lambda () …))`, or
  returning `(sumof (#:some v) (#:none unit))`, has neither limit.
- **No update in one step.** A counter or a set of lists is a `-ref`
  then a `-set!`: two hashes of the key, which for a structured key is
  the cost (section 4).

## 4. What a structured key costs

Times for one operation, from the files named (three runs each, the same
to 0.02 s; each less its empty loop):

| key | by `eqtable` | what it replaces | file |
| --- | --- | --- | --- |
| an `int` | 0.08 µs | 0.5 µs (`fx26:table.fx`, a hand hash) | `8-int-keys.fx` |
| a product of three ints | 0.33 µs | 1.0 µs (a text key made for it) | `8-product-keys.fx`, `8-text-keys.fx` |
| a frozen list of three ints | 0.56 µs | 0.09 µs (casing's own buckets) | `7-list-keys-eqtable.fx`, `7-list-keys-by-hand.fx` |

So a table by value is the best thing Heist has for `int` keys, a good
trade against text keys, and six times slower than twenty lines of
FX-26 for a short list of ints. The last is the case that matters most:
hash-consing (casing's gates, combo's and ratfink's terms) is a list or
product of ints looked up for every node made, and it is the hot table
of each of those programs. casing's stays as it is for that reason.

Not profiled on our side. From reading: each operation walks the key by
its description to hash it, then again to compare, in the runtime, where
the hand-written table hashes three ints in line. §317's step 3 (a hash
kept for a key already seen) would not help here: these keys are made
anew for each lookup. A compare and a hash compiled for the key's type,
as `equal?` might be, would.

## 5. Smaller things

- **The name.** `eqtable` keyed by strings by their contents is not an
  `eq` table. Readers of Heist's code will take it for a table by
  identity.
- **Two spellings of a witness**: `(pair-identity)`, a call, and
  `(identity-of T)`, a form. `(identity-of (pairof int int @k))` could
  be the one.
- **The type must be written twice**: `(the (eqtable symbol int @k @t)
  (make-eqtable (identity-of symbol)))`. The key's type is in both
  places.
- **`equal?` and tables disagree on what they take.** `equal?` is over
  data only (`datum` and its kin): not a sum or product
  (`argument 1 is a kind, where a (mu %1 (oneof int f64 …)) is
  expected`). A table compares those by structure. A comparison of any
  two values of a type that could key a table, by the same witness
  (`eqv-by?` is there for it), wants saying beside `equal?`.

## What Heist does meanwhile

Tables by value go in where the keys are ints or small products and no
`attempt` is near: the CFA and combo's blaster first. The editor keeps
its lists. casing, combo's term store and ratfink keep their own
hash-consing. Generative numbers wait. Each of these is in
`docs/fx26-surprises.md` (entries 26, 39, 40, 41) and
`docs/survey-fx26-features.md`.

## The files

In `docs/requests/fixpt-tables/`, each with a comment saying what it
shows:

| file | shows | result |
| --- | --- | --- |
| `1-lookup-in-attempt.fx` | a string-keyed lookup in an `attempt` | refused: `(write @k)` |
| `2-key-region-const.fx` | `const` as a by-value table's keys' region | refused at the first `-set!` |
| `3-key-type-variable.fx` | `(identity-of k)`, `k` a type variable | refused |
| `3b-witness-passed.fx` | the witness as a parameter | `#t` |
| `4-generative-key.fx` | a generative type over `int` as a key | refused |
| `5-value-or-none.fx` | a lookup with no natural default | `(2 -1)`, by two lookups |
| `6-identity-frozen.fx` | `(pair-identity)` on frozen pairs | refused, as meant |
| `6b-identity-of-frozen.fx` | `identity-of` on the same | `1`: by structure |
| `7-list-keys-*.fx` | 3,000,000 asks of 500,000 gates | 1.69 s and 0.27 s |
| `8-*.fx` | `int`, product and text keys | as in section 4 |
| `9-equal-on-a-sum.fx` | `eqv-by?` and `equal?` on a sum | `#t`, then refused |
