# kit: Heist's library of FX-26 procedures

`kit/` holds the R7RS-style procedures that Heist's programs (s7st, combo,
ratfink, the editor; the CFA too) each wrote for themselves, because
FX-26 has no standard library beyond Fixpt's primitives (`fixpt/TODO.md`
§22). Each file is a module of no state, loaded by path:

    (define lists (load-module "../kit/lists.fx"))
    (import lists map filter list-sort)

`kit/macros.fx` holds the macros Heist's files shared by copying: `loop`,
`iterate`, `when`, `unless` (`docs/macros.md`, "Where they are defined");
and `let-fields`, reading several fields of a product into names
(`docs/macros.md`, "Records"; Fixpt's suggestion, 2026-11-27).
`kit/match.fx` holds `match`, a datum against patterns (`docs/macros.md`,
"`match`"); import it `(only match unquote)`.

`kit/records.fx` holds `product-with` and `define-updater`, for copying a
record with some fields changed (`docs/macros.md`, "Records").

What needs the runtime (identity tables, a generic `equal?`, `write` of any
value, control, I/O) is Fixpt's to give, and is not here.

Started 2026-10-29, once Fixpt 61a2e792 fixed the masking hole that kit's
signatures depend on (`docs/requests/fixpt-mask-hides-acyclic-writes.md`).
All five programs use it: combo (`rat.fx`, `term.fx` and the modules
given `term`), ratfink, the editor, s7st and the CFA. Each kept, as its
own, what differs from kit's: a default past a list's end (s7st's
`s7-opt`, the editor's `s7-nth-field`), a `take` that stops at the end
(the CFA's `take-vals`), a number read with no sign (the editor's
`digits-value`), a host's character names and string escapes (s7st's
`s7-char-named` and `s7-quote-string`, ratfink's), a protocol's
escapes.

## Conventions

- **Lists given are frozen and acyclic**: `(listof a (acyclic p))`, at any
  place `p` (the heap's `acyclic`, or an arena's). Walking one ends, so no
  procedure says `spin`: each is usable in `pure` code and in a
  specification's logic functions. Reading one is `(read (acyclic p))`,
  nothing at the heap. Every list in the four programs is `acyclic` but for
  a handful. A list whose spine is written needs a `spin` variant (as
  `cyc-map` would be), written when a program needs one.
- **Lists made are at a region `r` the caller chooses**. No procedure here
  writes `r`, so the checker lets a caller choose `acyclic` (`(the (listof
  int acyclic) (map f l))`), or a writable region.
- **Not found is `#f`**, as in R7RS: an index or a digit is a `(oneof false
  nat)`, taken apart by `bool?`. An element of a type variable cannot be in
  a union (no shape is known), so `find` gives `none` or `(some x)`.
  `member` gives the tail from the element found, so nil when none is.
- **Equality and order are given** (`(member x l string=?)`, `(list-sort <
  l)`), as R7RS's `member` and SRFI 132's `list-sort` take them.
- **Loops the checkers cannot see end are given fuel** they never run out
  of, so that they stay `pure`: `list-sort`'s depth by the length;
  `gcd`, `expt`, `integer-length` and `number->string` by `bit-bound`
  (four times the decimal length, more than the bits).
- **R7RS's forms, not a host's.** A character's or string's written form
  is R7RS's; s7st (s7's) and ratfink (Larceny's) keep their own.

## What is in it

"Seen in" names the programs with a local version, from a survey of their
definitions (local loops not counted); a procedure seen in fewer than two
is kit's for completeness beside one that was.

### `kit/lists.fx`

| procedure | seen in |
| --- | --- |
| `map`, `map2`, `for-each`, `for-each2`, `filter`, `remove` | ratfink (`core.fx`), combo (`filter-ints`, `map-neg`), and loops everywhere |
| `fold`, `fold-right`, `reduce` | ratfink, combo (`ints-max`) |
| `any`, `every`, `find` | the editor (`has-each?`), ratfink (`all-equal?`), the CFA |
| `list-index` | s7st (`s7-index-of`), the CFA (`cf-index`) |
| `member`, `member?`, `delete` | s7st, combo, ratfink, the editor (`member-string?` and kin, five of them), the CFA; combo's `remv-once` |
| `list-ref` | s7st (`s7-field`), combo (`field`), the editor (`s7-nth-field`, `s7-nth-string`) |
| `list-tail`, `take` | s7st (`s7-take`, `s7-drop`), ratfink (`vals-head`, `vals-tail`), the CFA |
| `concatenate` | ratfink (three `apply-append-…`), combo |
| `list=?` | combo (`ints=?`), the CFA (`same-path?`) |
| `list-sort` (stable merge sort) | s7st (`s7-sort-strings`), the editor (`sorted`), combo (`sort-ints`, `list-sort-terms`), the CFA |
| `filter-map` | ratfink (`filter-map-vals`) |
| `last` | the CFA (`fx-last`, `last-vals`, `(car (reverse …))`), the editor |
| `delete-duplicates` | the CFA, combo, s7st (loops adding what is not yet a member) |
| `vector->list` (of an array, a range) | s7st (`(take (list-tail (array->list v) start) n)`) |

### `kit/numbers.fx`

| procedure | seen in |
| --- | --- |
| `abs` | ratfink (`iabs`) |
| `gcd`, `lcm` | s7st, combo, ratfink |
| `floor-quotient`, `floor-remainder`, `truncate-…` | s7st, combo (`floor-div`), ratfink |
| `expt` | s7st (`s7-expt-int`), combo (`expt10`, `expt2`), ratfink (`expt10`) |
| `integer-length` | s7st, ratfink (`bit-length`) |
| `exact-integer-sqrt` | s7st, ratfink (`isqrt`) |
| `number->string` (a radix) | s7st, combo (`digits`), ratfink |
| `radix-digit`, `string->integer` | s7st, combo (`radix`, `decimal`, `hex-value`), ratfink, the editor (`digits-value`, `s7-integer`) |
| `ratio->f64` | s7st, ratfink |

### `kit/chars.fx`

| procedure | seen in |
| --- | --- |
| `digit-value` (Unicode's decimal digits) | s7st, ratfink, combo (`digit?`) |
| `char-delimiter?` | s7st, ratfink, the editor |
| `char-name`, `name->char`, `written-char` | s7st, ratfink |

### `kit/strings.fx`

| procedure | seen in |
| --- | --- |
| `string-prefix?`, `string-suffix?` | ratfink (`string-starts?`, `-ends?`), the editor (`starts-with?`) |
| `string-index`, `string-index-from` | ratfink (two) |
| `string-concatenate`, `string-join` | s7st, combo, ratfink, the editor (`joined`), the CFA |
| `string-split`, `string-tokenize` | the editor (`words`, `s7-fields`), ratfink (`split-words`), the CFA |
| `reverse-list->string` | `(list->string (reverse acc))` in s7st, the editor, the CFA, ratfink |
| `string-pad-right`, `string-pad` | ratfink (`pad`), the editor (`padded`) |
| `written-string` | s7st, ratfink |

### `kit/literals.fx`

Tagged literals, `#Ltag"text"`: the rule, with no tag known.

| procedure | seen in |
| --- | --- |
| `literal-at`, `find-literal`, `literals-in` | the editor (a literal as one thing; a picture's place) |
| `literal-unescape`, `literal-written`, `string-close` | the editor, s7st's `write` of an SVG image |

### `kit/images.fx`

Images as bytes (a byte string: characters below 256). Nothing decodes a
picture.

| procedure | seen in |
| --- | --- |
| `base64-encode`, `base64-decode`, `base64-decode-prefix`, `base64?` | s7st (an image literal's text), the editor (`insert-image`, a literal's picture for a page) |
| `image-dimensions`, `base64-image-dimensions` | s7st (`image-width`, `image-height`), the editor (a literal's rows and columns) |
| `svg?`, `svg-dimensions`, `any-image-dimensions` | s7st, the editor, the page's server |
| `svg-literal` | s7st's `write`, the editor's `insert-image` |
| `text->bytes`, `bytes->text` | UTF-8 both ways: s7st and the editor, for an SVG's text |

### `kit/tables.fx`

A hash table whose hash and equality are given as procedures and kept
in it (2026-12-02; an experiment that Fixpt's notes and Heist's both
proposed: the hand-written table as a library, nothing of the key's
type in it).

| procedure | |
| --- | --- |
| `(make-htable hash same k0 v0)` | a `(htable k v e r)`: keys `k`, values `v`, `hash` and `same` of effect `e`, at region `r`; `k0` and `v0` fill the places not yet used and are never given back |
| `htable-ref` (with a default), `htable-has?`, `htable-set!`, `htable-count` | |
| `htable-fold` | `(f key value acc)` in the order the entries were made |
| `htable-clear!` | its room kept |
| `hash-mix`, `ints-hash` | a hash carried on by an int; a list of ints' |

Laid out as casing's `circuit.fx` and combo's own tables: entries dense
in arrays, chained from buckets by number. Every operation says `spin`.
No delete yet. Seen in: casing (`circuit.fx`), combo, ratfink
(`term.fx`'s tables of terms, which had a table of their own in
`core.fx`). Named `htable` because `table` is Fixpt's own library
table (`fx26:table.fx`, buckets of association lists, a pure hash and
equality), which combo, ratfink and the CFA use beside it.

**Measured** (Fixpt b92fccc7; 3,000,000 asks of 500,000 lists of three
ints, `docs/requests/fixpt-style-costs/4-structured-keys/`, five runs
each, interleaved):

| | time | lines the program writes for its table |
| --- | --- | --- |
| the table written out in the program (casing's) | 0.26 to 0.27 s | 45 |
| `kit/tables.fx`, from its `.fasl` | 0.28 to 0.29 s | 5 (an equality of 3 lines, and the making) |
| Fixpt's `mapping` | 0.42 to 0.44 s | 1 |

So the library costs 0.02 s at most, within what placement moves: the two calls
of procedures kept in the table (a hash, an equality) are not what a
lookup spends its time on. Two things learned on the way:
`ints-hash` as a `loop` inside its procedure cost 0.06 s of the 0.28
(a closure made at each call), and is a member calling itself; and a
program must have the library's `.fasl`, or it runs at 0.29 to 0.37 s
(`docs/fx26-surprises.md`, entries 49 and 48).

### `kit/bdd.fx`

Binary decision diagrams (2026-12-03): a store of nodes in the caller's
region, complement edges, `and`/`or`/`xor`/`ite`, quantifiers, a
relation's image, exact counting. Its design and measurements are in
`docs/bdd.md`. No program uses it yet.

## Where kit differs from the versions it replaces

- `integer-length` is SRFI 151's: of a negative `n`, that of `-n-1`.
  s7st's and ratfink's `bit-length` take `|n|`.
- `ratio->f64` is correctly rounded (ties to even) for a normal result.
  s7st's keeps 62 bits of the quotient and scales: it may round twice.
- `string-pad-right` and `string-pad` truncate, as SRFI 13's do;
  ratfink's `pad` only pads.
- The written forms are R7RS's: `#\x1f`, `"\x1;"`. s7st's and ratfink's
  follow their hosts.

## What a caller meets

- **In a module file, kit is loaded in a `hide`**, by each file that uses
  it:

      (hide (define kit-lists (load-module "../kit/lists.fx"))
            (import kit-lists map filter))

  Otherwise kit's module and the names imported are items of the file's
  module, and in its type; every maker given that module (`(load-moduleof
  "term.fx" …)`) reads the whole of that type as it is loaded, about 1 ms
  for kit's lists. In combo, `term.fx` holding kit visibly cost 13 ms of
  start-up; hidden, nothing measurable. Each file loading kit itself is
  cheap: every load of a path is one module, made once
  (`docs/requests/fixpt-module-type-per-dependent.md`).

- **A list made is `acyclic` where nothing says otherwise.** Since Fixpt
  e4af8997 (`docs/requests/fixpt-region-default-acyclic.md`), a region
  a call leaves unsolved, that the procedure only allocates and reads as a
  list's, is `acyclic`: a kit result bound by `let`, a list literal or a
  kit result given straight to kit, needs no `(the (listof T acyclic)
  …)`. Before it, ratfink needed 112 such annotations; it has none now. A
  caller that writes a list kit made says the list's region.
- **Imported procedures are the program's globals**, so a caller's effect
  has `(read (globals map …))`, and a caller declared `pure` is refused.
  Within a module the reads are none. Exports read as constants are
  `fixpt/TODO.md` §22's wish.

  The reads count against a declared effect only where the caller is a
  `define` with a type: `(define f (subr pure …) …)` calling kit's
  `floor-quotient` is refused. A `define*` calling it is not, which is
  how s7st and the CFA define their procedures.
- **A program of files, not modules** (s7st; the CFA, which reads
  s7st's files before its own) has no `hide`: it loads kit at its top
  level, once, in its first file, and the names are the program's.
  s7st's `value.fx` binds the modules as `s7-kit-lists` and so on, as all
  its names begin `s7-`; the CFA imports the few more it uses from those
  (`core.fx`).

- **No `plambda`s** (2026-12-02): kit's 44 polymorphic procedures are
  `(define f (poly (…) (subr …)) (lambda …))`; the `poly`'s binders are
  in scope in the body, and a caller's types are found as before. 31
  wrappers in `lists.fx` and `strings.fx` and 13 in `tables.fx` went.

## Tests

`kit/tests/NAME-test.fx`, one a module, each checked (refused at nothing,
both checkers agreeing) and run by `kit/tests/run.sh`, and in `cargo
nextest run` as `kit::NAME`. Each asserts each procedure's answers;
`lists-test.fx` also checks a caller's effect has no `spin`, and uses a
list built in an arena.

## Next

- Programs adopted kit (2026-10-29), one step at a time, each kept as
  its tests passed and its start-up did not grow by more than a few ms
  (the first load of a kit module the program had not loaded).
- A `spin` variant of a list procedure, if a program needs one.
