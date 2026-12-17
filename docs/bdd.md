# kit's decision diagrams (`kit/bdd.fx`)

Binary decision diagrams, in FX-26, begun 2026-12-03: for casing's
checking of traces of any length (`docs/casing-exhaustive.md`), where a
SAT solver finds states one at a time and a diagram holds a set of them;
and to learn what makes such a package fast here, `stage` among the
candidates. No program uses it yet.

    kit/tests/run.sh bdd        the test (`cargo nextest run kit::bdd`)
    docs/bdd/run.sh [N]         every measurement below (N queens; 10)

## What it is

```scheme
(define bdd-lib (load-module "kit/bdd.fx"))
(import bdd-lib make-bdds-of bdd-var bdd-and bdd-or bdd-not bdd-count (type bdds) (type bdd))
(define m (the (bdds @t) (make-bdds-of 1024)))     ; a store of diagrams, in region @t
(define f (bdd-and m (bdd-var m 0) (bdd-not (bdd-var m 1))))
(bdd-count m f 2)                                  ; 1: of the 4 assignments
```

- A `bdds` holds every diagram's nodes, in a region the caller names. A
  `bdd` is an edge to a node: an int, twice the node's number, plus 1 if
  the edge negates (complement edges). `bdd-true` is 0, `bdd-false` 1.
- Variables are ints from 0, tested in that order. There is no
  reordering.
- **A function has one edge:** two diagrams are the same function when
  they are `=`. The tests are laws written so.
- Nothing is collected. Nodes are the region's, and go when it does: a
  computation's diagrams in a region of its own is the intended use.

| | |
| --- | --- |
| `(make-bdds-of room)` | a store with room for `room` nodes (a power of two); it doubles |
| `bdd-true`, `bdd-false`, `(bdd-var m v)`, `(bdd-nvar m v)` | constants, a variable, its negation |
| `(bdd-not f)` | no store: one `xor` |
| `bdd-and`, `bdd-or`, `bdd-xor`, `bdd-iff`, `bdd-implies`, `(bdd-ite m f g h)` | |
| `(bdd-cube m vs)` | a set of variables, for the quantifiers |
| `(bdd-exists m f cube)`, `(bdd-forall m f cube)` | |
| `(bdd-and-exists m f g cube)` | a relation's image: the conjunction never made whole |
| `(bdd-shift m f d)` | each variable v become v + d (a state's variables to the next state's) |
| `(bdd-count m f n)` | how many of the 2^n assignments make `f` true: exact (FX-26's ints) |
| `(bdd-size m f)`, `(bdds-count m)` | a diagram's nodes; the store's |
| `(bdd-eval m f at)` | `f` where variable v is `(at v)` |
| `bdd-top`, `bdd-low`, `bdd-high` | a diagram taken apart |

**Not yet:** zero-suppressed diagrams (the same store and cache, another
rule for a node dropped); collecting nodes within a store; reordering
variables; `bdd-shift` generalized to a renaming; one satisfying
assignment, and walking them all; a `bdd` as a generative type (it is an
`int` by another name: a variable's number passed for one is not
refused).

## What makes it fast, measured

The benchmark: the N queens' constraints conjoined, the classic one
(`docs/bdd/queens.fx`): 977,467 nodes for 10 queens, 4,721,695 for 11.
Four million calls of `bdd-and` for 10, twenty-one for 11, of which **3%
are answered by the cache**: this benchmark is hard on memory and makes
little use of the cache, and the numbers below should be read so. Beside
it, the same kernel written straight (`docs/bdd/kernel.fx`: `and` alone,
arrays of a fixed size as globals) and in Rust (`kernel.rs`).

Seconds for the work alone (a whole run, less the run of 4 queens beside
it, which is start-up and the arrays' making), 2026-12-03, Fixpt
ad3fd59d, the machine quiet:

| | 10 queens | 11 queens |
| --- | --- | --- |
| Rust, scattering hash | 0.32 | 1.87 |
| Rust, hash by the greater child | 0.24 | 1.40 |
| FX-26 kernel, scattering hash | 0.46 | 2.75 |
| FX-26 kernel, hash by the greater child | 0.40 | 2.38 |
| `kit/bdd.fx`, growing from 16 nodes | 0.63 | 4.17 |
| `kit/bdd.fx`, room for all at once | 0.51 | 3.45 |

In the order of what they were worth:

1. **The size of the cache: twice.** With the cache as large as the
   nodes' room (four arrays), 11 queens took 7.4 s; with a cache of 2^18
   entries, 4.0 s. A lookup that misses the processor's cache costs more
   than the work it saves, when it saves 3%. Now: one array, four words
   an entry (the three keys and the result side by side, one miss), an
   entry for every 32 nodes of room (`cache-share`; 8: 5.1 s, 32: 4.3 s,
   128: 4.2 s). **This is tuned on one benchmark that barely uses the
   cache**; a fixed point over a transition relation will want more, and
   `cache-share` is to be measured again on casing's use.
2. **Where a node's slot in the table is: 1.2 to 1.35 times** (Rust
   1.33, the kernel 1.16). A node's children were made, or looked at, a
   moment before it. Hashed by the greater child's number (times four,
   two bits of the other child and one of the variable added), a new
   node's slot is beside recent ones; a scattering hash is a miss of the
   processor's cache for every node. In Rust the scattering hash also
   grew 1.7 times slower as the table grew from 2^24 to 2^26 slots, and
   this one did not. After eight slots taken by others the search goes
   to a scattered slot (`far-slot`), so that many nodes of one child do
   not make one long run (a test has 200).
3. **Nothing else.** Each of these was tried and moved the time by less
   than the 10% that placement alone moves it:
   - the nodes' three fields in one array, side by side (0.44 s against
     0.45 s; 2.78 against 2.78);
   - the arrays in `ref`s, as a table that grows needs, against globals
     that are the arrays (0.46 against 0.45; 2.78 against 2.78): **a
     `ref` costs nothing here**, so growing does not need code made
     again for new arrays;
   - the store passed as a record to every operation, against globals
     (0.48 against 0.45; 2.92 against 2.78);
   - region polymorphism, and the library as a module file, against one
     file with the region written (7.43, 7.51, 7.52, when the cache was
     still large);
   - the hash, the first probe, and `mk` in line in `and` by macros
     (2.28 to 2.40 against 2.38);
   - a node's fields and the cache's lookup in line in the library by
     macros (`top%`, `memo%`: 7.4 against 8.0, with the large cache).
     They are kept: `memo%` says each operation's caching in one line.

What is left between the library and the straight kernel (1.3 to 1.45
times with no growing) is not found: the cache's fourth word and third
key, and the count of tries, are what differ. Growing from 16 nodes adds
a fifth: the arrays copied, and the collector copying them again (3
major and 25 minor collections, 0.26 s of 4.2: the arrays are in a
region the collector moves).

**An arena does not help** (tried 2026-12-03: the library with a
`(place r)` kept in the store and every array made by `rmake-array`,
the store made inside a `letrena`; `docs/bdd/arena/queens.fx` is its
driver, the library's text made by replacing `make-array` and `new`).
It checked and ran at the first try. Seconds for the work:

| | 10 queens | 11 queens |
| --- | --- | --- |
| heap, growing from 16 nodes | 0.62 | 4.14 |
| arena, growing from 16 nodes | 0.59 | 4.11 |
| heap, room for all | 0.51 | 3.40 |
| arena, room for all | 0.50 | 3.58 |

**Nor do 32-bit ints in a bloblet's suffix** (tried 2026-12-03 on the
kernel, `docs/bdd/kernel-suffix.fx`): half the memory and nothing for
the collector to read, but each read costs more than an array's
(`docs/fx26-surprises.md`, entry 51): 11 queens 3.18 s for 2.50 s. A
bytevector is read a byte at a time, and four of those cost more still.
So the nodes are in arrays of ints, tagged words that the collector
reads: not a choice made at first, but the fastest of what was then
tried.

Of the arena: the collector no longer copies the arrays (no major collection; 0.5 M
words copied, from 132 M), but its 5 minor collections take 0.24 s,
79 ms the longest: an arena's chunks are roots, read whole each time.
And an arena gives nothing back until it ends, so every array outgrown
stays: twice the memory at the end. The library stays on the heap's
regions; a caller's region may still be a `letregion`'s.

Against Rust, the straight kernel is **1.5 to 1.7 times**: after memory
is spent well, what remains is the compiler's. A profile has `and` 50%,
`find` 22%, `mk` 8%, all native code.

## `stage`: what it is for here, and what not

**Not for the operations.** The hope was a kernel specialized as it
runs: the arrays and their sizes constants in code made again when the
store grows. The measurements above leave it nothing to gain: reading an
array through a `ref` in a record costs what a global costs. The
operations' time is memory's.

**For a finished diagram evaluated many times: 1.4 times, so far.** A
diagram is a branching program, and `stage` makes it one
(`docs/bdd/evaluate.fx`, `bdd-code`): each node a local procedure that
tests its variable and calls one of two others, each call a tail call; a
node reached by negating edges is made twice, as it is and negated, so
that no call has anything to do after. A diagram of 124 nodes over 24
variables (a sum of weights modulo 7: every evaluation goes through all
24), evaluated 5,000,000 times:

| | seconds, less the loop's own 0.86 |
| --- | --- |
| walked (`bdd-eval`, the values given by a closure) | 1.29 |
| code made by `stage` | 0.97 (and 0.05 to make it) |

That is 8 ns a variable against 11: less than hoped of code that is a
load, a test and a jump for each. Passing the values as an argument in
place of closing over them changed nothing. Staged code's speed moves 40%
with its placement (`docs/requests/fixpt-staged-code-speed.md`), so this
difference is within what a neutral change might give, and **is not
shown to be one**. `bdd-code` is not in the library: it stays an
experiment until something evaluates a diagram often enough to ask.

What `stage` might still be for, not tried: a transition relation of the
form `x' = e` applied to a set by code made for it, in place of a
relation's diagram and `bdd-and-exists`; a diagram small enough to be
nested `if`s with no calls.

## FX-26's features

- **Used:** the store's region a parameter of every operation (`poly`
  over a region), so a store can be a computation's own; exact integers
  for `bdd-count` (2^70 in the test); macros with signatures for the
  cache (`memo%`); `stage` and `quasiquote` in the experiment.
- **Considered:** a generative type for `bdd` (not yet: every operation
  is arithmetic on the edge, and whether sealing is free in the kernel
  is to be measured first); a prompt to leave an operation when the
  nodes are full, grow, and run it again with the arrays as locals (not
  needed: reading them through `ref`s costs nothing, so they grow in
  place, mid-operation).
- The nodes' home is `docs/fx26-surprises.md`'s entry 51: raw ints were
  slower to reach than an array's. Fixpt c25e269b (2026-12-16) answers
  it with flat arrays of `i32` (`make-flatarray`), as fast as an array
  and not read by the collector; the library is not moved to them yet.
