# Request to Fixpt: the same staged code runs at different speeds, by up to 40%

Status: drafted 2026-11-29 by Heist; not sent. Low priority (the user,
2026-11-29): an artifact of code placement, and Heist may move to Kayak
before anything is tried about it. It may be taken to the Fixpt team. Against Heist's Fixpt subtree as of Heist 3cc6f7e7de (the subtree's
last change: fc3576f213). Measured on an AMD Ryzen Threadripper 3990X
(Zen 2), Linux, x86_64. Nothing of Fixpt was changed. The cause is not
known; this is a reproduction and what was ruled out.

## What happens

`docs/requests/fixpt-staged-code-speed/same.fx` compiles one datum with
`stage` twelve times in one process and times each resulting procedure
(the best of five runs of 9 million inner iterations), then times all
twelve again:

```
$ cd docs/requests/fixpt-staged-code-speed && ../../../fixpt/target/release/fixpt run same.fx
copy  1, when staged: 150 ms for 9000000 pairs
copy  2, when staged: 157 ms for 9000000 pairs
copy  3, when staged: 151 ms for 9000000 pairs
copy  4, when staged: 152 ms for 9000000 pairs
copy  5, when staged: 150 ms for 9000000 pairs
copy  6, when staged: 158 ms for 9000000 pairs
copy  7, when staged: 152 ms for 9000000 pairs
copy  8, when staged: 153 ms for 9000000 pairs
copy  9, when staged: 151 ms for 9000000 pairs
copy 10, when staged: 157 ms for 9000000 pairs
copy 11, when staged: 151 ms for 9000000 pairs
copy 12, when staged: 209 ms for 9000000 pairs
the same twelve procedures, timed again (the last staged first):
copy 12, again: 211 ms for 9000000 pairs
copy 11, again: 151 ms for 9000000 pairs
...
copy 1, again: 151 ms for 9000000 pairs
```

The same numbers come at every run (five runs seen, from two
directories: the twelfth between 209 and 217 ms, the others as above).

- **Copy 12 is 40% slower**, and stays so when timed again after the
  others: it is a property of that compiled copy, not of the moment.
- **Copies 2, 6 and 10 are 4% slower.** Those are the copies whose
  innermost procedure's code starts at an address that is 0 modulo 64
  (the others: 16, 48, 32); from `FIXPT_PERF_MAP=1`'s map.
- Copy 12's innermost procedure starts at 32 modulo 64, as copies 4 and
  8 do. So the 40% is something else.

`pads.fx` is how it was met: the same code with 0 to 8 unused `let*`
bindings at the head of each procedure, each version staged in turn.
Versions 3 and 8 are slow (174 and 213 ms for 150); with the nine in the
reverse order, the slow one is version 0, then staged ninth; and each
version staged alone in its own process takes 150 to 156 ms. So it goes
by when a copy is staged, not by what it says.

## What was ruled out, and what is known of the slow copy

- **Not the code's text**, nor captured variables (Heist's first, wrong,
  reading: see below).
- **Not branch mispredictions.** `perf record -e branch-misses` and
  `-e cycles`, samples falling in each copy's innermost procedure
  (`lambda/lambda/lambda/lambda/lambda@1788` in the map):

  | copy | ms | cycles samples | branch-miss samples |
  |---|---|---|---|
  | 1 | 151 | 2043 | 411 |
  | 4 | 152 | 2060 | 418 |
  | 8 | 152 | 2079 | 444 |
  | 11 | 150 | 2068 | 452 |
  | 12 | 212 | 3173 | 439 |

  The extra time is in the innermost procedure's own code: half as many
  cycles again, the same mispredictions.
- **Fragile to anything that moves addresses.** The same twelve stagings
  in a file with a different `main` (forty copies, no second timing) had
  no slow copy among the first forty, only the 4% ones. A smaller body
  (two nested loops and a test) staged forty times showed none either.

Not looked at: which instructions of the slow copy take the time
(`perf annotate` on it), where its closures and the data it reads lie
against the code, whether the code area's second part or a boundary of
it is involved.

## Why it matters to Heist

alibi compiles rules' bodies with `stage`. A change to the generated code
that should have cost nothing (two values found once and kept in locals,
in place of constants) made 60 queens ground in 1.65 s for 1.25 s,
repeatably, and Heist wrote that down as "a closure that holds one more
value is a third slower". It is not so: adding one or two *unused*
bindings to the slow version gave 1.19 s. The 30% was this effect.

Heist's rule has been that timings move 10 to 25% with placement alone.
For staged code it is more: 40% here, and deterministic, so that
repeating a measurement does not show it. A change to staged code is
now measured under two or three neutral perturbations of the generated
code before it is believed.

## What would help

- To know the cause, and whether the code generator or the code area's
  allocator can avoid it (an alignment for procedures' entries or for
  loop heads, say, if that is what the 4% is).
- If it cannot be avoided: a way to ask for staged code to be placed
  anew (compile again elsewhere), so that a program that stages hot code
  could time two placements and keep the better.
