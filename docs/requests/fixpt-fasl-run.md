# Request to Fixpt: `fixpt run` of ratfink's `main.fasl` takes minutes

Status: fixed in Fixpt 196dd2a8 (2026-11-14): the reader asked whether
the whole text was ASCII once a node. With `main.fasl`, the repro's load
now takes 6.6 s; without it, 0.6 s. Fixpt notes that the rest is the
`.fasl` format: the front end reads, parses and checks the 6 MB of text,
which writes out the types of all 18 module parameters, a cost there
before heap syntax too, and offers to take it up. Meanwhile Heist left
`ratfink/main.fx` uncompiled (`ratfink/no-fasl`, `bin/heist-compile`).
The rest fixed in Fixpt 5d4e932e (2026-11-18, TODO §294): the 18
parameters were not the cause. `compile-file` expanded each file's text
at the session's top level, so `fx26.fx`'s macro `loop`, compiled in the
same call, refused `main.fx`'s `iterate`, and no maker was written, only
the whole type (`should-work.md` §21). `main.fasl` is now about 505 KB
however compiled; ratfink without its dump starts in 0.84 s from it, 0.99
s from source. Heist compiles `main.fx` again; `ratfink/no-fasl` is gone.
Drafted 2026-11-13 by Heist, against Fixpt fcb33f0b (heap syntax, stage
5). Fine on 4e130166. The repro is
`bench/fasl-run/repro.sh` (run after `bin/heist-compile ratfink`; it
works on a copy of `ratfink/` and `kit/`, and takes `FIXPT=` for another
build).

## What happens

`ratfink/ratfink.fx` makes 19 modules, each from its `.fasl`. With its
first 21 lines (all the modules, up to and including `main.fx`'s,
nothing called):

| Fixpt | command | time |
| --- | --- | --- |
| fcb33f0b | `fixpt run`, with `main.fasl` | killed at 120 s (a whole ratfink run, 352 s) |
| fcb33f0b | `fixpt run`, `main.fasl` removed (`main.fx` from source) | 0.7 s |
| fcb33f0b | `fixpt run`, up to `fx26.fx` only (all from `.fasl`) | 0.6 s |
| fcb33f0b | `fixpt check` of all of `ratfink.fx` | 2.3 s |
| fcb33f0b | `fixpt dump` of all of `ratfink.fx` | 5.8 s |
| 4e130166 | `fixpt run` (all from source, as its `.fasl`s weren't used) | 5.3 s |

So only `run`, and only with `main.fasl`, is slow. That file is 6.0 MB,
for 12.6 kB of source: it takes all 18 modules before it as parameters.
Of the 352 s run, `FIXPT_PHASE_TIMES` put 186 s in `rust-front` (21
entries), against 3.2 s on 4e130166, where the run read every file from
source. The other modules' `.fasl`s load fast on fcb33f0b. Everything is
fast before main.fx (0.6 s, against 5.1 s on 4e130166), so a `.fasl` that
is used is a large gain otherwise.

Heist meets this only without its heap dumps (`HEIST_NO_DUMP=1`, or a
stale dump): `bin/ratfink` resumes a dump made by `fixpt dump`, which
is fast. Heist's tests passed, as its ratfink tests resume the dump.

## Also: the Rust front end slower on the editor

Editor start-up (`fixpt run` of a program loading `editor.fx`'s 22
modules from `.fasl`) went from 685 ms to 891 ms: `rust-front` 335 to
460 ms, and time with no phase 39 to 112 ms. Combo and casing loaded
without dumps went 0.28 to 0.36 s and 0.34 to 0.50 s.
Heist's tests without dumps took 22.6 s, from 19.6 s. Perhaps this is
the same cost as above, at a smaller size.
