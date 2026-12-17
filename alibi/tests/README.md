# alibi's tests

The programs here are ratso's (github.com/pnkfelix/ratso, MIT), at
89fda00e81:

- `NN_name.lp`: its `tests/diff/cases/`, each a small program for one
  feature (some are clingo's own examples, as `34_reccond.lp`).
- `examples/`: its `examples/`, a course in the language (their
  comments explain them), with `puzzles/` and `engineering/` (programs
  in several files; the `.args` files there are the runs its README
  describes).

Each `.lp` is ratso's file, unchanged, in clingo's notation. The
`.alibi` beside it is the same program in alibi's notation, written by
`bin/alibi --from-clingo` (`run.sh --convert` writes them all again:
do not edit them by hand). Their comments are ratso's, and speak of
clingo's spelling and of running ratso.

Each `.out` is what **ratso** wrote for the `.lp`, reduced to what
clingo and ratso promise (`run.sh` says how): a test passes when alibi,
given the `.alibi`, writes the same. Do not make them again from alibi.

Two directories are not ratso's:

- `options/`: programs written here (in clingo's notation, so that
  ratso can run them) for options and corners ratso's own programs do
  not reach. Their `.out` files are ratso's too.
- `own/`: tests of alibi alone, in its notation, each with its
  arguments in its first line; `own/NAME.out` is what alibi wrote
  (`UPDATE=1 run.sh own/NAME.alibi`), to be read before it is kept.
