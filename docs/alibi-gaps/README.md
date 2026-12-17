# alibi against ratso, one construct at a time

`cases.txt` is some sixty one-line programs in clingo's notation, each
`name|program|option`, tried in ratso (at 89fda00e81) and in alibi
(through `--from-clingo`) on 2026-11-29, all answers asked for, and
the two outcomes compared: the answer sets as sets, the verdict, the
exit status. What differed is in `docs/alibi.md` ("Departures from
ratso", "Not yet"). It is not a test of the suite: several lines are
there because both refuse them, or because they differ.

(`arith`'s line has `|` in it, which the splitting takes for a
separator: it was run by hand, and agrees.)
