#include <incmode>.
#const istop = "UNSAT".
#const imin = 2.
#program step(t).
p(t).
#program check(t).
:- query(t), p(3).
