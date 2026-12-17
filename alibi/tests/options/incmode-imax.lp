#include <incmode>.
#const imax = 3.
#program step(t).
p(t).
#program check(t).
:- query(t), not q.
