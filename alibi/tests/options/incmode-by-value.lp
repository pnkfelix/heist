% Queens, a row at each step of incremental mode: a step's rules join its queen to those before by a
% number worked out from their arguments (the diagonals), which `join` does by an index (ground.fx,
% `value-join`): incremental mode does not compile.
#include <incmode>.
#const n = 6.
#program base.
col(1..n).
#program step(t).
1 { q(t,C) : col(C) } 1.
:- q(t,C), q(R,C), R < t.
:- q(t,C), q(R,D), R < t, t - C = R - D.
:- q(t,C), q(R,D), R < t, t + C = R + D.
#program check(t).
:- query(t), t < n.
#show q/2.
