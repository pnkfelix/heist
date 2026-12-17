% Encoding 1: pick a team (as in 01_split), built on common.lp.
%
%   ratso 0 examples/engineering/03_layers/team.lp examples/engineering/03_layers/group.lp
%
% Two answer sets. Compare with 01_split/team.lp: the symmetry rule and
% the pair helper now come from the library, and the clash test reads
% each pair once instead of twice.

#include "common.lp".

size { on_team(C) : candidate(C) } size.
:- pair(X, Y), on_team(X), on_team(Y), clashes(X, Y).
:- not on_team(captain).

#show on_team/1.
