% Test: EVERY answer set contains the captain.
%
% The idiom for "always": add a constraint that rejects the answer sets
% you expect, and demand that none survive. `:- on_team(captain).`
% throws away every team with sam on it; if that leaves nothing, no
% team without sam ever existed. Expected: UNSATISFIABLE.
#include "../01_split/team.lp".
#include "fixture.lp".
#const size = 2.
#const captain = sam.

:- on_team(captain).
