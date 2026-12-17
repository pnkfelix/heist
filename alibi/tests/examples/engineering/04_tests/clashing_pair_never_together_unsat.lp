% Test: NO answer set contains both riley and sam.
%
% The idiom for "never": keep only the answer sets that have the
% property, by rejecting the ones that don't -- `:- not on_team(riley).`
% and `:- not on_team(sam).` keep just the teams with both -- and
% demand that none survive. Expected: UNSATISFIABLE.
#include "../01_split/team.lp".
#include "fixture.lp".
#const size = 2.
#const captain = sam.

:- not on_team(riley).
:- not on_team(sam).
