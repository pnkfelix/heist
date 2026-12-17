% Test: a clash written the "other way round" still counts.
%
% This test brings its own data instead of the fixture: the same clash
% as fixture.lp, with the arguments reversed. riley must still be kept
% off sam's team, so keeping only the teams with riley on them should
% leave nothing. Expected: UNSATISFIABLE.
#include "../01_split/team.lp".
#const size = 2.
#const captain = sam.

candidate(riley; sam; tam; uma).
clashes(sam, riley).

:- not on_team(riley).
