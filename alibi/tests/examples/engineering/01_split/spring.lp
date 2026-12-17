% Input for team.lp: the spring roster.
%
% This file is pure data: facts, plus a #const for each placeholder the
% encoding expects. It is combined with the encoding on the command
% line, and the order of the two files does not matter -- a program is
% a SET of rules, and the solver sees the union:
%
%   ratso 0 examples/engineering/01_split/team.lp examples/engineering/01_split/spring.lp
%
% Two answer sets: {sam, tam} and {sam, uma}. (sam is the captain, and
% riley clashes with sam.)

#const size = 2.
#const captain = sam.

candidate(riley; sam; tam; uma).
clashes(riley, sam).
