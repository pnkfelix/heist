% Encoding 2: pair everyone up, also built on common.lp.
%
%   ratso 0 examples/engineering/03_layers/buddies.lp examples/engineering/03_layers/group.lp
%
% Two answer sets: the two ways to split four people into two pairs
% with no clash.
%
% The chosen pairs are called buddy/2, NOT pair/2, and that is the
% point of this file. common.lp already defines pair/2 as "every
% unordered pair of candidates". Try it: rename buddy to pair
% throughout this file and run again. The choice rule then ranges over
% atoms the library has already made true, every candidate ends up in
% three pairs at once, and the program is UNSATISFIABLE. clingo says
% nothing more; ratso at least warns that a constraint is violated
% outright; neither can point at the name clash, because to the
% solver there is no clash -- just one predicate with more rules than
% you meant. One namespace: name your helpers so that can't happen.

#include "common.lp".

% GENERATE: any set of candidate pairs...
{ buddy(X, Y) : pair(X, Y) }.

% TEST: ...in which each candidate appears exactly once, with no clash.
:- candidate(C), not 1 { buddy(C, Y) : pair(C, Y); buddy(X, C) : pair(X, C) } 1.
:- buddy(X, Y), clashes(X, Y).

#show buddy/2.
