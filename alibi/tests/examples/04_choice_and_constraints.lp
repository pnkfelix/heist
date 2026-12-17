% 04: Choice rules and constraints
%
% Corresponds to book §2.5 (Choice Rules) and §2.7 (Constraints).
%
% Everything in examples 01-03 was FORCED: given the facts, there was
% only one possible answer set. Real problems usually need to GENERATE
% candidate solutions and then TEST them against requirements. ASP has
% one construct for each half of that idiom:
%
%   { p(X) : q(X) }        a CHOICE: each p(X) with q(X) true may be
%                           included or left out, independently. Put a
%                           bound on it, like `1 { ... } 2`, to require
%                           between 1 and 2 of them.
%
%   :- body.                a CONSTRAINT: any candidate answer set that
%                           makes body true is thrown out. A constraint
%                           adds no information by itself -- it only
%                           eliminates candidates the choice generated.
%
% This "generate and test" pattern is the workhorse of ASP.

candidate(riley; sam; tam; uma).
clashes(riley, sam).   % riley and sam cannot both serve

% GENERATE: choose a subset of size exactly 2.
2 { on_team(C) : candidate(C) } 2.

% TEST: throw away any candidate answer set with both ends of a clash.
:- on_team(X), on_team(Y), clashes(X, Y).

#show on_team/1.

% --- Other shapes of bound -----------------------------------------------
%
% Either bound may be left off, and `=` can replace a matched pair:
%
%   { on_team(C) : candidate(C) } = 2.   exactly 2 (same as `2 { } 2`): 5 answer sets
%   1 { on_team(C) : candidate(C) }.     at least 1, no upper limit: 11
%   { on_team(C) : candidate(C) } 3.     at most 3, possibly none: 12
%   { on_team(C) : candidate(C) }.       any subset at all: 12 (16 without the clash)
%
% --- Bounds are constraints in disguise ---------------------------------
%
% An upper bound adds no new kind of power. The rule
%
%   { on_team(C) : candidate(C) } 2.
%
% has exactly the same answer sets as the free choice followed by a
% constraint that rejects any team of three or more:
%
%   { on_team(C) : candidate(C) }.
%   :- 3 { on_team(C) : candidate(C) }.
%
% (A bounded `{ ... }` in a body counts how many of the listed atoms
% are true; example 11 has the general form.) Generate and test really
% are two halves of one idea: a choice describes a space of candidates,
% and every restriction on it, whichever way it is written, is a
% constraint.

% Try it:
%   ratso 0 examples/04_choice_and_constraints.lp
%
% Every 2-element subset of {riley,sam,tam,uma} is a candidate answer
% set EXCEPT {riley,sam} -- the constraint deletes that one. Run with
% `ratso 0 ...` (0 = "all answer sets") to see all five survivors.
% Then swap in each of the bound shapes above and count again.
