% Parameters: defaults in the file, overrides on the command line.
%
% A `#const` in the encoding is a DEFAULT. `-c name=value` on the
% command line replaces it, for that run only, without editing any
% file -- the way the book parameterizes its search examples (board
% size, horizon, number of colors) and the way ratso's own tests do.
%
%   ratso 0 -c captain=sam examples/engineering/02_parameters/roster.lp
%       two answer sets: teams of the default size, 2, with sam
%   ratso 0 -c captain=sam -c size=3 examples/engineering/02_parameters/roster.lp
%       one answer set: the only clash-free team of three with sam
%
% Two pitfalls, both worth seeing once.
%
% 1. A placeholder with no definition at all is not an error. It is
%    simply a symbolic constant that stands for itself, so
%
%      ratso 0 examples/engineering/02_parameters/roster.lp
%
%    is UNSATISFIABLE: the last constraint demands on_team(captain),
%    literally, and nobody is called captain. (ratso warns that a
%    constraint is unconditionally violated; clingo says nothing.) An
%    undefined bound in an interval, like 1..n, is quieter still: the
%    interval is empty and the rule is dropped with an info message.
%    So: give every placeholder either a default or a comment saying
%    it must be supplied.
%
% 2. A `#const` is a definition, not an assignment. A second file that
%    also says `#const size = 3.` does not override the default here;
%    it is a "redefinition of constant" error in both clingo and ratso:
%
%      ratso 0 -c captain=sam examples/engineering/02_parameters/roster.lp examples/engineering/02_parameters/size_3.lp
%
%    The rule that follows: EITHER the encoding defines a default and
%    inputs override it with -c, OR the encoding leaves the placeholder
%    open and every input defines it (as 01_split does). Not both.

#const size = 2.        % default; `captain` has none and must be supplied

candidate(riley; sam; tam; uma).
clashes(riley, sam).
clashes(X, Y) :- clashes(Y, X).

size { on_team(C) : candidate(C) } size.
:- on_team(X), on_team(Y), clashes(X, Y).
:- not on_team(captain).

#show on_team/1.
