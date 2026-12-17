% The encoding: pick a team of a given size, with one required member,
% avoiding pairs who cannot work together.
%
% This file contains no data. It is written against an INPUT CONTRACT,
% stated here in the header the way the book's listings do, and any
% file that meets the contract can be combined with it:
%
%   candidate/1      the people available
%   clashes/2        pairs who cannot both serve (either order)
%   #const size      how many to pick
%   #const captain   one candidate who must be picked
%
% Output: on_team/1.
%
% Note the two constants. They are PLACEHOLDERS: nothing in this file
% says what `size` or `captain` stands for. An input file supplies
% each with a `#const` directive, and a `#const` applies to the whole
% program no matter which file it is in or where in the program it
% appears -- so this file can mention `captain` freely, and the
% definition can arrive later, from a file that this one has never
% heard of.

% Clashes are given in either order; make them symmetric.
clashes(X, Y) :- clashes(Y, X).

% GENERATE: exactly `size` people.
size { on_team(C) : candidate(C) } size.

% TEST: no clashing pair, and the captain is on the team.
:- on_team(X), on_team(Y), clashes(X, Y).
:- not on_team(captain).

#show on_team/1.

% Run it with an input file (see spring.lp and autumn.lp):
%   ratso 0 examples/engineering/01_split/team.lp examples/engineering/01_split/spring.lp
%   ratso 0 examples/engineering/01_split/autumn.lp
