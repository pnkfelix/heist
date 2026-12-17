% 05: Map coloring -- combinatorial search over a graph
%
% Corresponds to book §3.9 (Search in Graphs), §2.6 (Global and Local
% Variables) and §3.4 (symmetry breaking).
%
% This is the classic showcase for "generate and test": generate an
% assignment of one color per region, then use constraints to rule out
% any assignment where neighbors clash. No search *strategy* is coded
% here at all -- the solver figures out how to satisfy the rules; the
% program only says what a valid coloring IS.

region(nw; ne; sw; se; mid).
color(red; green; blue).

border(nw, mid; ne, mid; sw, mid; se, mid).
border(nw, ne; sw, se).
% borders are symmetric
border(X, Y) :- border(Y, X).

% GENERATE: every region gets exactly one color.
1 { assign(R, C) : color(C) } 1 :- region(R).

% TEST: bordering regions may not share a color.
:- border(R1, R2), assign(R1, C), assign(R2, C).

#show assign/2.

% --- Global and local variables -----------------------------------------
%
% In the choice rule above, R and C play different roles. R is GLOBAL:
% it occurs in the body, so the rule is instantiated once per region
% and each instance is its own choice with its own "exactly one". C is
% LOCAL to the choice: it occurs only inside the braces, after the
% colon, so it ranges over the elements of a single choice. Together:
% "for each region, pick one of its three colors".
%
% Move region(R) inside the braces and both variables become local:
%
%   1 { assign(R, C) : region(R), color(C) } 1.
%
% Now there is ONE choice with fifteen elements, and "exactly one"
% applies to the whole set: a single (region, color) pair is picked and
% the other four regions get nothing. Same atoms, same numbers,
% different meaning -- which side of the colon binds a variable decides
% what the bound counts.

% --- Symmetry breaking ---------------------------------------------------
%
% The 12 colorings are really 2 patterns, each appearing 6 times under
% the 3! renamings of the colors. When only the pattern matters, pin
% the names down: nw is red, and its neighbor ne is green. Uncomment
% the two lines to see 12 answer sets become 2. This changes nothing
% about which maps are colorable, but on large instances it can shrink
% the search dramatically: the solver no longer has to rediscover each
% solution in every disguise.
%
% :- not assign(nw, red).
% :- not assign(ne, green).

% Try it:
%   ratso 0 examples/05_map_coloring.lp | head
%
% (There are 12 valid 3-colorings of this 5-region map -- 0 means "all
% of them"; drop the 0, or use a smaller number, to see just a few.)
