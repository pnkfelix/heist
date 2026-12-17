% 14: Compound terms -- symbolic functions and tuples
%
% Corresponds to book §6.6 (Symbolic Functions).
%
% So far every argument has been a constant or a number. An argument
% can also be a TERM built from a function symbol and arguments of its
% own -- cm(150), point(3, 4), on(b, a) -- or a bare tuple, (3, 4).
% These are not calls: nothing gets evaluated. cm(150) is a piece of
% structured data, a value that carries its own label, equal only to
% itself. Rules take such values apart by pattern matching in the body,
% the same way a variable matches a plain constant.

% Measurements in mixed units: the unit is the function symbol.
measure(desk, cm(150)).
measure(room, m(4)).
measure(bolt, mm(12)).

% Normalize by matching on the shape. measure(I, cm(N)) matches only
% measurements tagged cm, and binds N to what's inside.
in_mm(I, N * 10)   :- measure(I, cm(N)).
in_mm(I, N * 1000) :- measure(I, m(N)).
in_mm(I, N)        :- measure(I, mm(N)).

longer(A, B) :- in_mm(A, X), in_mm(B, Y), X > Y.

% Tuples are compound terms with no name. (X, Y) here is a point, and
% the comparison `<` orders tuples element by element, so every pair of
% distinct corners is visited exactly once.
corner((0, 0); (3, 4); (6, 8)).
dist_sq((X1, Y1), (X2, Y2), (X2 - X1) ** 2 + (Y2 - Y1) ** 2) :-
    corner((X1, Y1)), corner((X2, Y2)), (X1, Y1) < (X2, Y2).

#show in_mm/2.
#show longer/2.
#show dist_sq/3.

% Why this matters most: a predicate's argument can carry a whole
% STATEMENT as a value. Instead of one predicate per property of a
% changing world -- on/3, clear/2, holding/2, each with its own time
% argument -- write
%
%   holds(on(b, a), 0).      "the fluent on(b, a) is true at time 0"
%
% and every general law about change (persistence, effects, goals) can
% be stated once, over a variable that ranges over ALL fluents, instead
% of once per predicate. Examples 15-19 are built entirely on this
% pattern.

% Try it:
%   ratso 0 examples/14_compound_terms.lp
