% The barber paradox
%
% In a village, the barber shaves exactly those villagers who do not
% shave themselves. Who shaves the barber?
%
% The rule is one line of ASP. For every villager except the barber it
% is harmless. For the barber it says
%
%   shaves(barber, barber) :- not shaves(barber, barber).
%
% which is the tour's `p :- not p` (example 08) in costume: shaving
% himself would remove the only reason to, and not shaving himself
% would supply one. Neither guess is stable, so the program has no
% answer set at all -- and that is the puzzle's answer. Russell's
% conclusion, "no such barber can exist", is UNSATISFIABLE printed by
% a solver.

% Uses: default negation and stability (08).

villager(barber; ann; ben).
shaves(ann, ann).         % ann shaves herself; ben does not (no fact)

% The barber shaves every villager who doesn't shave themself.
shaves(barber, X) :- villager(X), not shaves(X, X).

#show shaves/2.

% Try it:
%   ratso 0 examples/puzzles/03_barber.lp
%
% UNSATISFIABLE. Two ways out, each a one-line edit:
%
%   villager(ann; ben).           the barber is from out of town
%
% or keep the barber a villager but exempt him from his own rule, by
% adding `X != barber` to the body. Either way, one answer set: the
% barber shaves ben and nobody else. Notice that classical logic and
% stable models disagree about what went wrong. Classically the rule
% is a contradiction, a false sentence; here the rule is fine, and it
% is the *existence of a stable set of facts* that fails.
