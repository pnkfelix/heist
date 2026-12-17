% 09: Hamiltonian cycles -- recursion as a search constraint
%
% Corresponds to book §3.9 (Search in Graphs).
%
% Example 08 showed recursion defining reachability over a FIXED graph.
% Here the same recursion runs over a graph the solver is still
% choosing, and that turns out to be the only way to state the problem.
%
% A delivery van must leave its depot, visit every stop once, and come
% back. One-way roads connect the stops. The obvious generate-and-test
% encoding says: pick a set of roads to drive such that every stop is
% left exactly once and entered exactly once. That is necessary but not
% sufficient: two separate loops that between them cover every stop
% satisfy it too. The local "one in, one out" test cannot tell a single
% tour from a pair of disjoint ones -- that is a GLOBAL property,
% connectivity, and stating it takes recursion.

stop(1..6).
road(1, 2; 2, 3; 3, 1).   % a loop through stops 1-2-3
road(4, 5; 5, 6; 6, 4).   % a loop through stops 4-5-6
road(3, 4; 6, 1).         % the two links between them

% GENERATE: leave each stop along exactly one road, and enter each stop
% along exactly one road.
1 { drive(X, Y) : road(X, Y) } 1 :- stop(X).
1 { drive(X, Y) : road(X, Y) } 1 :- stop(Y).

% TEST: every stop must be reachable from the depot (stop 1) along the
% driven roads. reached/1 is defined by recursion over drive/2 -- atoms
% the solver is choosing -- so it means something different in every
% candidate answer set, and the constraint prunes those whose roads
% don't connect. Stability (08) matters here: the loop 4-5-6-4 cannot
% make reached(4) true by supporting itself; a derivation has to trace
% back to reached(1) through roads actually driven.
reached(1).
reached(Y) :- reached(X), drive(X, Y).
:- stop(X), not reached(X).

#show drive/2.

% Try it:
%   ratso 0 examples/09_hamiltonian_cycle.lp
%
% One tour: 1-2-3-4-5-6-1. Comment out the three reached/1 lines and a
% second "solution" appears: the two small loops driven separately --
% every stop entered and left exactly once, and the van never getting
% from one half of the map to the other.
