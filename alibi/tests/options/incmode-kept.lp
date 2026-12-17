% Incremental mode with the solver kept from step to step (solve.fx, `solve-keep!`), where a step does
% more than add atoms of its own: an atom of an earlier part gets a rule (then all is made anew), p(t)
% meets a -p there was, a count ranges over a step's atoms, an atom is on a cycle within a step, and
% each step's answers are all asked for (the clauses that forbid an answer again are of their step alone).
#include <incmode>.
#const imax = 5.
#program base.
at(1,0). cell(1..3).
-blocked(2,0).
#program step(t).
{ go(C,t) : cell(C) } 1.
at(C,t) :- go(C,t).
at(C,t) :- at(C,t-1), not moved(t).
moved(t) :- go(_,t).
:- go(C,t), at(C,t-1).
seen(C) :- at(C,t).
blocked(2,t-1) :- go(3,t), t > 3.
:- blocked(C,T), -blocked(C,T).
-blocked(2,t) :- not go(2,t).
a(t) :- b(t). b(t) :- a(t). a(t) :- go(1,t).
:- not a(t), go(1,t).
visits(t,N) :- N = #count { C : go(C,T), T <= t, T >= 1, cell(C) }.
#program check(t).
:- query(t), not seen(3).
:- query(t), not seen(2).
:- query(t), t < 3.
#show go/2. #show seen/1. #show visits/2. #show a/1.
