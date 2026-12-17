% Rounds that begin from what the last round derived (ground.fx, "Rounds"): a rule with two literals of
% its own component, predicates that need each other, a literal with no variable, an atom that is derived
% first and found to be a fact in a later round, classical negation, and rules that are instantiated
% whole in every round (a choice, a count) among those that are not.
node(1..9).
edge(X,X+1) :- node(X), X < 9.
edge(X,X+4) :- node(X), X+4 <= 9.
edge(9,2).
path(X,Y) :- edge(X,Y).
path(X,Z) :- path(X,Y), path(Y,Z).
even(0). odd(X+1) :- even(X), X < 8. even(X+1) :- odd(X), X < 8.
reach(1). reach(Y) :- reach(X), edge(X,Y), X < 6.
done :- reach(6).
reach(9) :- done.
{ c }.
r(1) :- c.
r(X+1) :- r(X), X < 5.
r(100). s(1). s(X+1) :- s(X), X < 4, r(100).
t(1). t(X+1) :- t(X), X < 4, not r(9).
r(1) :- s(4).
-far(1). -far(X+2) :- -far(X), X < 7.
near(X) :- node(X), not -far(X).
{ in(X) } :- got(X).
got(1). got(Y) :- in(X), edge(X,Y), Y < 5.
many :- 3 <= #count { X : got(X) }.
got(7) :- many.
:- in(3), not in(2).
#show path/2. #show even/1. #show odd/1. #show reach/1. #show done/0. #show c/0. #show r/1. #show s/1.
#show t/1. #show -far/1. #show near/1. #show in/1. #show got/1. #show many/0.
