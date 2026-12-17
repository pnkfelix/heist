% Recursive components that the grounder's pass-1 fixpoint evaluates
% semi-naively: rules with several recursive positive literals, mutual
% recursion, atoms that turn certain in a later round, a negated literal
% whose atom turns certain only after its rule first fires, and rules that
% must still be re-joined in full (recursive `not not`, aggregates,
% conditional choice elements).

node(1..6).
edge(1,2). edge(2,3). edge(3,4). edge(4,5). edge(5,6). edge(6,1).
{ cut(X,Y) } :- edge(X,Y), X > 4.

% two recursive literals in one body
path(X,Y) :- edge(X,Y), not cut(X,Y).
path(X,Z) :- path(X,Y), path(Y,Z).

% mutual recursion through classical negation
-far(X,Y) :- path(X,Y), X+1 = Y.
near(X,Y) :- -far(X,Y), path(Y,X).
-far(X,Z) :- near(X,Y), edge(Y,Z).

% certain late: reach(5) is only certain after a few rounds, and blocks
% hop(5) once it is; hop must not stay derivable from an earlier round
reach(1).
reach(Y) :- reach(X), edge(X,Y), X < 5.
hop(X) :- node(X), not reach(X).
hop(Y) :- hop(X), edge(X,Y), not reach(Y).

% must be re-joined in full each round
twice(X) :- reach(X), not not path(X,X).
big(N) :- N = #count{ X : reach(X) }, N > 2.
{ pick(X) : reach(X), X > 3 } :- big(_).
