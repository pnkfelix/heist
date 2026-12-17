% Literals found by an index of their predicate's atoms (ground.fx, `index`): an argument that is a
% variable with a value, a number, a name, two arguments at once, a variable twice in one literal, a
% function among the arguments, classical negation, and a predicate that grows (past an index's first
% size) while a rule that reads it by an index derives more of it.
#const n = 14.
node(1..n). kind(1,a). kind(2,b). kind(3,a). kind(4,f(a)). kind(5,f(b)).
edge(X,X+1) :- node(X), X < n.
edge(X,X+5) :- node(X), X+5 <= n.
edge(3,3). edge(7,7).
path(X,Y) :- edge(X,Y).
path(X,Z) :- path(X,Y), edge(Y,Z).
back(X,Y) :- edge(Y,Z), path(X,Y), Z = n.
from3(Y) :- edge(3,Y).
to9(X) :- path(X,9).
self(X) :- node(X), edge(X,X).
alike(X,Y) :- kind(X,K), kind(Y,K), X < Y.
isa(X) :- kind(X,a).
wraps(X,K) :- kind(X,f(K)), kind(_,K).
step2(X,Z) :- edge(X,Y), edge(Y,Z), not edge(X,Z).
{ pick(X) : node(X), X < 5 }.
-free(X) :- pick(X).
taken(X,Y) :- -free(X), edge(X,Y), -free(Y).
both(X,Y) :- pick(X), pick(Y), edge(X,Y).
:- pick(1), pick(3).
:- not pick(2).
#show back/2. #show from3/1. #show to9/1. #show self/1. #show alike/2. #show isa/1. #show wraps/2.
#show step2/2. #show pick/1. #show taken/2. #show both/2.
