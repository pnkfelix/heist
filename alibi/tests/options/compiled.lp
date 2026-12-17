% What a rule's body is made code for (ground.fx, "bodies as code"), run with --compile so that it is:
% atoms with patterns in them, atoms that are wholly known, not and not not, classical negation,
% arithmetic, comparisons of numbers and of other terms, X = term, constants, strings, and what
% is left in a body when an atom is not a fact.
#const k = 3.
n(1..6). e(1,2). e(2,3). e(3,1). e(4,5). s("a"). s("b"). s(c). t(f(1,g(2))). t(f(2,g(2))). t(h(3)).
{ in(X) : n(X) }.
path(X,Y) :- e(X,Y).
path(X,Z) :- path(X,Y), e(Y,Z).
loop(X) :- path(X,X).
inner(A,B) :- t(f(A,g(B))).
same(X) :- t(f(X,g(X))).
big(X) :- n(X), X > k.
far(X,Y) :- n(X), n(Y), X + 2 < Y, Y - X != 4.
half(X,Y) :- n(X), Y = X / 2, Y > 0.
odd(X) :- n(X), X \ 2 = 1.
sq(X,Y) :- n(X), Y = X * X, n(Y).
pow(X,Y) :- n(X), Y = 2 ** X, Y < 20.
neg(X) :- n(X), -X < -4.
before(X,Y) :- s(X), s(Y), X < Y.
pair((X,Y)) :- e(X,Y), X < Y.
-out(X) :- n(X), in(X).
out(X) :- n(X), not in(X).
both(X) :- in(X), in(X+1).
lonely(X) :- in(X), not in(X+1), not in(X-1).
kept(X) :- n(X), not not in(X).
known :- e(1,2), n(k).
never :- e(2,1).
:- in(1). :- in(2). :- in(3). :- in(4), in(5), in(6).
:- loop(X), in(X).
#show in/1. #show loop/1. #show inner/2. #show same/1. #show big/1. #show far/2. #show half/2. #show odd/1.
#show sq/2. #show pow/2. #show neg/1. #show before/2. #show pair/1. #show -out/1. #show out/1. #show both/1.
#show lonely/1. #show kept/1. #show known/0. #show never/0.
