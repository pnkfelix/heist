e(1,2). e(2,3). e(3,4). e(1,4).
{ use(X,Y) : e(X,Y) }.
t(X,Y) :- use(X,Y).
t(X,Z) :- t(X,Y), t(Y,Z).
:- t(X,X).
p(X,Y) :- t(X,Y), not e(X,Y).
