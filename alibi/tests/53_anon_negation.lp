p(1,a). p(3,b).
q(X) :- X = 1..3, not p(X, _).
role(r1). role(r2). mistaken(r1, r9).
thinks(X, X) :- role(X), not mistaken(X, _).
{ died(1..2) }. none_died :- not died(_).
:- none_died, died(1).
