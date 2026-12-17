d(1..3). w(1,4). w(2,-2). w(3,5).
{ in(X) : d(X) }.
n(N) :- N = #count{ X : in(X) }.
s(S) :- S = #sum{ W,X : in(X), w(X,W) }.
mn(M) :- M = #min{ W,X : in(X), w(X,W) }.
mx(M) :- M = #max{ W,X : in(X), w(X,W) }.
big(N) :- N = #count{ X : in(X) }, N >= 2.
q :- in(1). p(P) :- P = #count{ X : in(X), q }.
:- s(S), S < -1.
