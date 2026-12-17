n(1..3).
eq(X,Y) :- n(X), n(Y), X == Y.
ne(X,Y) :- n(X), n(Y), X <> Y.
fail :- n(X), n(Y), X-1 == Y+1, X <> Y+2.
:- fail.
