a :- not b. b :- not a. p(1) :- a.
ok :- #count{ X : p(X) } <= 0.
:- a, ok.
q(1) :- not r(0). r(N) :- N = #count{X : q(X)}.
