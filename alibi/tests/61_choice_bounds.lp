% Bounds on choice rules become constraints over a hidden count aggregate,
% which the solver encodes in one direction only (body -> bound holds).
% Cover each encoding (at least one, at most one pairwise and as a ladder,
% at most none, other bounds via sums), bodies that are often false (the
% hidden atom is then left free and must not duplicate answers), and a
% count aggregate also used elsewhere (which keeps both directions).

s(1..2). t(1..6).
on(1) ; on(2).

% exactly one of two (pairwise) and of six (ladder), when the body holds
1 { a(X) : s(X) } 1 :- on(1).
1 { b(X) : t(X) } 1 :- on(2).

% at least two, at most none, a range, and strictly more than one
2 { c(X) : t(X), X < 4 } :- on(1).
{ d(X) : s(X) } 0 :- on(2).
1 { e(X) : s(X) } 2.
{ f(X) : t(X), X > 4 } > 1 :- not on(2).

% the same count used positively elsewhere stays two-sided
g(N) :- N = #count{ X : a(X) }.

#show a/1. #show b/1. #show c/1. #show d/1. #show e/1. #show f/1.
#show on/1. #show g/1.
