% `,` separates unconditional disjuncts, `;` any disjuncts
p, q.
r(1..2).
a(X), b(X) :- r(X).
c, d; e :- r(1).
:- a(1), b(2).
