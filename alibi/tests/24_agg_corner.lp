{ p(1..3) }.
q :- #count { X : p(X) } = 0.
r :- #sum { } >= 0.
s :- #count { 1,a : p(1); 1,b : p(2) } >= 2.
t :- 1 <= #count { X : p(X) } <= 2.
