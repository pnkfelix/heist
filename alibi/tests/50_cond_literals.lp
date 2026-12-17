time(1). time(2). time(3).
succ(T, T+1) :- time(T), time(T+1).
last(T) :- time(T), not succ(T, T2) : time(T2), T2 = T + 1.
p(1). p(2).
q :- p(X) : X = 1..2.
r :- p(X) : X = 1..3.
{ s(1..3) }.
all_s :- s(X) : time(X).
:- not all_s, s(2).
n(1..3). m(f(2,x)). anon_eq(T) :- n(T), T = 2, m(f(T, _)).
