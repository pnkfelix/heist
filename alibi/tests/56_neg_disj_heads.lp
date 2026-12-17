% negated and comparison literals in multi-literal heads shift into the body
p; not p.
q; not not q.
r(1..3). s(2).
t(X); not s(X) :- r(X).
u(X); X != 2 :- r(X).
v; w; not p :- q.
x; 1 < 2.
y; 2 < 1.
z; not z; k :- p.
