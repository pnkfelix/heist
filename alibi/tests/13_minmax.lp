v(a,1). v(b,5). v(c,3).
{ s(X) : v(X,_) }.
low :- #min { W,X : s(X), v(X,W) } < 2.
:- #max { W,X : s(X), v(X,W) } > 4.
